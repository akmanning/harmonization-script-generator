#' Build the cleaning R Markdown script model for one exam (SPEC section 5)
#'
#' Variable blocks appear in the order declared by the harmonization
#' definition; each block prints a before-table, applies the compiled rule
#' (or documents a direct copy), prints an after-table, and asserts the
#' allowed value set where feasible. Derivations run inside their variable
#' blocks (definition order puts them after their inputs); the definition's
#' `blanking_rules` run after every block ("derive first, blank last"), then
#' the final column-set check, the pattern-named output file, the output
#' data dictionary delivery, and `sessionInfo()`.
#'
#' @param mapping a mapping data.frame (the `data` element of [parse_mapping_csv()])
#' @param definition a harmonization definition list (see [read_definition()])
#' @param rules a rules list (see [read_rules()]); may be `NULL`
#' @param config a project configuration list (see [read_project_config()])
#' @param exam exam identifier
#' @return a list: `model` (a [script_model()]) and `findings`
#' @export
build_cleaning_script_model <- function(mapping, definition, rules, config, exam) {
  findings <- empty_findings()
  project <- config$project
  h <- definition$harmonization
  raw_subdir <- config$paths$raw_data_subdir %||% "raw_data"
  transformed_subdir <- config$paths$transformed_data_subdir %||% "transformed_data"

  plan <- extraction_plan(mapping, config, exam, rules)
  expanded_names <- definition_names_for_exam(definition, exam)
  universe <- unique(c(plan$output_columns, expanded_names))
  rule_entries <- if (!is.null(rules)) rules$exams[[as.character(exam)]] else NULL

  params <- list(
    exam = as.character(exam),
    cohort = project$cohort_label,
    phase = as.character(project$phase_label %||% "NA"),
    analyst = project$analyst,
    date_string = project$date_string,
    data_mode = "gsutil",
    output_root = config$paths$output_root %||% "",
    workdir = ".",
    functions_path = "functions.R",
    attendance_mode = config$attendance$mode %||% "keep_all",
    raw_dd_file = default_raw_dd_file(config, exam),
    output_dd_file = default_output_dd_file(config, exam)
  )

  chunks <- list(
    chunk_md(render_template("cleaning_intro.md.tmpl", list(
      cohort = project$cohort_label,
      exam = as.character(exam),
      definition_name = h$name,
      definition_version = as.character(h$version)
    ))),
    chunk_r("setup", render_template("cleaning_setup.R.tmpl", list(raw_subdir = raw_subdir)),
            options = "message=FALSE")
  )

  # attendance handling (Decision D1)
  attendance_var <- attendance_variable_for_exam(config, definition, exam)
  if (!is.null(attendance_var) && attendance_var %in% universe) {
    chunks <- c(chunks, list(
      chunk_md("## Attendance handling (Decision D1)"),
      chunk_r("attendance", render_template("attendance.R.tmpl", list(attendance_var = attendance_var)))
    ))
  } else if (!is.null(attendance_var)) {
    findings <- bind_findings(findings, new_finding(
      "attendance_variable_unknown", "warning", exam = exam,
      message = sprintf(
        "configured attendance variable '%s' is not produced by extraction or the definition; attendance chunk skipped",
        attendance_var
      )
    ))
  }

  chunks <- c(chunks, list(chunk_md("## Variable blocks (definition order)")))

  for (i in seq_along(definition$variables)) {
    v <- definition$variables[[i]]
    name <- expanded_names[i]
    block <- build_variable_block(v, name, mapping, rule_entries, definition, plan, universe, exam)
    findings <- bind_findings(findings, block$findings)
    chunks <- c(chunks, list(
      chunk_md(block$header_md),
      chunk_r(paste0("var-", name), block$code)
    ))
  }

  # conditional-NA pass: definition blanking rules, after every variable block
  if (length(definition$blanking_rules) > 0) {
    chunks <- c(chunks, list(chunk_md("## Blanking rules (row-level NA policies; applied last)")))
    for (j in seq_along(definition$blanking_rules)) {
      br <- build_blanking_chunk(definition$blanking_rules[[j]], j, definition, universe, exam)
      findings <- bind_findings(findings, br$findings)
      if (!is.null(br$chunk)) chunks <- c(chunks, list(br$chunk))
    }
  }

  chunks <- c(chunks, list(
    chunk_md("## Final column-set check and outputs"),
    chunk_r("final-outputs", render_template("cleaning_outputs.R.tmpl", list(
      expected_vector = paste0("  ", chr_literal(expanded_names, collapse = ",\n  ")),
      output_file_pattern = h$output_file_pattern %||% "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}",
      label = h$label %||% h$name,
      transformed_subdir = transformed_subdir
    ))),
    chunk_r("session-info", "sessionInfo()")
  ))

  model <- script_model(
    kind = "cleaning",
    title = sprintf(
      "%s Exam %s data cleaning - %s v%s (generated)",
      project$cohort_label, exam, h$name, as.character(h$version)
    ),
    params = params,
    chunks = chunks
  )
  list(model = model, plan = plan, findings = findings)
}

#' @keywords internal
#' @noRd
default_output_dd_file <- function(config, exam) {
  sprintf(
    "%s_Exam%s_output_datadictionary_%s_%s.csv",
    config$project$cohort_label, exam, config$project$analyst, config$project$date_string
  )
}

#' @keywords internal
#' @noRd
attendance_variable_for_exam <- function(config, definition, exam) {
  att_var <- config$attendance$variable
  if (is.null(att_var)) return(NULL)
  placeholder <- definition$harmonization$visit_placeholder %||% "_EX"
  expand_variable_name_for_exam(att_var, TRUE, placeholder, exam)
}

# ---- variable blocks ---------------------------------------------------------

#' @keywords internal
#' @noRd
build_variable_block <- function(v, name, mapping, rule_entries, definition, plan, universe, exam) {
  findings <- empty_findings()
  type <- v$type
  map_row <- mapping_row_for_final_name(mapping, name)
  source_type <- if (!is.null(map_row)) trimws(map_row$source_type) else NA_character_

  entry <- rule_entries[[name]]
  origin <- NULL
  if (!is.null(entry)) {
    origin <- "rule"
  } else if (!is.null(v$derivation)) {
    entry <- derivation_to_rule_entry(v, definition, exam)
    origin <- "definition derivation"
  } else if (identical(source_type, "not_available")) {
    entry <- list(
      rule = "not_available_fill", type = type,
      missing_code = missing_code_for_type(definition, type)
    )
    origin <- "auto (source_type = not_available)"
  }

  if (!is.null(entry)) {
    compiled <- compile_entry_guarded(entry, name, universe, exam)
    findings <- bind_findings(findings, compiled$findings)
    transform_code <- compiled$code
  } else if (name %in% plan$output_columns) {
    transform_code <- sprintf("# direct copy: %s comes straight from extraction (no transformation)", name)
    origin <- "direct copy"
  } else {
    findings <- bind_findings(findings, new_finding(
      "cleaning_rule_missing", "warning", exam = exam, column = name,
      message = sprintf(
        "'%s' (source_type %s) has no cleaning rule, no definition derivation, and is not produced by extraction; the generated script will fail its final column check",
        name, if (is.na(source_type)) "<unmapped>" else source_type
      )
    ))
    transform_code <- sprintf(
      "# WARNING: no rule or mapping produces '%s'; add a rule in rules.yaml or a mapping row",
      name
    )
    origin <- "missing"
  }

  inputs <- intersect(rule_entry_input_columns(entry), universe)
  inputs <- setdiff(inputs, name)
  before_targets <- if (length(inputs) > 0) inputs else if (name %in% plan$output_columns) name else character(0)
  before_code <- if (length(before_targets) > 0) {
    paste(
      c("# before", vapply(before_targets, function(col) inspect_code(col, type), character(1))),
      collapse = "\n"
    )
  } else {
    "# before: no source columns (value is created here)"
  }
  after_code <- paste(c("# after", inspect_code(name, type)), collapse = "\n")
  assert_code <- variable_assert_code(v, name, definition)

  code <- render_template("variable_block.R.tmpl", list(
    before_code = before_code,
    transform_code = transform_code,
    after_code = after_code,
    assert_code = assert_code %||% ""
  ))
  code <- sub("\n+$", "", code)

  header_md <- variable_block_header(v, name, map_row, origin)
  list(code = code, header_md = header_md, findings = findings)
}

#' @keywords internal
#' @noRd
mapping_row_for_final_name <- function(mapping, name) {
  hits <- which(!is.na(mapping$final_variable_name) & trimws(mapping$final_variable_name) == name)
  if (length(hits) == 0) return(NULL)
  mapping[hits[1], , drop = FALSE]
}

#' @keywords internal
#' @noRd
variable_block_header <- function(v, name, map_row, origin) {
  parts <- sprintf("### %s", name)
  meta <- c(
    if (!is.null(v$type)) sprintf("type: %s", v$type),
    if (!is.null(v$units)) sprintf("units: %s", v$units),
    sprintf("transformation: %s", origin)
  )
  desc <- if (!is.null(v$description)) as.character(v$description) else NULL
  source_line <- if (!is.null(map_row) && !is.na(map_row$variable_name) && nzchar(trimws(map_row$variable_name))) {
    sprintf(
      "Source: `%s` (%s) in %s (%s).",
      trimws(map_row$variable_name), trimws(map_row$variable_accession),
      trimws(map_row$dataset_accession), trimws(map_row$dataset_name)
    )
  } else {
    NULL
  }
  note_line <- if (!is.null(map_row) && !is.na(map_row$note) && nzchar(trimws(map_row$note))) {
    sprintf("Mapping note: %s", trimws(map_row$note))
  } else {
    NULL
  }
  paste(c(parts, "", desc, source_line, note_line, paste0("*", paste(meta, collapse = "; "), "*")),
        collapse = "\n")
}

#' Runtime inspection line for one column, by target variable type
#' @keywords internal
#' @noRd
inspect_code <- function(col, type) {
  if (identical(type, "continuous")) {
    sprintf("print(summary(df$%s))", col)
  } else if (identical(type, "categorical")) {
    sprintf('print(table(df$%s, useNA = "always"))', col)
  } else {
    sprintf('message(sprintf("%s: %%d distinct values, %%d missing", dplyr::n_distinct(df$%s), sum(is.na(df$%s))))',
            col, col, col)
  }
}

#' @keywords internal
#' @noRd
variable_assert_code <- function(v, name, definition) {
  if (identical(v$type, "categorical") && is.list(v$coding) && length(v$coding) > 0) {
    allowed <- unique(c(names(v$coding), missing_code_for_type(definition, "categorical")))
    allowed <- allowed[!is.na(allowed) & nzchar(allowed)]
    return(sprintf(
      "stopifnot(all(is.na(df$%s) | df$%s %%in%% c(%s)))",
      name, name, chr_literal(allowed)
    ))
  }
  if (identical(v$type, "continuous")) {
    return(sprintf("stopifnot(is.numeric(df$%s) || all(is.na(df$%s)))", name, name))
  }
  NULL
}

#' @keywords internal
#' @noRd
missing_code_for_type <- function(definition, type) {
  mc <- definition$harmonization$missing_codes
  code <- if (identical(type, "continuous")) mc$continuous else mc$categorical
  if (is.null(code) || (length(code) == 1 && is.na(code))) return(NULL)
  as.character(code)
}

#' Compile a rule entry, downgrading unknown-column problems to findings
#'
#' Input columns the rule references but that neither extraction nor the
#' definition produce (structured fields like `prior_exam_composite` inputs
#' are not column-checked by the compiler itself) become a warning finding
#' plus a WARNING comment in the emitted block - the script still generates
#' but will fail loudly at knit time. A rule that cannot compile at all
#' becomes an error finding and a generated `stop()` so the script fails
#' loudly rather than silently skipping the variable.
#' @keywords internal
#' @noRd
compile_entry_guarded <- function(entry, output, universe, exam) {
  findings <- empty_findings()

  known <- c(universe, output, RULE_EXPR_ALLOWED_LITERALS)
  unknown <- setdiff(rule_entry_input_columns(entry), known)
  if (length(unknown) > 0) {
    findings <- new_finding(
      "rule_input_unknown", "warning", exam = exam, column = output,
      message = sprintf(
        "rule for '%s' references column(s) extraction does not produce: %s",
        output, paste(unknown, collapse = ", ")
      )
    )
  }

  compile_error <- NULL
  code <- tryCatch(
    compile_rule_entry(entry, output = output, allowed_columns = c(universe, unknown, output)),
    error = function(e) {
      compile_error <<- conditionMessage(e)
      NULL
    }
  )

  if (is.null(code)) {
    findings <- bind_findings(findings, new_finding(
      "rule_compile_error", "error", exam = exam, column = output,
      message = sprintf("rule for '%s' failed to compile: %s", output, compile_error)
    ))
    msg <- gsub('"', "'", gsub("\n", " ", compile_error), fixed = TRUE)
    return(list(
      code = sprintf('stop("rule for %s failed to compile at generation time: %s")', output, msg),
      findings = findings
    ))
  }

  if (length(unknown) > 0) {
    code <- paste0(
      sprintf(
        "# WARNING: input column(s) not produced by extraction or the definition: %s\n",
        paste(unknown, collapse = ", ")
      ),
      code
    )
  }
  list(code = code, findings = findings)
}

#' @keywords internal
#' @noRd
rule_entry_input_columns <- function(entry) {
  if (is.null(entry)) return(character(0))
  rule_referenced_columns(list(entry))
}

# ---- definition-derivation expansion ------------------------------------------

#' Instantiate a definition variable's `derivation` as a rules-style entry
#' for one exam (all exam-specific references expanded, e.g. `GLU_EX` ->
#' `GLU_E4`)
#' @keywords internal
#' @noRd
derivation_to_rule_entry <- function(v, definition, exam) {
  entry <- v$derivation
  entry$type <- entry$type %||% v$type
  expand_name <- function(x) expand_expr_for_exam(x, definition, exam)
  for (field in c("input", "value_from", "yes_no_input", "qualifier_input")) {
    if (!is.null(entry[[field]])) entry[[field]] <- expand_name(entry[[field]])
  }
  if (!is.null(entry$inputs)) entry$inputs <- lapply(entry$inputs, expand_name)
  if (!is.null(entry$conditions)) entry$conditions <- lapply(entry$conditions, expand_name)
  if (!is.null(entry$exclude_if)) entry$exclude_if <- lapply(entry$exclude_if, expand_name)
  if (!is.null(entry$cases)) {
    entry$cases <- lapply(entry$cases, function(cs) {
      if (!is.null(cs$when)) cs$when <- expand_name(cs$when)
      cs
    })
  }
  entry
}

#' Expand every exam-specific definition variable name inside an expression
#' string (word-boundary replacement, e.g. `"Fast_EX == 1"` -> `"Fast_E4 == 1"`)
#' @keywords internal
#' @noRd
expand_expr_for_exam <- function(expr, definition, exam) {
  expanded <- definition_names_for_exam(definition, exam)
  original <- vapply(definition$variables, `[[`, character(1), "name")
  for (k in seq_along(original)) {
    if (identical(original[k], expanded[k])) next
    expr <- gsub(paste0("\\b", original[k], "\\b"), expanded[k], expr)
  }
  expr
}

# ---- blanking rules ------------------------------------------------------------

#' @keywords internal
#' @noRd
build_blanking_chunk <- function(rule, index, definition, universe, exam) {
  findings <- empty_findings()

  when_expr <- expand_expr_for_exam(rule$when, definition, exam)
  check <- validate_expression(when_expr, allowed_columns = universe)
  if (!check$valid) {
    findings <- new_finding(
      "blanking_rule_invalid", "error", exam = exam,
      message = sprintf("blanking_rules[%d]: %s", index, check$error)
    )
    return(list(chunk = NULL, findings = findings))
  }

  targets <- blanking_targets(rule, definition, exam)
  if (length(targets) == 0) {
    findings <- new_finding(
      "blanking_rule_no_targets", "warning", exam = exam,
      message = sprintf("blanking_rules[%d] resolved to no target columns; skipped", index)
    )
    return(list(chunk = NULL, findings = findings))
  }

  escape_pct <- function(x) gsub("%", "%%", x, fixed = TRUE)
  code <- render_template("blanking_rule.R.tmpl", list(
    when_expr = when_expr,
    when_label = escape_pct(when_expr),
    targets_label = escape_pct(paste(targets, collapse = ", ")),
    target_vector = chr_literal(targets)
  ))
  list(chunk = chunk_r(paste0("blanking-", index), sub("\n+$", "", code)), findings = findings)
}

#' Resolve a blanking rule's `set_na` list to expanded column names for one exam
#' @keywords internal
#' @noRd
blanking_targets <- function(rule, definition, exam) {
  expanded <- definition_names_for_exam(definition, exam)
  original <- vapply(definition$variables, `[[`, character(1), "name")
  targets <- character(0)
  for (target in rule$set_na) {
    if (is.list(target) && !is.null(target$group)) {
      tagged <- vapply(definition$variables, function(v) target$group %in% unlist(v$tags), logical(1))
      targets <- c(targets, expanded[tagged])
    } else if (is.character(target)) {
      hit <- match(target, original)
      targets <- c(targets, if (!is.na(hit)) expanded[hit] else target)
    }
  }
  unique(targets)
}

# ---- output data dictionary (SPEC 5.4) -----------------------------------------

#' Build the generated output data dictionary for one exam (SPEC section 5.4)
#'
#' One row per output column of the cleaned per-exam file: harmonized name,
#' type, units, coding, missing convention, source dbGaP accessions, the
#' transformation applied (from the rule library entry), and the definition's
#' description. Replaces the step done manually in Excel today.
#'
#' @inheritParams build_cleaning_script_model
#' @return a data.frame, one row per definition variable in definition order
#' @export
build_output_data_dictionary <- function(definition, mapping, rules, exam) {
  expanded <- definition_names_for_exam(definition, exam)
  rule_entries <- if (!is.null(rules)) rules$exams[[as.character(exam)]] else NULL

  rows <- lapply(seq_along(definition$variables), function(i) {
    v <- definition$variables[[i]]
    name <- expanded[i]
    map_row <- mapping_row_for_final_name(mapping, name)
    entry <- rule_entries[[name]]

    transformation <- if (!is.null(entry)) {
      describe_rule_entry(entry)
    } else if (!is.null(v$derivation)) {
      paste0(describe_rule_entry(v$derivation), " (from definition)")
    } else if (!is.null(map_row) && identical(trimws(map_row$source_type), "dbgap_variable")) {
      sprintf("direct copy of %s", trimws(map_row$variable_name))
    } else if (!is.null(map_row) && identical(trimws(map_row$source_type), "not_available")) {
      "not available: filled with the missing-value convention"
    } else {
      ""
    }

    coding <- if (is.list(v$coding)) {
      paste(sprintf("%s=%s", names(v$coding), unlist(v$coding)), collapse = "; ")
    } else if (!is.null(v$coding)) {
      as.character(v$coding)
    } else {
      ""
    }

    data.frame(
      variable = name,
      type = v$type %||% "",
      units = v$units %||% "",
      coding = coding,
      missing_convention = as.character(v$missing_convention %||% ""),
      source_dataset = if (!is.null(map_row)) na_to_blank(map_row$dataset_accession) else "",
      source_variable = if (!is.null(map_row)) {
        paste0(na_to_blank(map_row$variable_name),
               if (!is.na(map_row$variable_accession) && nzchar(trimws(map_row$variable_accession))) {
                 sprintf(" (%s)", trimws(map_row$variable_accession))
               } else "")
      } else "",
      transformation = transformation,
      note = as.character(v$description %||% ""),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' @keywords internal
#' @noRd
na_to_blank <- function(x) {
  x <- trimws(as.character(x))
  if (length(x) == 0 || is.na(x)) "" else x
}

#' One-line human-readable summary of a rule entry (single rule or chain)
#' @keywords internal
#' @noRd
describe_rule_entry <- function(entry) {
  steps <- if (is.null(entry$rule)) entry else list(entry)
  paste(vapply(steps, describe_rule_step, character(1)), collapse = " | ")
}

#' @keywords internal
#' @noRd
describe_rule_step <- function(step) {
  switch(
    step$rule %||% "?",
    map_values = ,
    recode_sex = sprintf(
      "%s: %s%s", step$rule,
      paste(sprintf("%s->%s", names(step$mapping), unlist(step$mapping)), collapse = ", "),
      if (!is.null(step$na_to)) sprintf(", NA->%s", step$na_to) else ""
    ),
    unit_convert = sprintf(
      "unit_convert: %s%s",
      if (!is.null(step$expression)) step$expression else {
        sprintf("%s %s %s", step$input, if (identical(step$operation %||% "multiply", "divide")) "/" else "x", step$factor)
      },
      if (!is.null(step$citation)) sprintf(" (%s)", step$citation) else ""
    ),
    conditional_value = sprintf(
      "conditional_value: %s when %s%s",
      step$value_from,
      if (length(step$conditions) > 0) paste(unlist(step$conditions), collapse = " & ") else "always",
      if (length(step$exclude_if) > 0) sprintf("; NA if %s", paste(unlist(step$exclude_if), collapse = " | ")) else ""
    ),
    any_of = sprintf("any_of: %s == %s", paste(unlist(step$inputs), collapse = ", "), step$equals %||% "1"),
    threshold_flag = sprintf("threshold_flag: %s %s %s", step$input, step$operator %||% "<", step$threshold),
    prior_exam_composite = sprintf("prior_exam_composite: %s", paste(unlist(step$inputs), collapse = ", ")),
    constant = sprintf("constant: %s", step$value),
    not_available_fill = sprintf(
      "not available: filled with %s",
      if (is.null(step$missing_code)) "NA" else step$missing_code
    ),
    flag_with_exclusion_list = sprintf(
      "flag_with_exclusion_list: %s + %s (%d excluded qualifiers)",
      step$yes_no_input, step$qualifier_input, length(unlist(step$exclusion_list))
    ),
    case_when_generic = sprintf("case_when_generic: %d cases", length(step$cases)),
    step$rule %||% "?"
  )
}
