#' Plan the per-dataset extraction work for one exam (SPEC section 4 step 2)
#'
#' Groups the mapping's extraction-relevant rows (`source_type` in
#' dbgap_variable / helper / merge_key) by dataset and resolves, per dataset:
#' the consent-group file relpaths, the VARNAMEs to select, and the rename
#' map (final names for dbgap_variable rows, `VARNAME_derive_<target>` names
#' for helpers, `Subject_ID` for merge keys). The dataset configured as the
#' Subject-ID linkage source is planned separately (`linkage`), since its
#' dbGaP-added ID column has no phv accession and is merged by its own chunk.
#'
#' @param mapping a mapping data.frame (the `data` element of [parse_mapping_csv()])
#' @param config a project configuration list (see [read_project_config()])
#' @param exam exam identifier
#' @param rules optional rules list (see [read_rules()]); used to resolve
#'   helper column names from the columns the exam's rules reference
#' @return a list: `datasets` (ordered list of per-dataset plans), `linkage`
#'   (linkage plan or `NULL`), `output_columns` (all column names the
#'   extraction produces), and `findings`
#' @export
extraction_plan <- function(mapping, config, exam, rules = NULL) {
  findings <- empty_findings()

  st <- trimws(mapping$source_type)
  relevant <- !is.na(st) & st %in% c("dbgap_variable", "helper", "merge_key") &
    !is.na(mapping$dataset_accession) & nzchar(trimws(mapping$dataset_accession))
  rows <- mapping[relevant, , drop = FALSE]
  rows$source_type <- trimws(rows$source_type)
  rows$dataset_accession <- trimws(rows$dataset_accession)
  rows$variable_name <- trimws(rows$variable_name)

  linkage <- NULL
  linkage_base <- if (!is.null(config$linkage)) extract_base_id(config$linkage$dataset_accession) else NA_character_
  is_linkage_row <- !is.na(linkage_base) & extract_base_id(rows$dataset_accession) == linkage_base
  if (!is.null(config$linkage)) {
    linkage <- list(
      relpath = linkage_file_relpath(config),
      label = sprintf("%s (%s) Subject-ID linkage", config$linkage$dataset_accession, config$linkage$dataset_name),
      subject_id_column = config$linkage$subject_id_column,
      dbgap_id_column = config$linkage$dbgap_id_column
    )
  } else if (any(grepl("^dbgap", tolower(trimws(mapping$final_variable_name))))) {
    findings <- bind_findings(findings, new_finding(
      "linkage_unconfigured", "warning", exam = exam,
      message = "mapping appears to expect a dbGaP Subject-ID column but the project config has no 'linkage' block; no linkage merge will be generated"
    ))
  }
  rows <- rows[!is_linkage_row, , drop = FALSE]

  rule_entries <- if (!is.null(rules)) rules$exams[[as.character(exam)]] else NULL
  rule_columns <- rule_referenced_columns(rule_entries)

  datasets <- list()
  for (accession in unique(rows$dataset_accession)) {
    d <- rows[rows$dataset_accession == accession, , drop = FALSE]
    dataset_name <- first_non_blank(d$dataset_name)
    if (is.na(dataset_name)) {
      findings <- bind_findings(findings, new_finding(
        "dataset_name_missing", "error", exam = exam, column = "dataset_name",
        message = sprintf("dataset '%s' has no dataset_name; cannot expand its file path template", accession)
      ))
      next
    }

    old_names <- character(0)
    new_names <- character(0)
    for (i in seq_len(nrow(d))) {
      varname <- d$variable_name[i]
      if (is.na(varname) || !nzchar(varname)) next
      new_name <- switch(
        d$source_type[i],
        merge_key = "Subject_ID",
        dbgap_variable = trimws(d$final_variable_name[i]),
        helper = {
          resolved <- resolve_helper_name(varname, d$note[i], rule_columns)
          if (!resolved$resolved) {
            findings <- bind_findings(findings, new_finding(
              "helper_name_unresolved", "warning", exam = exam, column = "variable_name",
              message = sprintf(
                "helper '%s' (%s): no '%s_derive_<target>' name found in its note or in the exam's rules; it keeps its dbGaP VARNAME",
                varname, accession, varname
              )
            ))
          }
          resolved$name
        }
      )
      if (is.na(new_name) || !nzchar(new_name)) next
      old_names <- c(old_names, varname)
      new_names <- c(new_names, new_name)
    }

    keep <- !duplicated(paste(old_names, new_names))
    old_names <- old_names[keep]
    new_names <- new_names[keep]

    conflicted <- old_names[duplicated(old_names)]
    if (length(conflicted) > 0) {
      findings <- bind_findings(findings, new_finding(
        "rename_conflict", "error", exam = exam, column = "variable_name",
        message = sprintf(
          "dataset '%s': VARNAME '%s' is mapped to more than one output name",
          accession, unique(conflicted)
        )
      ))
    }

    # Subject_ID first, then everything else in mapping order
    ord <- order(new_names != "Subject_ID")
    old_names <- old_names[ord]
    new_names <- new_names[ord]

    relpaths <- vapply(config$consent_groups, function(cg) {
      dbgap_file_relpath(config, accession, dataset_name, cg)
    }, character(1))
    names(relpaths) <- vapply(config$consent_groups, `[[`, character(1), "suffix")

    datasets[[accession]] <- list(
      accession = accession,
      name = dataset_name,
      label = sprintf("%s (%s)", accession, dataset_name),
      object = dataset_object_name(accession),
      relpaths = relpaths,
      varnames = old_names,
      renames = stats::setNames(new_names, old_names)
    )
  }

  output_columns <- unique(c(
    unlist(lapply(datasets, function(d) unname(d$renames))),
    if (!is.null(linkage)) linkage$dbgap_id_column
  ))

  list(datasets = datasets, linkage = linkage, output_columns = output_columns, findings = findings)
}

#' @keywords internal
#' @noRd
first_non_blank <- function(x) {
  x <- trimws(x)
  hit <- x[!is.na(x) & nzchar(x)]
  if (length(hit) > 0) hit[1] else NA_character_
}

#' @keywords internal
#' @noRd
dataset_object_name <- function(accession) {
  paste0("df_", gsub("[^A-Za-z0-9]+", "_", pht_template_token(accession)))
}

#' Column names referenced by an exam's rule entries (structured fields + expressions)
#' @keywords internal
#' @noRd
rule_referenced_columns <- function(entries) {
  if (is.null(entries)) return(character(0))
  cols <- character(0)
  for (entry in entries) {
    steps <- if (is.null(entry$rule)) entry else list(entry)
    for (step in steps) {
      cols <- c(
        cols, step$input, unlist(step$inputs, use.names = FALSE), step$value_from,
        step$yes_no_input, step$qualifier_input
      )
      exprs <- c(
        unlist(step$conditions, use.names = FALSE),
        unlist(step$exclude_if, use.names = FALSE),
        vapply(step$cases %||% list(), function(cs) cs$when %||% NA_character_, character(1))
      )
      for (e in exprs) {
        if (is.na(e)) next
        vars <- tryCatch(all.vars(parse(text = e)), error = function(err) character(0))
        cols <- c(cols, vars)
      }
    }
  }
  unique(cols[!is.na(cols) & nzchar(cols)])
}

#' Resolve a helper row's extracted column name (SPEC section 4 step 2)
#'
#' Helpers keep `VARNAME_derive_<target>`-style names. Resolution order: an
#' explicit `*_derive_*` token in the mapping row's note, then a column of
#' that form referenced by the exam's rules, then (unresolved) the raw
#' VARNAME.
#' @keywords internal
#' @noRd
resolve_helper_name <- function(varname, note, rule_columns) {
  if (!is.na(note)) {
    m <- regmatches(note, regexpr("[A-Za-z][A-Za-z0-9._]*_derive_[A-Za-z0-9._]+", note))
    if (length(m) == 1 && nzchar(m)) return(list(name = m, resolved = TRUE))
  }
  hits <- grep(paste0("^", varname, "_derive_"), rule_columns, value = TRUE)
  if (length(hits) >= 1) return(list(name = hits[1], resolved = TRUE))
  list(name = varname, resolved = FALSE)
}

#' Build the extraction R Markdown script model for one exam (SPEC section 4)
#'
#' @inheritParams extraction_plan
#' @param raw_dd_file file name of the generation-time raw data dictionary
#'   CSV expected to sit next to the rendered Rmd (see
#'   [build_raw_data_dictionary()]); defaults to the standard name
#' @return a list: `model` (a [script_model()]) and `findings`
#' @export
build_extraction_script_model <- function(mapping, config, exam, rules = NULL,
                                          raw_dd_file = NULL) {
  plan <- extraction_plan(mapping, config, exam, rules)
  findings <- plan$findings
  project <- config$project
  raw_subdir <- config$paths$raw_data_subdir %||% "raw_data"
  raw_dd_file <- raw_dd_file %||% default_raw_dd_file(config, exam)

  params <- list(
    exam = as.character(exam),
    cohort = project$cohort_label,
    analyst = project$analyst,
    date_string = project$date_string,
    data_mode = "gsutil",
    dbgap_root = config$paths$dbgap_root %||% "",
    output_root = config$paths$output_root %||% "",
    workdir = ".",
    functions_path = "functions.R",
    raw_dd_file = raw_dd_file
  )

  chunks <- list(
    chunk_md(render_template("extraction_intro.md.tmpl", list(
      cohort = project$cohort_label,
      exam = as.character(exam),
      study = project$study_accession,
      n_datasets = length(plan$datasets)
    ))),
    chunk_r("setup", render_template("extraction_setup.R.tmpl"), options = "message=FALSE")
  )

  for (d in plan$datasets) {
    targets <- d$renames[d$renames != "Subject_ID"]
    target_lines <- if (length(targets) > 0) {
      paste(sprintf("- `%s` -> `%s`", names(targets), unname(targets)), collapse = "\n")
    } else {
      "- (merge key only)"
    }
    chunks <- c(chunks, list(
      chunk_md(sprintf("## %s\n\n%s", d$label, target_lines)),
      chunk_r(paste0("extract-", d$accession), render_template("dataset_acquisition.R.tmpl", list(
        dataset_label = d$label,
        dataset_accession = d$accession,
        object = d$object,
        files_vector = paste(
          sprintf('  %s = "%s"', names(d$relpaths), unname(d$relpaths)),
          collapse = ",\n"
        ),
        varname_vector = chr_literal(d$varnames),
        rename_lines = paste(
          sprintf("    `%s` = `%s`", unname(d$renames), names(d$renames)),
          collapse = ",\n"
        )
      )))
    ))
  }

  frame_list <- paste(
    vapply(plan$datasets, function(d) sprintf("  `%s` = %s", d$accession, d$object), character(1)),
    collapse = ",\n"
  )
  chunks <- c(chunks, list(
    chunk_md("## Combine all dataset frames"),
    chunk_r("merge-datasets", render_template("merge_datasets.R.tmpl", list(frame_list = frame_list)))
  ))

  if (!is.null(plan$linkage)) {
    chunks <- c(chunks, list(
      chunk_md("## dbGaP Subject-ID linkage"),
      chunk_r("linkage-merge", render_template("linkage_merge.R.tmpl", list(
        linkage_label = plan$linkage$label,
        linkage_relpath = plan$linkage$relpath,
        subject_id_column = plan$linkage$subject_id_column,
        dbgap_id_column = plan$linkage$dbgap_id_column
      )))
    ))
  }

  chunks <- c(chunks, list(
    chunk_md("## QC"),
    chunk_r("qc", render_template("extraction_qc.R.tmpl")),
    chunk_md("## Outputs"),
    chunk_r("outputs", render_template("extraction_outputs.R.tmpl", list(raw_subdir = raw_subdir))),
    chunk_r("session-info", "sessionInfo()")
  ))

  model <- script_model(
    kind = "extraction",
    title = sprintf("%s Exam %s dbGaP variable extraction (generated)", project$cohort_label, exam),
    params = params,
    chunks = chunks
  )
  list(model = model, plan = plan, findings = findings)
}

#' @keywords internal
#' @noRd
default_raw_dd_file <- function(config, exam) {
  sprintf(
    "%s_Exam%s_raw_datadictionary_%s_%s.csv",
    config$project$cohort_label, exam, config$project$analyst, config$project$date_string
  )
}
