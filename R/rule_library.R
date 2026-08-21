#' Cleaning rule library (SPEC section 5.3)
#'
#' Every rule type here is generic and parameterized: it contains no
#' harmonization-specific column or trait names, so a new harmonization
#' definition can reuse the library without any code changes. Each compiler
#' below emits a self-contained code block that works on a data frame bound
#' to the name `df` (the convention the cleaning Rmd template's per-variable
#' blocks use), with an explanatory leading comment. See [compile_rule()] for
#' the dispatcher and [compile_rule_entry()] for rules.yaml's chained-step
#' form.

#' @keywords internal
#' @noRd
rule_comment <- function(text) paste0("# ", text)

#' Quote a value (or vector of values) as an R double-quoted string literal
#' @keywords internal
#' @noRd
quote_chr <- function(x) {
  x <- as.character(x)
  ifelse(is.na(x), "NA_character_", paste0('"', gsub('"', '\\"', x, fixed = TRUE), '"'))
}

#' The NA literal appropriate for a variable `type` ("continuous" -> numeric NA)
#' @keywords internal
#' @noRd
na_literal <- function(type) if (identical(type, "continuous")) "NA_real_" else "NA_character_"

#' Build a `df <- df %>% dplyr::mutate(<output> = dplyr::case_when(...))` code block
#' @param output output column name
#' @param branches character vector of already-formatted `"<cond> ~ <value>"` lines,
#'   in evaluation order (case_when semantics: first match wins)
#' @param comment optional leading `#` comment line
#' @return a character scalar (multi-line)
#' @keywords internal
#' @noRd
build_case_when_mutate <- function(output, branches, comment = NULL) {
  trailing <- c(rep(",", length(branches) - 1), "")
  paste(c(
    if (!is.null(comment)) rule_comment(comment),
    "df <- df %>%",
    sprintf("  dplyr::mutate(%s = dplyr::case_when(", output),
    paste0("    ", branches, trailing),
    "  ))"
  ), collapse = "\n")
}

# ---- map_values / recode_sex ------------------------------------------------

#' @keywords internal
#' @noRd
compile_map_values <- function(rule, output) {
  input <- rule$input
  if (is.null(input)) stop("map_values rule requires 'input'", call. = FALSE)
  assert_valid_identifier(input, "input")
  assert_valid_identifier(output, "output")

  mapping <- rule$mapping
  if (is.null(mapping) || length(mapping) == 0 || is.null(names(mapping)) || any(!nzchar(names(mapping)))) {
    stop("map_values rule requires a non-empty, named 'mapping' (code -> value)", call. = FALSE)
  }
  codes <- names(mapping)
  values <- unlist(mapping, use.names = FALSE)

  branches <- character(0)
  if (!is.null(rule$na_to)) {
    branches <- c(branches, sprintf("is.na(%s) ~ %s", input, quote_chr(rule$na_to)))
  }
  branches <- c(branches, sprintf("%s == %s ~ %s", input, quote_chr(codes), quote_chr(values)))
  branches <- c(branches, sprintf("TRUE ~ as.character(%s)", input))

  build_case_when_mutate(
    output, branches,
    comment = sprintf("%s: recode raw codes to the harmonized value set", rule$rule %||% "map_values")
  )
}

# ---- unit_convert -----------------------------------------------------------

#' @keywords internal
#' @noRd
compile_unit_convert <- function(rule, output) {
  input <- rule$input
  if (is.null(input)) stop("unit_convert rule requires 'input'", call. = FALSE)
  assert_valid_identifier(input, "input")
  assert_valid_identifier(output, "output")

  if (!is.null(rule$expression)) {
    check <- validate_expression(rule$expression, allowed_columns = input)
    if (!check$valid) stop(check$error, call. = FALSE)
    expr <- rule$expression
    label <- rule$expression
  } else {
    factor <- rule$factor
    if (is.null(factor) || !is.numeric(factor)) {
      stop("unit_convert rule requires a numeric 'factor' (or an 'expression')", call. = FALSE)
    }
    operation <- rule$operation %||% "multiply"
    if (!(operation %in% c("multiply", "divide"))) {
      stop(sprintf("unit_convert 'operation' must be 'multiply' or 'divide' (got '%s')", operation), call. = FALSE)
    }
    op_symbol <- if (operation == "multiply") "*" else "/"
    expr <- sprintf("%s %s %s", input, op_symbol, format(factor, scientific = FALSE))
    label <- expr
  }

  comment <- paste0(
    "unit_convert: ", label,
    if (!is.null(rule$citation)) paste0(" (citation: ", rule$citation, ")") else ""
  )

  paste(c(
    rule_comment(comment),
    "df <- df %>%",
    sprintf("  dplyr::mutate(%s = %s)", output, expr)
  ), collapse = "\n")
}

# ---- any_of ------------------------------------------------------------------

#' @keywords internal
#' @noRd
compile_any_of <- function(rule, output) {
  inputs <- unlist(rule$inputs, use.names = FALSE)
  if (is.null(inputs) || length(inputs) < 1) stop("any_of rule requires a non-empty 'inputs' list", call. = FALSE)
  for (i in inputs) assert_valid_identifier(i, "inputs")
  assert_valid_identifier(output, "output")

  equals <- as.character(rule$equals %||% "1")
  na_values <- unlist(rule$na_values, use.names = FALSE)
  true_value <- as.character(rule$output_true %||% "1")
  false_value <- as.character(rule$output_false %||% "0")
  na_value <- rule$na_value

  hit_clause <- paste(sprintf("%s == %s", inputs, quote_chr(equals)), collapse = " | ")
  branches <- sprintf("%s ~ %s", hit_clause, quote_chr(true_value))

  if (!is.null(na_value)) {
    missing_terms <- if (length(na_values) > 0) {
      sprintf("(is.na(%s) | %s %%in%% c(%s))", inputs, inputs, paste(quote_chr(na_values), collapse = ", "))
    } else {
      sprintf("is.na(%s)", inputs)
    }
    branches <- c(branches, sprintf("%s ~ %s", paste(missing_terms, collapse = " & "), quote_chr(na_value)))
  }

  branches <- c(branches, sprintf("TRUE ~ %s", quote_chr(false_value)))

  build_case_when_mutate(output, branches, comment = "any_of: true if any named input equals the target value")
}

# ---- case_when_generic --------------------------------------------------------

#' @keywords internal
#' @noRd
compile_case_when_generic <- function(rule, output, allowed_columns = NULL) {
  cases <- rule$cases
  if (is.null(cases) || length(cases) == 0) stop("case_when_generic rule requires a non-empty 'cases' list", call. = FALSE)
  assert_valid_identifier(output, "output")

  branches <- vapply(cases, function(cs) {
    when <- cs$when
    value <- cs$value
    if (is.null(when) || is.null(value)) stop("each case_when_generic case requires 'when' and 'value'", call. = FALSE)
    assert_valid_expression(when, allowed_columns)
    sprintf("%s ~ %s", when, quote_chr(as.character(value)))
  }, character(1))

  else_value <- rule[["else"]]
  else_branch <- if (is.null(else_value) || (length(else_value) == 1 && is.na(else_value))) {
    "TRUE ~ NA_character_"
  } else {
    sprintf("TRUE ~ %s", quote_chr(as.character(else_value)))
  }

  build_case_when_mutate(output, c(branches, else_branch), comment = "case_when_generic: value-set derivation over named input columns")
}

# ---- flag_with_exclusion_list -------------------------------------------------

#' @keywords internal
#' @noRd
compile_flag_with_exclusion_list <- function(rule, output) {
  yes_no_input <- rule$yes_no_input
  qualifier_input <- rule$qualifier_input
  if (is.null(yes_no_input) || is.null(qualifier_input)) {
    stop("flag_with_exclusion_list rule requires 'yes_no_input' and 'qualifier_input'", call. = FALSE)
  }
  assert_valid_identifier(yes_no_input, "yes_no_input")
  assert_valid_identifier(qualifier_input, "qualifier_input")
  assert_valid_identifier(output, "output")

  exclusion_list <- unlist(rule$exclusion_list, use.names = FALSE)
  if (is.null(exclusion_list) || length(exclusion_list) == 0) {
    stop("flag_with_exclusion_list rule requires a non-empty 'exclusion_list'", call. = FALSE)
  }
  yes_value <- as.character(rule$yes_value %||% "Y")
  no_value <- as.character(rule$no_value %||% "N")
  true_value <- as.character(rule$true_value %||% "1")
  false_value <- as.character(rule$false_value %||% "0")
  na_value <- as.character(rule$na_value %||% "-9")

  match_type <- rule$match_type %||% "exact"
  qualifier_clause <- if (identical(match_type, "regex")) {
    sprintf("grepl(%s, %s)", quote_chr(paste(exclusion_list, collapse = "|")), qualifier_input)
  } else {
    sprintf("%s %%in%% c(%s)", qualifier_input, paste(quote_chr(exclusion_list), collapse = ", "))
  }

  branches <- c(
    sprintf("%s == %s ~ %s", yes_no_input, quote_chr(no_value), quote_chr(false_value)),
    sprintf("is.na(%s) | %s != %s ~ %s", yes_no_input, yes_no_input, quote_chr(yes_value), quote_chr(na_value)),
    sprintf("%s ~ %s", qualifier_clause, quote_chr(false_value)),
    sprintf("TRUE ~ %s", quote_chr(true_value))
  )

  mutate_block <- build_case_when_mutate(
    output, branches,
    comment = "flag_with_exclusion_list: yes/no + free-text qualifier, excluding listed qualifiers"
  )

  freq_table <- paste0(
    rule_comment("qualifier frequency table (extend exclusion_list above as needed)"), "\n",
    sprintf("print(table(df$%s[df$%s == %s], useNA = \"always\"))", qualifier_input, yes_no_input, quote_chr(yes_value))
  )

  paste(mutate_block, freq_table, sep = "\n\n")
}

# ---- conditional_value ---------------------------------------------------------

#' @keywords internal
#' @noRd
compile_conditional_value <- function(rule, output, allowed_columns = NULL) {
  value_from <- rule$value_from
  if (is.null(value_from)) stop("conditional_value rule requires 'value_from'", call. = FALSE)
  assert_valid_identifier(value_from, "value_from")
  assert_valid_identifier(output, "output")

  type <- rule$type %||% "continuous"
  na_lit <- na_literal(type)

  conditions <- unlist(rule$conditions, use.names = FALSE)
  for (cond in conditions) assert_valid_expression(cond, allowed_columns)

  exclude_if <- unlist(rule$exclude_if, use.names = FALSE)
  for (cond in exclude_if) assert_valid_expression(cond, allowed_columns)

  branches <- sprintf("is.na(%s) ~ %s", value_from, na_lit)
  if (length(conditions) > 0) {
    branches <- c(branches, sprintf("!(%s) ~ %s", paste(sprintf("(%s)", conditions), collapse = " & "), na_lit))
  }
  if (length(exclude_if) > 0) {
    branches <- c(branches, sprintf("(%s) ~ %s", paste(sprintf("(%s)", exclude_if), collapse = " | "), na_lit))
  }

  else_value <- rule[["else"]]
  else_branch <- if (is.null(else_value) || (length(else_value) == 1 && is.na(else_value))) {
    sprintf("TRUE ~ %s", value_from)
  } else if (identical(type, "continuous")) {
    sprintf("TRUE ~ %s", format(else_value, scientific = FALSE))
  } else {
    sprintf("TRUE ~ %s", quote_chr(as.character(else_value)))
  }
  branches <- c(branches, else_branch)

  build_case_when_mutate(
    output, branches,
    comment = sprintf("conditional_value: %s passed through only when its conditions hold", value_from)
  )
}

# ---- threshold_flag ------------------------------------------------------------

#' @keywords internal
#' @noRd
compile_threshold_flag <- function(rule, output) {
  input <- rule$input
  if (is.null(input)) stop("threshold_flag rule requires 'input'", call. = FALSE)
  assert_valid_identifier(input, "input")
  assert_valid_identifier(output, "output")

  operator <- rule$operator %||% "<"
  if (!(operator %in% c("<", "<=", ">", ">=", "==", "!="))) {
    stop(sprintf("threshold_flag 'operator' must be one of <, <=, >, >=, ==, != (got '%s')", operator), call. = FALSE)
  }
  threshold <- rule$threshold
  if (is.null(threshold) || !is.numeric(threshold)) {
    stop("threshold_flag rule requires a numeric 'threshold'", call. = FALSE)
  }
  true_value <- as.character(rule$true_value %||% "1")
  false_value <- as.character(rule$false_value %||% "0")
  na_value <- rule$na_value

  branches <- character(0)
  if (!is.null(na_value)) branches <- c(branches, sprintf("is.na(%s) ~ %s", input, quote_chr(na_value)))
  branches <- c(
    branches,
    sprintf("%s %s %s ~ %s", input, operator, format(threshold, scientific = FALSE), quote_chr(true_value)),
    sprintf("TRUE ~ %s", quote_chr(false_value))
  )

  build_case_when_mutate(
    output, branches,
    comment = sprintf("threshold_flag: %s %s %s", input, operator, format(threshold, scientific = FALSE))
  )
}

# ---- prior_exam_composite -------------------------------------------------------

#' @keywords internal
#' @noRd
compile_prior_exam_composite <- function(rule, output) {
  inputs <- unlist(rule$inputs, use.names = FALSE)
  if (is.null(inputs) || length(inputs) < 2) {
    stop("prior_exam_composite rule requires an 'inputs' list of 2 or more prior-exam columns", call. = FALSE)
  }
  for (i in inputs) assert_valid_identifier(i, "inputs")
  assert_valid_identifier(output, "output")

  t_value <- as.character(rule$t_value %||% "T")
  positive_value <- as.character(rule$positive_value %||% "1")
  output_true <- as.character(rule$output_true %||% "1")
  output_false <- as.character(rule$output_false %||% "0")

  branches <- c(
    sprintf("%s ~ NA_character_", paste(sprintf("%s == %s", inputs, quote_chr(t_value)), collapse = " & ")),
    sprintf("%s ~ NA_character_", paste(sprintf("is.na(%s)", inputs), collapse = " & ")),
    sprintf("%s ~ %s", paste(sprintf("%s == %s", inputs, quote_chr(positive_value)), collapse = " | "), quote_chr(output_true)),
    sprintf("TRUE ~ %s", quote_chr(output_false))
  )

  build_case_when_mutate(output, branches, comment = "prior_exam_composite: diabetes status composite across prior exams")
}

# ---- constant / not_available_fill -----------------------------------------------

#' @keywords internal
#' @noRd
compile_constant <- function(rule, output) {
  if (is.null(rule$value)) stop("constant rule requires 'value'", call. = FALSE)
  assert_valid_identifier(output, "output")
  type <- rule$type %||% "string"
  value_code <- if (identical(type, "numeric")) format(rule$value, scientific = FALSE) else quote_chr(as.character(rule$value))
  paste(c(
    rule_comment(sprintf("constant: every row gets the fixed value %s", value_code)),
    "df <- df %>%",
    sprintf("  dplyr::mutate(%s = %s)", output, value_code)
  ), collapse = "\n")
}

#' @keywords internal
#' @noRd
compile_not_available_fill <- function(rule, output) {
  assert_valid_identifier(output, "output")
  type <- rule$type %||% "categorical"
  missing_code <- rule$missing_code
  value_code <- if (is.null(missing_code)) {
    na_literal(type)
  } else if (identical(type, "continuous")) {
    format(missing_code, scientific = FALSE)
  } else {
    quote_chr(as.character(missing_code))
  }
  paste(c(
    rule_comment("not_available_fill: source has no equivalent variable; fill with the missing-value convention"),
    "df <- df %>%",
    sprintf("  dplyr::mutate(%s = %s)", output, value_code)
  ), collapse = "\n")
}

# ---- dispatcher -------------------------------------------------------------------

#' Compile one cleaning rule (SPEC 5.3) into generated dplyr code
#'
#' Dispatches on `rule$rule` to the matching rule-type compiler. Every
#' compiler emits a self-contained `df <- df %>% dplyr::mutate(...)` block
#' (working on a data frame named `df`, matching the variable-block
#' convention the cleaning Rmd template splices these into) with an
#' explanatory leading comment. Rule types are generic and parameterized -
#' none of them may be written with knowledge of any particular
#' harmonization definition's variable names (SPEC section 5.3).
#'
#' @param rule a single rule entry (a named list, e.g. one step of a
#'   rules.yaml entry, or hand-built for a test) with a `rule` field naming
#'   one of [DEFINITION_RULE_TYPES]
#' @param output the output column name this rule assigns; defaults to `rule$output`
#' @param allowed_columns character vector of column names any free-form
#'   expression in this rule (`case_when_generic` `when` clauses,
#'   `conditional_value` `conditions`/`exclude_if`) may reference; `NULL`
#'   (default) skips that check - see [validate_expression()]
#' @return a character scalar of generated R code (one or more lines)
#' @export
compile_rule <- function(rule, output = NULL, allowed_columns = NULL) {
  if (is.null(rule) || is.null(rule$rule)) {
    stop("rule is missing its 'rule' type field", call. = FALSE)
  }
  output <- output %||% rule$output
  if (is.null(output)) {
    stop("no output column name given (neither the 'output' argument nor rule$output)", call. = FALSE)
  }

  switch(
    rule$rule,
    map_values = ,
    recode_sex = compile_map_values(rule, output),
    unit_convert = compile_unit_convert(rule, output),
    any_of = compile_any_of(rule, output),
    case_when_generic = compile_case_when_generic(rule, output, allowed_columns),
    flag_with_exclusion_list = compile_flag_with_exclusion_list(rule, output),
    conditional_value = compile_conditional_value(rule, output, allowed_columns),
    threshold_flag = compile_threshold_flag(rule, output),
    prior_exam_composite = compile_prior_exam_composite(rule, output),
    constant = compile_constant(rule, output),
    not_available_fill = compile_not_available_fill(rule, output),
    stop(sprintf(
      "unknown rule type '%s' (must be one of: %s)", rule$rule, paste(DEFINITION_RULE_TYPES, collapse = ", ")
    ), call. = FALSE)
  )
}

#' Compile a rules.yaml entry, which may be a single rule or an ordered chain of rule steps
#'
#' A chain (a YAML sequence of rule objects, rather than one rule object) lets
#' a single target variable go through more than one transformation - e.g.
#' fasting insulin needs both a unit conversion and the fasting-dependent
#' conditional-NA pass. Each step defaults to reading and writing `output`
#' unless it names its own `output` (or, for the next step, a different
#' `input`).
#'
#' @inheritParams compile_rule
#' @param entry a rules.yaml value for one `final_variable_name`: either a
#'   single rule (a named list with a `rule` field) or an unnamed list of such rules
#' @return a character scalar of generated R code (one block per step,
#'   separated by a blank line)
#' @export
compile_rule_entry <- function(entry, output, allowed_columns = NULL) {
  is_chain <- is.null(entry$rule)
  steps <- if (is_chain) entry else list(entry)
  if (length(steps) == 0) stop(sprintf("rule entry for '%s' has no steps", output), call. = FALSE)
  blocks <- vapply(
    steps,
    function(step) compile_rule(step, output = step$output %||% output, allowed_columns = allowed_columns),
    character(1)
  )
  paste(blocks, collapse = "\n\n")
}
