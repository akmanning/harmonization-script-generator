#' Read a rules.yaml cleaning-rule file (SPEC section 5.3)
#'
#' Format: a top-level `exams` map keyed by exam number (as a YAML/string
#' key), each an ordered map keyed by `final_variable_name`, whose value is
#' either a single rule (a map with a `rule` field naming one of
#' [DEFINITION_RULE_TYPES]) or a sequence of such rules to apply in order
#' (see [compile_rule_entry()]).
#'
#' @param path path to a `.yaml` rules file
#' @param validate if `TRUE` (default), calls [assert_valid_rules()] before returning
#' @return the rules as a nested list
#' @export
read_rules <- function(path, validate = TRUE) {
  rules <- yaml::read_yaml(path)
  if (validate) assert_valid_rules(rules)
  rules
}

#' Write a rules.yaml cleaning-rule file
#' @param rules a rules list (see [read_rules()])
#' @param path destination `.yaml` file path
#' @param validate if `TRUE` (default), calls [assert_valid_rules()] before writing
#' @return `path`, invisibly
#' @export
write_rules <- function(rules, path, validate = TRUE) {
  if (validate) assert_valid_rules(rules)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(rules, path)
  invisible(path)
}

#' Validate a rules.yaml file's structure (SPEC section 5.3)
#'
#' Structured findings, exactly like [validate_mapping()]: every entry is
#' actually run through [compile_rule_entry()] (with no column whitelist, so
#' only the rule-type parameter checks and the expression function/operator
#' whitelist apply - the exact column universe isn't known at load time) so
#' a rule with a missing parameter, an unknown rule type, or a malformed
#' expression is reported as a finding rather than only failing later at
#' code-generation time.
#'
#' @param rules a rules list (see [read_rules()])
#' @return a list: `findings` (data.frame, see [empty_findings()]) and
#'   `valid` (`TRUE` iff no `"error"`-severity finding)
#' @export
validate_rules <- function(rules) {
  exams <- rules$exams
  if (is.null(exams) || length(exams) == 0) {
    findings <- new_finding("rules_missing_exams", "error", message = "rules file must have a non-empty top-level 'exams' map")
    return(list(findings = findings, valid = FALSE))
  }

  exam_ids <- names(exams)
  if (is.null(exam_ids) || any(!nzchar(exam_ids))) {
    findings <- new_finding("rules_exams_not_named", "error", message = "'exams' must be a map keyed by exam number")
    return(list(findings = findings, valid = FALSE))
  }

  findings <- empty_findings()
  for (exam_id in exam_ids) {
    entries <- exams[[exam_id]]
    entry_names <- names(entries)
    if (is.null(entries) || length(entries) == 0 || is.null(entry_names) || any(!nzchar(entry_names))) {
      findings <- bind_findings(findings, new_finding(
        "rules_exam_not_named", "error", exam = exam_id,
        message = "each exam's rules must be a non-empty map keyed by final_variable_name"
      ))
      next
    }
    for (var_name in entry_names) {
      error_message <- tryCatch({
        compile_rule_entry(entries[[var_name]], output = var_name, allowed_columns = NULL)
        NULL
      }, error = function(e) conditionMessage(e))
      if (!is.null(error_message)) {
        findings <- bind_findings(findings, new_finding(
          "rules_compile_error", "error", exam = exam_id, column = var_name,
          message = sprintf("rule for '%s' failed to compile: %s", var_name, error_message)
        ))
      }
    }
  }

  list(findings = findings, valid = !any(findings$severity == "error"))
}

#' Stop with a formatted error if a rules file fails validation
#' @param rules a rules list (see [read_rules()])
#' @return `rules`, invisibly, if valid
#' @export
assert_valid_rules <- function(rules) {
  result <- validate_rules(rules)
  if (!result$valid) {
    errors <- result$findings[result$findings$severity == "error", , drop = FALSE]
    stop(
      "Invalid rules file:\n  - ",
      paste(sprintf("[exam %s] %s", errors$exam, errors$message), collapse = "\n  - "),
      call. = FALSE
    )
  }
  invisible(rules)
}

#' Compile every rule entry declared for one exam
#'
#' @param rules a rules list (see [read_rules()])
#' @param exam exam number (matched against the rules file's `exams` keys as a string)
#' @param allowed_columns character vector of column names any free-form
#'   expression in these rules may reference; `NULL` skips that check (see
#'   [validate_expression()])
#' @return a named list (names = `final_variable_name`) of generated code, in
#'   the order declared in the rules file
#' @export
compile_rules_for_exam <- function(rules, exam, allowed_columns = NULL) {
  entries <- rules$exams[[as.character(exam)]]
  if (is.null(entries)) stop(sprintf("no rules found for exam '%s'", exam), call. = FALSE)
  result <- lapply(
    names(entries),
    function(nm) compile_rule_entry(entries[[nm]], output = nm, allowed_columns = allowed_columns)
  )
  names(result) <- names(entries)
  result
}
