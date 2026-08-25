#' Look up one rule entry in a rules list
#'
#' @param rules a rules list (see [read_rules()]); may be `NULL`
#' @param exam exam identifier (matched as a string against the `exams` keys)
#' @param name a `final_variable_name`
#' @return the rule entry (a single rule map, or a sequence of them), or
#'   `NULL` if not present
#' @export
rules_get_entry <- function(rules, exam, name) {
  rules$exams[[as.character(exam)]][[name]]
}

#' Set (add or replace) one rule entry in a rules list
#'
#' The Rule editor tab's save action. The entry is compiled first via
#' [compile_rule_entry()] so an invalid rule can never be stored.
#'
#' @param rules a rules list (see [read_rules()]); `NULL` starts a new one
#' @param exam exam identifier
#' @param name the `final_variable_name` the entry cleans
#' @param entry a single rule map or a sequence of rule maps
#' @return the updated rules list
#' @export
rules_set_entry <- function(rules, exam, name, entry) {
  compile_rule_entry(entry, output = name, allowed_columns = NULL)
  if (is.null(rules)) rules <- list(exams = list())
  if (is.null(rules$exams)) rules$exams <- list()
  exam <- as.character(exam)
  if (is.null(rules$exams[[exam]])) rules$exams[[exam]] <- list()
  rules$exams[[exam]][[name]] <- entry
  rules
}

#' Remove one rule entry from a rules list
#' @inheritParams rules_get_entry
#' @return the updated rules list (an exam left with no entries is dropped)
#' @export
rules_remove_entry <- function(rules, exam, name) {
  exam <- as.character(exam)
  rules$exams[[exam]][[name]] <- NULL
  if (length(rules$exams[[exam]]) == 0) rules$exams[[exam]] <- NULL
  rules
}

#' Parse rule-entry YAML text and compile it to R code (live preview)
#'
#' Powers the Rule editor's live generated-code preview: parses the textarea
#' contents as YAML and runs it through the milestone-4 code generator
#' ([compile_rule_entry()]). Never throws - malformed YAML or an invalid rule
#' comes back as `error` text for the UI to display in place of the code.
#'
#' @param yaml_text the rule entry as YAML (a single rule map or a sequence)
#' @param output the `final_variable_name` the entry cleans
#' @return a list: `entry` (parsed, or `NULL`), `code` (generated R code as a
#'   single string, or `NULL`), `error` (message, or `NULL`)
#' @export
preview_rule_entry_yaml <- function(yaml_text, output) {
  if (is.null(yaml_text) || !nzchar(trimws(yaml_text %||% ""))) {
    return(list(entry = NULL, code = NULL, error = "empty rule"))
  }
  entry <- tryCatch(
    yaml::yaml.load(yaml_text),
    error = function(e) e
  )
  if (inherits(entry, "error")) {
    return(list(entry = NULL, code = NULL, error = paste("YAML parse error:", conditionMessage(entry))))
  }
  code <- tryCatch(
    compile_rule_entry(entry, output = output, allowed_columns = NULL),
    error = function(e) e
  )
  if (inherits(code, "error")) {
    return(list(entry = entry, code = NULL, error = conditionMessage(code)))
  }
  list(entry = entry, code = paste(unlist(code), collapse = "\n"), error = NULL)
}
