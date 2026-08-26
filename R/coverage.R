#' Coverage status vocabulary for the coverage report (SPEC section 3.8)
#' @export
COVERAGE_STATUSES <- c("mapped", "derived", "constant", "not available", "missing")

#' Coverage status of every definition variable for one exam
#'
#' For each variable in the active harmonization definition (expanded for
#' `exam` via the definition's `visit_placeholder`), reports how the given
#' mapping covers it: `"mapped"` (a `dbgap_variable` row), `"derived"`,
#' `"constant"`, `"not available"` (a `not_available` row), or `"missing"`
#' (no usable mapping row at all). A `useTF` of FALSE disqualifies a
#' `dbgap_variable` row (a candidate considered but not used) but not a
#' `not_available`/`constant`/`derived` row - the production mapping files
#' mark `not_available` rows FALSE (nothing is pulled from dbGaP) while the
#' row still documents the variable's status. `helper`/`merge_key` rows never
#' produce a final column and are ignored.
#'
#' @param mapping a mapping data.frame (the `data` element of [parse_mapping_csv()])
#' @param definition a harmonization definition list (SPEC section 2.3)
#' @param exam exam number the mapping belongs to
#' @return a data.frame: `variable` (definition name), `expanded_name`
#'   (exam-expanded), `status` (one of [COVERAGE_STATUSES])
#' @export
coverage_status_for_exam <- function(mapping, definition, exam) {
  base_names <- vapply(definition$variables, function(v) v$name, character(1))
  expanded <- definition_names_for_exam(definition, exam)

  final_names <- if ("final_variable_name" %in% names(mapping)) trimws(mapping$final_variable_name) else character(0)
  source_types <- if ("source_type" %in% names(mapping)) trimws(mapping$source_type) else rep(NA_character_, length(final_names))
  use_tf <- if ("useTF" %in% names(mapping)) toupper(trimws(mapping$useTF)) else rep("TRUE", length(final_names))
  unused_candidate <- !is.na(use_tf) & use_tf == "FALSE" &
    (is.na(source_types) | !nzchar(source_types) | source_types == "dbgap_variable")
  usable <- !is.na(final_names) & nzchar(final_names) & !unused_candidate

  status <- vapply(expanded, function(nm) {
    hits <- which(usable & final_names == nm)
    if (length(hits) == 0) return("missing")
    st <- source_types[hits]
    st <- st[!is.na(st) & nzchar(st)]
    if (length(st) == 0) return("mapped")
    if (any(st == "dbgap_variable")) return("mapped")
    if (any(st == "derived")) return("derived")
    if (any(st == "constant")) return("constant")
    if (any(st == "not_available")) return("not available")
    "missing"
  }, character(1))

  # the core category's rows are auto-generated (D15): its merge_key-sourced
  # subject-ID columns come from the linkage machinery, so the category is
  # treated as satisfied rather than reported missing
  var_category <- vapply(definition$variables, function(v) v$category %||% NA_character_, character(1))
  status[!is.na(var_category) & var_category == CORE_CATEGORY_NAME & status == "missing"] <- "mapped"

  out <- data.frame(
    variable = base_names,
    category = var_category,
    expanded_name = expanded,
    status = unname(status),
    stringsAsFactors = FALSE
  )
  if (all(is.na(out$category))) out$category <- NULL
  out
}

#' Coverage matrix: definition variables x exams (SPEC section 3.8)
#'
#' The "Harmonizing Information" starting point: one row per definition
#' variable (in definition order), one column per exam, each cell a
#' [COVERAGE_STATUSES] value from [coverage_status_for_exam()].
#'
#' @param mappings a named list of mapping data.frames, keyed by exam
#'   identifier (e.g. `list("4" = <data>, "5" = <data>)`)
#' @param definition a harmonization definition list (SPEC section 2.3)
#' @return a data.frame: `variable`, `type`, then one `exam_<X>` column per
#'   exam in ascending numeric order
#' @export
coverage_matrix <- function(mappings, definition) {
  out <- data.frame(
    variable = vapply(definition$variables, function(v) v$name, character(1)),
    category = vapply(definition$variables, function(v) v$category %||% NA_character_, character(1)),
    type = vapply(definition$variables, function(v) v$type %||% NA_character_, character(1)),
    stringsAsFactors = FALSE
  )
  if (all(is.na(out$category))) out$category <- NULL
  exams <- names(mappings) %||% character(0)
  exams <- exams[order(suppressWarnings(as.numeric(exams)), exams)]
  for (exam in exams) {
    status <- coverage_status_for_exam(mappings[[exam]], definition, exam)
    out[[paste0("exam_", exam)]] <- status$status
  }
  out
}

#' Count findings by severity
#'
#' @param findings a findings data.frame (see [validate_mapping()])
#' @return a named integer vector over [MAPPING_FINDING_SEVERITIES]
#' @export
summarize_findings <- function(findings) {
  vapply(
    MAPPING_FINDING_SEVERITIES,
    function(s) sum(findings$severity == s),
    integer(1)
  )
}
