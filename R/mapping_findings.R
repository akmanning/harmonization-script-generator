#' Severity vocabulary for mapping validation findings (SPEC section 4.3)
#' @export
MAPPING_FINDING_SEVERITIES <- c("error", "warning", "info")

#' Construct one or more structured validation findings
#'
#' Each finding has a `check_id` (which check produced it), a `severity`
#' (one of [MAPPING_FINDING_SEVERITIES]), the `exam` it belongs to, the 1-based
#' mapping data `row` it applies to (`NA` if the finding isn't row-specific,
#' e.g. a whole-dataset or whole-file problem), the `column` it applies to
#' (`NA` if not column-specific), and a human-readable `message`. Arguments
#' are recycled via [data.frame()], so a single call can emit one finding per
#' offending row by passing vectors for `row`/`message`.
#'
#' @param check_id,severity,message character (scalar or vector)
#' @param exam exam identifier this finding belongs to (scalar or vector)
#' @param row 1-based row index into the mapping data, or `NA` (scalar or vector)
#' @param column column name the finding applies to, or `NA` (scalar or vector)
#' @return a findings data.frame (see [empty_findings()] for the column set)
#' @keywords internal
#' @noRd
new_finding <- function(check_id, severity, message, exam = NA_character_,
                         row = NA_integer_, column = NA_character_) {
  data.frame(
    check_id = check_id,
    severity = severity,
    exam = as.character(exam),
    row = as.integer(row),
    column = as.character(column),
    message = as.character(message),
    stringsAsFactors = FALSE
  )
}

#' A zero-row findings data.frame with the correct column types
#'
#' The identity element for [bind_findings()]; every check function returns
#' this (rather than `NULL`) when it finds nothing to report, so results
#' `rbind()` cleanly regardless of which checks fired.
#' @return an empty findings data.frame
#' @keywords internal
#' @noRd
empty_findings <- function() {
  data.frame(
    check_id = character(0), severity = character(0), exam = character(0),
    row = integer(0), column = character(0), message = character(0),
    stringsAsFactors = FALSE
  )
}

#' Row-bind any number of findings data.frames (or `NULL`s) into one
#' @param ... findings data.frames as returned by [new_finding()]/[empty_findings()]; `NULL` is ignored
#' @return one combined findings data.frame
#' @keywords internal
#' @noRd
bind_findings <- function(...) {
  parts <- list(...)
  parts <- parts[!vapply(parts, is.null, logical(1))]
  do.call(rbind, c(list(empty_findings()), parts))
}
