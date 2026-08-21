#' Find the coding key whose label matches `pattern` (case-insensitive)
#' @param coding a definition variable's `coding` (named list, code -> label)
#' @param pattern a `grepl(..., perl = TRUE)` pattern
#' @return the first matching key, or `NULL` if none match
#' @keywords internal
#' @noRd
find_coding_key <- function(coding, pattern) {
  if (is.null(coding)) return(NULL)
  labels <- vapply(coding, function(l) if (is.null(l)) NA_character_ else as.character(l), character(1))
  hit <- !is.na(labels) & grepl(pattern, labels, ignore.case = TRUE, perl = TRUE)
  keys <- names(coding)[hit]
  if (length(keys) == 0) NULL else keys[1]
}

#' Propose a `map_values` rule for a categorical target from observed source codes
#'
#' Compares the source variable's observed codes (from the ingested study
#' catalog's enum table) against the target definition variable's coding
#' table. A code that already matches a target coding key needs no mapping.
#' Remaining ("residual") codes are resolved with a small set of generic,
#' cohort- and trait-agnostic heuristics for the common dbGaP yes/no source
#' convention:
#'   - `N`/`No` (case-insensitive) maps to whichever target code's label
#'     reads as "no"/"none".
#'   - `Y`/`Yes` maps to the *other* target code if the target is binary, or
#'     - for a target with more than two categories (e.g. a treatment-style
#'     variable) - to a target code labeled "unspecified"/"not specified".
#'   - anything else unresolved (e.g. `U`, `T`) maps to the target type's
#'     missing-value code.
#'
#' @param variable_name the source dbGaP variable name (becomes the proposed
#'   rule's `input`)
#' @param observed_codes character vector of codes observed for the source
#'   variable (e.g. from the catalog's `variable_enums$code`)
#' @param target_coding the target definition variable's `coding` (a named
#'   list, code -> label)
#' @param missing_code the categorical missing-value convention (e.g. `"-9"`)
#' @return a rule list (`list(rule = "map_values", input = ..., mapping =
#'   ..., na_to = ...)`), or `NULL` if every observed code already matches a
#'   target coding key (no mapping needed)
#' @export
propose_map_values_rule <- function(variable_name, observed_codes, target_coding, missing_code) {
  observed_codes <- unique(trimws(observed_codes))
  observed_codes <- observed_codes[!is.na(observed_codes) & nzchar(observed_codes)]
  target_keys <- names(target_coding)
  residual <- setdiff(observed_codes, target_keys)
  if (length(residual) == 0) return(NULL)

  no_key <- find_coding_key(target_coding, "^(no|none)\\b")
  yes_key <- if (length(target_keys) == 2) {
    setdiff(target_keys, no_key)[1]
  } else {
    find_coding_key(target_coding, "unspecified|not specified")
  }

  mapping <- list()
  for (code in residual) {
    lc <- tolower(code)
    if (lc %in% c("n", "no") && !is.null(no_key) && !is.na(no_key)) {
      mapping[[code]] <- no_key
    } else if (lc %in% c("y", "yes") && !is.null(yes_key) && !is.na(yes_key)) {
      mapping[[code]] <- yes_key
    } else {
      mapping[[code]] <- missing_code
    }
  }

  list(rule = "map_values", input = variable_name, mapping = mapping, na_to = missing_code)
}

#' Propose a cleaning rule for one mapping row (SPEC section 5.3)
#'
#' The rule-proposal engine: combines a mapping row, the source variable's
#' observed catalog enum codes, and the active harmonization definition's
#' coding for the matching target variable to propose a starting rule for
#' the Rule editor tab. Currently implements the `map_values` heuristic (see
#' [propose_map_values_rule()]) for categorical targets with a coding table;
#' returns `NULL` when no proposal applies (e.g. a continuous target, an
#' uncoded target, or a `final_variable_name` that isn't in the active
#' definition for this exam).
#'
#' @param mapping_row a single mapping row (one-row data.frame or list) with
#'   `variable_name` and `final_variable_name`
#' @param exam exam number (for expanding exam-specific definition variable names)
#' @param observed_codes character vector of codes observed for the source
#'   variable (e.g. from the catalog's `variable_enums$code`)
#' @param definition a harmonization definition list (SPEC section 2.3)
#' @return a proposed rule list, or `NULL`
#' @export
propose_rule <- function(mapping_row, exam, observed_codes, definition) {
  final_name <- mapping_row$final_variable_name
  if (is.null(final_name) || is.na(final_name) || !nzchar(final_name)) return(NULL)

  names_for_exam <- definition_names_for_exam(definition, exam)
  idx <- match(final_name, names_for_exam)
  if (is.na(idx)) return(NULL)

  target <- definition$variables[[idx]]
  if (!identical(target$type, "categorical") || is.null(target$coding)) return(NULL)

  missing_code <- definition$harmonization$missing_codes[["categorical"]] %||% NA_character_
  variable_name <- mapping_row$variable_name %||% final_name

  propose_map_values_rule(variable_name, observed_codes, target$coding, missing_code)
}
