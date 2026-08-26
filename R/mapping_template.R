#' Generate a blank mapping CSV template from a harmonization definition
#'
#' One row per target variable in `definition`, expanded for `exam`
#' (SPEC section 3, Mapping upload & validation tab: "Offer a blank
#' mapping-CSV template generated from the active definition"). `final_variable_name`
#' and `final_data_type` are pre-filled from the definition; `source_type` is
#' pre-filled `"derived"` for variables that declare a `derivation` rule and
#' left blank otherwise, for the analyst to fill in once dbGaP accessions are
#' found. Every other column is left blank for the analyst to complete.
#'
#' @param definition a harmonization definition list (SPEC section 2.3)
#' @param exam exam number to expand exam-specific variable names for
#' @param accession,cohort_label optional values to pre-fill in every row
#' @param category optional category (D14): restrict the template to the
#'   definition variables of that category, with the `category` column
#'   pre-filled; `NULL` (default) covers the whole definition (pre-filling
#'   each variable's own category, when it has one)
#' @return a data.frame with exactly [MAPPING_CSV_COLUMNS]
#' @export
generate_blank_mapping_template <- function(definition, exam, accession = NA_character_,
                                             cohort_label = NA_character_, category = NULL) {
  variables <- definition$variables
  var_category <- vapply(variables, function(v) v$category %||% NA_character_, character(1))
  expanded <- definition_names_for_exam(definition, exam)
  if (!is.null(category)) {
    keep <- !is.na(var_category) & var_category == category
    if (!any(keep)) {
      stop("The active definition has no variables in category '", category, "'", call. = FALSE)
    }
    variables <- variables[keep]
    var_category <- var_category[keep]
    expanded <- expanded[keep]
  }

  final_types <- vapply(variables, function(v) v$type, character(1))
  is_derived <- vapply(variables, function(v) !is.null(v$derivation), logical(1))

  data.frame(
    accession = accession,
    cohort_label = cohort_label,
    dataset_accession = NA_character_,
    dataset_name = NA_character_,
    dataset_description = NA_character_,
    variable_accession = NA_character_,
    variable_name = NA_character_,
    variable_description = NA_character_,
    useTF = NA_character_,
    needs_derived = NA_character_,
    final_variable_name = expanded,
    final_data_type = final_types,
    source_type = ifelse(is_derived, "derived", NA_character_),
    note = NA_character_,
    category = var_category,
    stringsAsFactors = FALSE
  )[, MAPPING_CSV_COLUMNS]
}

#' Write a blank mapping CSV template to disk
#' @inheritParams generate_blank_mapping_template
#' @param path destination CSV file path
#' @return `path`, invisibly
#' @export
write_blank_mapping_template <- function(definition, exam, path, accession = NA_character_,
                                          cohort_label = NA_character_, category = NULL) {
  df <- generate_blank_mapping_template(definition, exam, accession, cohort_label, category)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(df, path, na = "")
  invisible(path)
}
