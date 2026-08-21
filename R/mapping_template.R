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
#' @return a data.frame with exactly [MAPPING_CSV_COLUMNS]
#' @export
generate_blank_mapping_template <- function(definition, exam, accession = NA_character_,
                                             cohort_label = NA_character_) {
  orig_names <- vapply(definition$variables, function(v) v$name, character(1))
  final_names <- definition_names_for_exam(definition, exam)
  final_types <- vapply(definition$variables, function(v) v$type, character(1))
  is_derived <- vapply(definition$variables, function(v) !is.null(v$derivation), logical(1))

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
    final_variable_name = final_names,
    final_data_type = final_types,
    source_type = ifelse(is_derived, "derived", NA_character_),
    note = NA_character_,
    stringsAsFactors = FALSE
  )[, MAPPING_CSV_COLUMNS]
}

#' Write a blank mapping CSV template to disk
#' @inheritParams generate_blank_mapping_template
#' @param path destination CSV file path
#' @return `path`, invisibly
#' @export
write_blank_mapping_template <- function(definition, exam, path, accession = NA_character_,
                                          cohort_label = NA_character_) {
  df <- generate_blank_mapping_template(definition, exam, accession, cohort_label)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(df, path, na = "")
  invisible(path)
}
