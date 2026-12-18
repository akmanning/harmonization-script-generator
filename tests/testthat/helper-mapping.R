#' Populate an (already-open, freshly created) test catalog directly
#'
#' Bypasses XML parsing entirely so mapping-validation tests can set up exact
#' phv_base/phv_id/var_name/dataset_accession combinations (including
#' deliberately "stale" ones) without needing real dbGaP fixture files.
#'
#' @param con open catalog connection (from [with_temp_catalog()] + [open_catalog_db()])
#' @param variables data.frame with columns `phv_id`, `dataset_accession`,
#'   `study_accession`, `var_name` (one row per catalog "current" variable)
build_test_catalog <- function(con, variables) {
  variables$phv_base <- sub("\\..*$", "", variables$phv_id)

  datasets <- unique(variables[, c("dataset_accession", "study_accession")])
  dataset_descriptions <- if ("dataset_description" %in% names(variables)) {
    setNames(variables$dataset_description, variables$dataset_accession)
  } else NULL
  dataset_names <- if ("dataset_name" %in% names(variables)) {
    setNames(variables$dataset_name, variables$dataset_accession)
  } else NULL
  dataset_description_values <- if (is.null(dataset_descriptions)) {
    rep(NA_character_, nrow(datasets))
  } else {
    unname(dataset_descriptions[datasets$dataset_accession])
  }
  dataset_name_values <- if (is.null(dataset_names)) {
    datasets$dataset_accession
  } else {
    unname(dataset_names[datasets$dataset_accession])
  }
  DBI::dbWriteTable(con, "datasets", data.frame(
    accession = datasets$dataset_accession,
    study_accession = datasets$study_accession,
    name = dataset_name_values,
    description = dataset_description_values,
    participant_set = NA_character_,
    date_created = NA_character_,
    dict_file = NA_character_,
    report_file = NA_character_,
    has_dict = 1L,
    has_report = 1L,
    stringsAsFactors = FALSE
  ), append = TRUE, row.names = FALSE)

  DBI::dbWriteTable(con, "variables", data.frame(
    phv_id = variables$phv_id,
    phv_base = variables$phv_base,
    dataset_accession = variables$dataset_accession,
    study_accession = variables$study_accession,
    var_name = variables$var_name,
    description = NA_character_, type = NA_character_, reported_type = NA_character_, units = NA_character_,
    n = NA_integer_, nulls = NA_integer_, mean = NA_real_, sd = NA_real_, median = NA_real_,
    min = NA_real_, max = NA_real_, male_count = NA_integer_, female_count = NA_integer_,
    has_dict = 1L, has_report = 1L,
    search_text = tolower(variables$var_name),
    stringsAsFactors = FALSE
  ), append = TRUE, row.names = FALSE)

  invisible(con)
}

#' A small reusable harmonization definition for mapping-validation tests
test_mapping_definition <- function() {
  list(
    harmonization = list(name = "Test_Harmonization", version = "1.0", visit_placeholder = "_EX"),
    variables = list(
      list(name = "Sex", type = "categorical", exam_specific = FALSE),
      list(name = "Age_EX", type = "continuous", exam_specific = TRUE),
      list(name = "SBP_EX", type = "continuous", exam_specific = TRUE),
      list(
        name = "FG_EX", type = "continuous", exam_specific = TRUE,
        derivation = list(rule = "conditional_value", value_from = "GLU_EX", conditions = c("Fast_EX == 1"))
      ),
      list(name = "Prior_dx", type = "categorical", exam_specific = FALSE)
    )
  )
}

#' One well-formed mapping row (as a one-row data.frame) with sensible defaults
#'
#' All 14 [MAPPING_CSV_COLUMNS] are always present; pass named args to override.
mapping_row <- function(...) {
  defaults <- list(
    accession = "phs999999.v1.p1", cohort_label = "TEST",
    dataset_accession = NA_character_, dataset_name = NA_character_, dataset_description = NA_character_,
    variable_accession = NA_character_, variable_name = NA_character_, variable_description = NA_character_,
    useTF = "TRUE", needs_derived = "N",
    final_variable_name = NA_character_, final_data_type = NA_character_,
    source_type = NA_character_, note = NA_character_
  )
  overrides <- list(...)
  defaults[names(overrides)] <- overrides
  as.data.frame(defaults, stringsAsFactors = FALSE)
}

#' Bind mapping rows (from repeated [mapping_row()] calls) and write to a temp CSV
#' @param ... one-row data.frames (as returned by [mapping_row()])
#' @return path to the written CSV
write_mapping_fixture <- function(..., filename = "mapping.csv") {
  df <- do.call(rbind, list(...))
  path <- file.path(tempdir(), filename)
  readr::write_csv(df, path, na = "")
  path
}
