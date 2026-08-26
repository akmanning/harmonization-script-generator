# Shared fixtures for the milestone-6 Shiny module tests.

MINISTUDY_ACCESSION <- "phs000280.v9.p3"

ministudy_dir <- function() {
  testthat::test_path("fixtures/ministudy")
}

#' Ingest the ministudy fixture into the current (temp) catalog
ingest_ministudy <- function() {
  ingest_study(ministudy_dir(), MINISTUDY_ACCESSION, source = "local")
}

v17_definition <- function() {
  read_definition(system.file("harmonizations", "topmed_prediabetes_v1.7.yaml", package = "hsgen"))
}

aric_e4_csv <- function() {
  system.file("examples", "ARIC", "ARIC_Exam_4_dbGaP_variables_revised_AUG2026.csv", package = "hsgen")
}

aric_config <- function() {
  read_project_config(system.file("examples", "ARIC", "config.yaml", package = "hsgen"))
}

#' A state$mappings() entry shaped exactly as mod_mapping_upload stores it
#'
#' Stages a working copy under tempdir() (the module's contract: `path`
#' points at the current CSV) and optionally validates for real.
mapping_state_entry <- function(path = aric_e4_csv(), definition = v17_definition(),
                                validate = TRUE) {
  staged <- file.path(tempdir(), basename(path))
  file.copy(path, staged, overwrite = TRUE)
  parsed <- parse_mapping_csv(staged)
  validation <- if (validate) {
    validate_mapping(parsed, definition)
  } else {
    list(valid = TRUE, findings = hsgen:::empty_findings(), exam = parsed$exam)
  }
  slice <- list(name = basename(path), path = staged, parsed = parsed, validation = validation)
  c(slice, list(slices = stats::setNames(list(slice), mapping_slice_key(parsed))))
}

#' A plausible ingest_study() summary for mocked fetchers
fake_ingest_summary <- function() {
  list(datasets_found = 10L, variables_indexed = 69L, paired = 10L,
       dict_only = character(0), report_only = character(0), warnings = character(0))
}

#' A shiny fileInput value data.frame (what input$files looks like)
file_input_value <- function(paths, names = basename(paths)) {
  data.frame(name = names, size = file.size(paths), type = "text/csv",
             datapath = paths, stringsAsFactors = FALSE)
}
