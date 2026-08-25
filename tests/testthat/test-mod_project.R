# Project setup module (mod_project.R): the section-2.4 config form,
# config load/save, and definition selection.

library(shiny)

set_valid_project_form <- function(session) {
  session$setInputs(
    cohort_label = "ARIC", phase_label = "N/A", study_accession = "phs000280.v9.p3",
    analyst = "AMB", date_string = "AUG2026",
    consent_groups = "c1 = HMB-IRB\nc2 = DS-CVD-IRB",
    dbgap_root = "gs://bucket/dbgap", output_root = "gs://bucket/out",
    raw_data_subdir = "raw_data", transformed_data_subdir = "transformed_data",
    dbgap_file_template = DEFAULT_DBGAP_FILE_TEMPLATE,
    attendance_mode = "keep_all", attendance_variable = "Attended_exam_EX",
    linkage_dataset_accession = "", linkage_dataset_name = "", linkage_file_template = "",
    linkage_subject_id_column = "", linkage_dbgap_id_column = ""
  )
}

test_that("a valid form becomes the active config; an invalid one does not", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    set_valid_project_form(session)
    session$setInputs(apply = 1)
    config <- state$config()
    expect_equal(config$project$cohort_label, "ARIC")
    expect_equal(length(config$consent_groups), 2)
    expect_null(config$linkage) # all-blank linkage block dropped

    # blank out a required field: config stays at the last valid value
    session$setInputs(analyst = "")
    session$setInputs(apply = 2)
    expect_equal(state$config()$project$analyst, "AMB")
  })
})

test_that("loading a config YAML sets state; loading definitions works for YAML and CSV", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    config_path <- system.file("examples", "ARIC", "config.yaml", package = "hsgen")
    session$setInputs(config_file = file_input_value(config_path, names = "config.yaml"))
    expect_equal(state$config()$project$cohort_label, "ARIC")
    expect_equal(state$config_path(), "config.yaml")

    # bundled definition
    def_path <- system.file("harmonizations", "topmed_prediabetes_v1.7.yaml", package = "hsgen")
    session$setInputs(bundled_definition = def_path)
    session$setInputs(load_bundled = 1)
    expect_equal(state$definition()$harmonization$name, "TOPMed_Prediabetes")
    expect_equal(length(state$definition()$variables), 41)

    # CSV import path
    csv_path <- system.file("harmonizations", "TOPMed_Prediabetes_data_dictionary_v1.7.csv",
                            package = "hsgen")
    session$setInputs(definition_file = file_input_value(csv_path, names = "my_definition.csv"))
    expect_equal(state$definition()$harmonization$name, "my_definition")
    expect_equal(length(state$definition()$variables), 41)
  })
})

test_that("loading a definition re-validates already-uploaded mappings", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    entry <- mapping_state_entry(validate = FALSE)
    entry$validation <- list(valid = FALSE, findings = hsgen:::empty_findings(), exam = "4")
    mappings <- list("4" = entry)
    state$mappings(mappings)
    testServer(mod_project_server, args = list(state = state), {
      def_path <- system.file("harmonizations", "topmed_prediabetes_v1.7.yaml", package = "hsgen")
      session$setInputs(bundled_definition = def_path)
      session$setInputs(load_bundled = 1)
      expect_true(state$mappings()[["4"]]$validation$valid) # revalidated for real
    })
  })
})
