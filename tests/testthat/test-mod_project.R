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

bundled_category_path <- function(category_name) {
  system.file("harmonizations", "categories",
              sprintf("variable_category_%s.yaml", category_name), package = "hsgen")
}

test_that("multi-selecting bundled categories composes a study definition with sources (milestone 9)", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    session$setInputs(composed_name = "ARIC_prediabetes", composed_version = "0.9")
    session$setInputs(bundled_definition = c(
      bundled_category_path("Demographic_variables"),
      bundled_category_path("Glycemic_variables")
    ))
    session$setInputs(load_bundled = 1)

    def <- state$definition()
    expect_identical(definition_kind(def), "study")
    expect_equal(def$harmonization$name, "ARIC_prediabetes")
    expect_equal(def$harmonization$version, "0.9")
    # core category auto-included and first (D15)
    expect_identical(
      definition_categories(def),
      c("dbGAP_variables", "Demographic_variables", "Glycemic_variables")
    )
    expect_length(state$definition_sources(), 3)
    expect_identical(state$definition_sources(), def$harmonization$sources)
    expect_null(state$definition_path())
  })
})

test_that("selecting a single bundled category loads it directly as a category definition (D12)", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    path <- bundled_category_path("Demographic_variables")
    session$setInputs(bundled_definition = path)
    session$setInputs(load_bundled = 1)

    def <- state$definition()
    expect_identical(definition_kind(def), "category")
    expect_equal(def$harmonization$category_name, "Demographic_variables")
    sources <- state$definition_sources()
    expect_length(sources, 1)
    expect_equal(sources[[1]]$category_name, "Demographic_variables")
    expect_equal(sources[[1]]$file, "variable_category_Demographic_variables.yaml")
    expect_equal(state$definition_path(), path)
  })
})

test_that("a composition failure notifies and leaves the active definition untouched", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    # a study-level file cannot be an input to composition
    session$setInputs(bundled_definition = c(
      system.file("harmonizations", "topmed_prediabetes_v1.7.yaml", package = "hsgen"),
      bundled_category_path("Demographic_variables")
    ))
    session$setInputs(load_bundled = 1)
    expect_null(state$definition())
    expect_null(state$definition_sources())
  })
})

test_that("composing falls back to default name/version when the inputs are blank", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    session$setInputs(composed_name = "  ", composed_version = "")
    session$setInputs(bundled_definition = c(
      bundled_category_path("Demographic_variables"),
      bundled_category_path("Lipid_variables")
    ))
    session$setInputs(load_bundled = 1)
    expect_equal(state$definition()$harmonization$name, "Composed_Study")
    expect_equal(state$definition()$harmonization$version, "0.1")
  })
})

test_that("uploading a category YAML file tracks single-category sources", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    path <- bundled_category_path("Anthropometry_variables")
    session$setInputs(definition_file = file_input_value(path, names = basename(path)))
    expect_identical(definition_kind(state$definition()), "category")
    expect_equal(state$definition_sources()[[1]]$category_name, "Anthropometry_variables")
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

# ---- trait data source (decision D16) ----------------------------------------

test_that("the trait-source card assembles a picsure config; the token is never part of it", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    set_valid_project_form(session)
    session$setInputs(
      trait_method = "picsure", picsure_platform = "BDC_OPEN",
      picsure_token_env = "MY_PICSURE_TOKEN", picsure_token_file = "",
      picsure_concept_path_template = DEFAULT_PICSURE_CONCEPT_TEMPLATE,
      picsure_subject_id_concept = "\\_subject\\", picsure_dbgap_subject_id_concept = ""
    )
    session$setInputs(apply = 1)
    config <- state$config()
    expect_equal(trait_source_method(config), "picsure")
    expect_equal(config$picsure$platform, "BDC_OPEN")
    expect_equal(config$picsure$token_env, "MY_PICSURE_TOKEN")
    expect_equal(config$picsure$subject_id_concept, "\\_subject\\")
    # blank optional fields are dropped
    expect_null(config$picsure$token_file)
    expect_null(config$picsure$dbgap_subject_id_concept)
  })
})

test_that("an invalid PIC-SURE form (platform label) is rejected and leaves the config unchanged", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    set_valid_project_form(session)
    session$setInputs(apply = 1)
    expect_equal(trait_source_method(state$config()), "dbgap_files")

    session$setInputs(trait_method = "picsure", picsure_platform = "BDC Authorized",
                      picsure_token_env = "PICSURE_TOKEN")
    session$setInputs(apply = 2)
    expect_equal(trait_source_method(state$config()), "dbgap_files")
    expect_match(paste(output$config_status$html, collapse = ""), "platform labels")
  })
})

test_that("loading a config YAML fills the trait-source controls and keeps its method", {
  state <- app_state()
  testServer(mod_project_server, args = list(state = state), {
    config <- aric_config()
    config$trait_source <- list(method = "picsure")
    path <- tempfile(fileext = ".yaml")
    write_project_config(config, path)
    session$setInputs(config_file = file_input_value(path, names = "picsure_config.yaml"))
    expect_equal(trait_source_method(state$config()), "picsure")
    expect_equal(state$config()$picsure$platform, "BDC_AUTHORIZED")
  })
})
