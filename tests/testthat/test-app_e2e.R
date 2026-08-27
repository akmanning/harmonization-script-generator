# End-to-end flow (SPEC section 3, milestone 6 acceptance): ingest the
# ministudy from a local folder -> import the v1.7 definition -> upload the
# E4 mapping CSV -> validate (zero errors) -> generate E4 -> both Rmds and
# the README exist in the output directory. Assertions are on exported
# values (shiny::exportTestValues in app_server), not screenshots.

test_that("full app flow: ingest -> definition -> mapping -> validate -> generate", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if_not(
    !is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)),
    "Chrome not available for shinytest2"
  )

  pkg_root <- normalizePath(test_path("..", ".."))
  app_data <- file.path(tempdir(), "hsgen_e2e_app_data")
  out_dir <- file.path(tempdir(), "hsgen_e2e_out")
  unlink(c(app_data, out_dir), recursive = TRUE)
  dir.create(app_data, recursive = TRUE)

  # a self-contained app dir: isolate the catalog, load this checkout, run
  app_dir <- file.path(tempdir(), "hsgen_e2e_app")
  unlink(app_dir, recursive = TRUE)
  dir.create(app_dir)
  writeLines(c(
    sprintf('Sys.setenv(HSGEN_APP_DATA = "%s")', app_data),
    sprintf('pkgload::load_all("%s", quiet = TRUE)', pkg_root),
    "hsgen::run_app()"
  ), file.path(app_dir, "app.R"))

  app <- shinytest2::AppDriver$new(app_dir, name = "hsgen-e2e",
                                   timeout = 30000, load_timeout = 60000)
  on.exit(app$stop(), add = TRUE)
  exports <- function() app$get_values(export = TRUE)$export

  # 1. ingest the ministudy from a local folder
  app$set_inputs(
    `ingest-local_dir` = normalizePath(test_path("fixtures", "ministudy")),
    `ingest-local_accession` = MINISTUDY_ACCESSION
  )
  app$click("ingest-local_ingest")
  app$wait_for_idle(timeout = 30000)
  ex <- exports()
  expect_equal(ex$active_study, MINISTUDY_ACCESSION)
  expect_equal(ex$ingest_summary$datasets_found, 10L)
  expect_equal(ex$ingest_summary$paired, 10L)

  # 2. load the ARIC project config, the v1.7 definition, and the ARIC rules
  app$upload_file(`project-config_file` =
                    system.file("examples", "ARIC", "config.yaml", package = "hsgen"))
  app$upload_file(`project-definition_file` =
                    system.file("harmonizations", "topmed_prediabetes_v1.7.yaml", package = "hsgen"))
  app$upload_file(`rules-rules_file` =
                    system.file("examples", "ARIC", "rules.yaml", package = "hsgen"))
  app$wait_for_idle(timeout = 15000)
  expect_equal(exports()$definition_name, "TOPMed_Prediabetes")

  # 3. upload the E4 mapping CSV; validation runs against definition + catalog
  app$upload_file(`mapping_upload-files` =
                    system.file("examples", "ARIC",
                                "ARIC_Exam_4_dbGaP_variables_revised_AUG2026.csv",
                                package = "hsgen"))
  app$wait_for_idle(timeout = 30000)
  ex <- exports()
  expect_equal(ex$mapping_exams, "4")
  expect_true(ex$mapping_valid[["4"]])
  expect_equal(ex$error_finding_count, 0L)
  expect_true(ex$can_generate)

  # 4. generate exam 4 into a directory
  app$set_inputs(`generate-exams` = "4", `generate-out_dir` = out_dir)
  app$click("generate-generate")
  app$wait_for_idle(timeout = 30000)
  files <- exports()$generated_files
  expect_true(length(files) >= 5)
  expect_true(file.exists(file.path(out_dir, "ARIC_Exam4_extraction.Rmd")))
  expect_true(file.exists(file.path(out_dir, "ARIC_Exam4_cleaning.Rmd")))
  expect_true(file.exists(file.path(out_dir, "README.md")))
  expect_true(file.exists(file.path(out_dir, "functions.R")))
})

# Second scenario (milestone 12 acceptance 10): compose two bundled category
# definitions (core auto-included), verify the saved study YAML's sources,
# upload two category mapping CSVs for exam 4, gap-fill Fast_E4 from the
# catalog basket, adopt, generate, and check the core variables land in the
# generated output data dictionary.

test_that("category flow: compose -> category mappings -> gap-fill -> generate", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if_not(
    !is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)),
    "Chrome not available for shinytest2"
  )

  pkg_root <- normalizePath(test_path("..", ".."))
  app_data <- file.path(tempdir(), "hsgen_e2e2_app_data")
  out_dir <- file.path(tempdir(), "hsgen_e2e2_out")
  unlink(c(app_data, out_dir), recursive = TRUE)
  dir.create(app_data, recursive = TRUE)

  app_dir <- file.path(tempdir(), "hsgen_e2e2_app")
  unlink(app_dir, recursive = TRUE)
  dir.create(app_dir)
  writeLines(c(
    sprintf('Sys.setenv(HSGEN_APP_DATA = "%s")', app_data),
    sprintf('pkgload::load_all("%s", quiet = TRUE)', pkg_root),
    "hsgen::run_app()"
  ), file.path(app_dir, "app.R"))

  app <- shinytest2::AppDriver$new(app_dir, name = "hsgen-e2e-categories",
                                   timeout = 30000, load_timeout = 60000)
  on.exit(app$stop(), add = TRUE)
  exports <- function() app$get_values(export = TRUE)$export

  # 1. ingest the ministudy and load the ARIC config
  app$set_inputs(
    `ingest-local_dir` = normalizePath(test_path("fixtures", "ministudy")),
    `ingest-local_accession` = MINISTUDY_ACCESSION
  )
  app$click("ingest-local_ingest")
  app$wait_for_idle(timeout = 30000)
  expect_equal(exports()$active_study, MINISTUDY_ACCESSION)
  app$upload_file(`project-config_file` =
                    system.file("examples", "ARIC", "config.yaml", package = "hsgen"))
  app$wait_for_idle(timeout = 15000)

  # 2. compose two bundled category definitions via the multi-select; the
  #    core dbGAP_variables category is auto-included (D15)
  categories_dir <- system.file("harmonizations", "categories", package = "hsgen")
  app$set_inputs(
    `project-composed_name` = "Ministudy_Categories",
    `project-composed_version` = "0.1",
    `project-bundled_definition` = c(
      file.path(categories_dir, "variable_category_Demographic_variables.yaml"),
      file.path(categories_dir, "variable_category_Glycemic_variables.yaml")
    )
  )
  app$click("project-load_bundled")
  app$wait_for_idle(timeout = 15000)
  ex <- exports()
  expect_equal(ex$definition_name, "Ministudy_Categories")
  expect_equal(ex$definition_categories,
               c("dbGAP_variables", "Demographic_variables", "Glycemic_variables"))
  expect_equal(ex$definition_source_categories,
               c("dbGAP_variables", "Demographic_variables", "Glycemic_variables"))

  # 3. the saved study YAML records all three categories in sources: (D10)
  # (navigate to the Target editor so the hidden tab's download href resolves)
  app$set_inputs(main_nav = "3. Target editor")
  app$wait_for_idle(timeout = 15000)
  saved_yaml <- app$get_download("target-save_yaml")
  saved <- read_definition(saved_yaml)
  expect_identical(definition_kind(saved), "study")
  expect_equal(
    vapply(saved$harmonization$sources, `[[`, character(1), "category_name"),
    c("dbGAP_variables", "Demographic_variables", "Glycemic_variables")
  )

  # 4. upload two category mapping CSVs for exam 4 (Fast_E4 left as the gap)
  na_row <- function(final_name, type) {
    data.frame(
      accession = MINISTUDY_ACCESSION, cohort_label = "ARIC",
      dataset_accession = NA_character_, dataset_name = NA_character_,
      dataset_description = NA_character_, variable_accession = NA_character_,
      variable_name = NA_character_, variable_description = NA_character_,
      useTF = "FALSE", needs_derived = "N",
      final_variable_name = final_name, final_data_type = type,
      source_type = "not_available", note = NA_character_,
      stringsAsFactors = FALSE
    )
  }
  demo_csv <- file.path(tempdir(), "ministudy_exam4_Demographic_variables.csv")
  readr::write_csv(rbind(
    na_row("Study_Site", "categorical"), na_row("Attended_exam_E4", "categorical"),
    na_row("Age_E4", "continuous"), na_row("Sex", "categorical")
  ), demo_csv, na = "")
  gly_csv <- file.path(tempdir(), "ministudy_exam4_Glycemic_variables.csv")
  readr::write_csv(rbind(
    na_row("GLU_E4", "continuous"), na_row("FG_E4", "continuous"),
    na_row("RNDGL_E4", "continuous"), na_row("INS_E4", "continuous"),
    na_row("HbA1c_E4", "continuous"), na_row("TwohrG_E4", "continuous")
  ), gly_csv, na = "")
  app$upload_file(`mapping_upload-files` = demo_csv)
  app$wait_for_idle(timeout = 30000)
  app$upload_file(`mapping_upload-files` = gly_csv)
  app$wait_for_idle(timeout = 30000)
  ex <- exports()
  expect_equal(ex$mapping_exams, "4")

  # 5. gap-fill Fast_E4 in the Gap Filler: basket FAST0841, map, adopt
  app$set_inputs(main_nav = "5. Gap filler")
  app$wait_for_idle(timeout = 15000)
  app$set_inputs(`gap_filler-category` = "Glycemic_variables", `gap_filler-exam` = 4)
  app$wait_for_idle(timeout = 15000)
  app$set_inputs(`gap_filler-gaps_rows_selected` = 1, allow_no_input_binding_ = TRUE)
  app$set_inputs(`gap_filler-search-query` = "FAST0841",
                 `gap_filler-search-dataset` = "", `gap_filler-search-type` = "")
  app$wait_for_idle(timeout = 15000)
  app$set_inputs(`gap_filler-search-results_rows_selected` = 1,
                 allow_no_input_binding_ = TRUE)
  app$click("gap_filler-search-basket_add")
  app$click("gap_filler-search-use_basket")
  app$wait_for_idle(timeout = 15000)
  app$set_inputs(`gap_filler-assign_source_type` = "dbgap_variable",
                 `gap_filler-assign_note` = "e2e gap fill",
                 `gap_filler-assign_merge_keys` = TRUE)
  app$click("gap_filler-assign_confirm")
  app$wait_for_idle(timeout = 15000)
  app$click("gap_filler-adopt")
  app$wait_for_idle(timeout = 30000)

  ex <- exports()
  expect_true(ex$mapping_valid[["4"]])
  expect_equal(ex$error_finding_count, 0L)
  expect_true(ex$can_generate)

  # 6. generate exam 4; the core variables appear in the output data dictionary
  app$set_inputs(`generate-exams` = "4", `generate-out_dir` = out_dir)
  app$click("generate-generate")
  app$wait_for_idle(timeout = 30000)
  expect_true(file.exists(file.path(out_dir, "ARIC_Exam4_extraction.Rmd")))
  expect_true(file.exists(file.path(out_dir, "ARIC_Exam4_cleaning.Rmd")))

  dd_file <- file.path(out_dir, "ARIC_Exam4_output_datadictionary_AMB_AUG2026.csv")
  expect_true(file.exists(dd_file))
  dd <- utils::read.csv(dd_file, stringsAsFactors = FALSE)
  expect_true(all(c("Cohort", "Cohort_Phase", "dbGaP_Subject_ID", "Subject_ID",
                    "Cohort_ID", "Fast_E4") %in% dd$variable))
})
