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
