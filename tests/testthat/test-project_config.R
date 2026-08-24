test_that("the shipped ARIC config.yaml reads and validates", {
  path <- system.file("examples", "ARIC", "config.yaml", package = "hsgen")
  config <- read_project_config(path)
  expect_equal(config$project$cohort_label, "ARIC")
  expect_length(config$consent_groups, 2)
  expect_equal(config$attendance$mode, "keep_all")
})

test_that("validate_project_config reports missing fields with locations", {
  config <- test_project_config()
  config$project$analyst <- NULL
  config$consent_groups[[1]]$tag <- NULL
  result <- validate_project_config(config)
  expect_false(result$valid)
  expect_true(any(grepl("project.analyst", result$errors)))
  expect_true(any(grepl("consent_groups\\[1\\]", result$errors)))
})

test_that("validate_project_config requires a full versioned study accession", {
  config <- test_project_config()
  config$project$study_accession <- "phs000280"
  result <- validate_project_config(config)
  expect_false(result$valid)
  expect_true(any(grepl("study_accession", result$errors)))
})

test_that("validate_project_config checks attendance mode and linkage completeness", {
  config <- test_project_config()
  config$attendance$mode <- "drop_everyone"
  config$linkage$subject_id_column <- NULL
  result <- validate_project_config(config)
  expect_false(result$valid)
  expect_true(any(grepl("attendance.mode", result$errors)))
  expect_true(any(grepl("linkage.subject_id_column", result$errors)))
})

test_that("dbgap_file_relpath expands the observed ARIC layout", {
  config <- test_project_config()
  relpath <- dbgap_file_relpath(
    config, "pht012813.v2.p3", "DERIVE48",
    list(suffix = "c1", tag = "HMB-IRB")
  )
  expect_equal(
    relpath,
    "phs000280.v9.p3.c1/phs000280.v9.pht012813.v2.p3.c1.DERIVE48.HMB-IRB.txt.gz"
  )
})

test_that("linkage_file_relpath expands the MULTI-file layout", {
  config <- test_project_config()
  expect_equal(
    linkage_file_relpath(config),
    "phs000280.v9.p3.c1/phs000280.v9.pht001440.v7.p3.MULTI.txt.gz"
  )
  expect_null(linkage_file_relpath(test_project_config(linkage = FALSE)))
})
