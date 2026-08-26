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
    "phs000280.v9.p3.c1/phs000280.v9.pht001440.v7.p3.ARIC_Subject.MULTI.txt.gz"
  )
  expect_null(linkage_file_relpath(test_project_config(linkage = FALSE)))
})

test_that("consent-group text round-trips through parse/format", {
  groups <- parse_consent_groups_text("c1 = HMB-IRB\nc2=DS-CVD-IRB")
  expect_equal(groups, list(list(suffix = "c1", tag = "HMB-IRB"),
                            list(suffix = "c2", tag = "DS-CVD-IRB")))
  expect_equal(format_consent_groups_text(groups), "c1 = HMB-IRB\nc2 = DS-CVD-IRB")
  expect_equal(parse_consent_groups_text("  "), list())
  expect_equal(format_consent_groups_text(NULL), "")
  expect_error(parse_consent_groups_text("c1 HMB-IRB"), "could not parse")
})

test_that("assemble_project_config builds and validates a config from form values", {
  config <- assemble_project_config(
    project = list(cohort_label = "ARIC", phase_label = "N/A",
                   study_accession = "phs000280.v9.p3", analyst = "AMB", date_string = "AUG2026"),
    consent_groups = parse_consent_groups_text("c1 = HMB-IRB"),
    paths = list(dbgap_root = "gs://b/dbgap", output_root = "gs://b/out",
                 raw_data_subdir = "raw_data", transformed_data_subdir = "transformed_data",
                 dbgap_file_template = DEFAULT_DBGAP_FILE_TEMPLATE),
    linkage = NULL,
    attendance = list(mode = "keep_all")
  )
  expect_null(config$linkage)
  expect_equal(config$project$cohort_label, "ARIC")

  # an all-blank linkage block is dropped rather than failing validation
  config2 <- assemble_project_config(
    project = config$project, consent_groups = config$consent_groups,
    paths = config$paths,
    linkage = list(dataset_accession = "", dataset_name = "", file_template = "",
                   subject_id_column = "", dbgap_id_column = ""),
    attendance = list(mode = "filter", variable = "Attended_exam_EX")
  )
  expect_null(config2$linkage)
  expect_equal(config2$attendance$mode, "filter")

  expect_error(
    assemble_project_config(project = list(cohort_label = "ARIC"),
                            consent_groups = list(), paths = list()),
    "Invalid project configuration"
  )
})

test_that("write_project_config round-trips through read_project_config", {
  config <- read_project_config(system.file("examples", "ARIC", "config.yaml", package = "hsgen"))
  path <- file.path(tempdir(), "config_roundtrip.yaml")
  write_project_config(config, path)
  reread <- read_project_config(path)
  expect_equal(reread$project, config$project)
  expect_equal(reread$paths$dbgap_file_template, config$paths$dbgap_file_template)
})
