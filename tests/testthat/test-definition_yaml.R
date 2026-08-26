shipped_yaml_path <- function() {
  testthat::test_path("..", "..", "inst", "harmonizations", "topmed_prediabetes_v1.7.yaml")
}

sample_def <- function() {
  # tags/conditions are plain atomic character vectors, not lists: a
  # homogeneous sequence of scalar strings always round-trips through
  # yaml::write_yaml()/read_yaml() as an atomic vector (regardless of
  # length), never back as a list - see the shipped-YAML tests below, which
  # read a *single*-element case and compare with expect_equal() accordingly.
  list(
    harmonization = list(name = "Test_Harmonization", version = "1.0"),
    variables = list(
      list(name = "Sex", type = "categorical", coding = list(`1` = "male", `2` = "female")),
      list(
        name = "FG_EX", type = "continuous", units = "mg/dL",
        tags = c("fasting_dependent", "t2d_glycemic"),
        derivation = list(
          rule = "conditional_value", value_from = "GLU_EX",
          conditions = c("Fast_EX == 1", "Attended_exam_EX == 1")
        )
      )
    ),
    blanking_rules = list(list(when = "Fast_EX == 0", set_na = list(list(group = "fasting_dependent"))))
  )
}

test_that("write_definition then read_definition round-trips a definition exactly", {
  path <- tempfile(fileext = ".yaml")
  write_definition(sample_def(), path)
  expect_identical(read_definition(path), sample_def())
})

test_that("write_definition validates by default and refuses to write an invalid definition", {
  bad <- sample_def()
  bad$variables[[1]]$type <- "not-a-type"
  path <- tempfile(fileext = ".yaml")
  expect_error(write_definition(bad, path), "invalid type")
  expect_false(file.exists(path))
})

test_that("read_definition validates by default and errors clearly on a malformed file", {
  path <- tempfile(fileext = ".yaml")
  yaml::write_yaml(list(variables = list(list(type = "categorical"))), path)
  expect_error(read_definition(path), "missing required top-level 'harmonization' block")
})

test_that("read_definition(validate = FALSE) skips validation", {
  path <- tempfile(fileext = ".yaml")
  yaml::write_yaml(list(variables = list(list(type = "categorical"))), path)
  def <- read_definition(path, validate = FALSE)
  expect_null(def$harmonization)
})

# --- the shipped reference instance -----------------------------------

test_that("topmed_prediabetes_v1.7.yaml has all 41 variables, in CSV order (acceptance)", {
  def <- read_definition(shipped_yaml_path())
  expect_length(def$variables, 41)

  csv_path <- testthat::test_path("..", "..", "inst", "harmonizations", "TOPMed_Prediabetes_data_dictionary_v1.7.csv")
  csv_order <- readr::read_csv(csv_path, col_types = readr::cols(.default = readr::col_character()))$variable_pattern
  expect_identical(vapply(def$variables, function(v) v$name, character(1)), csv_order)
})

test_that("topmed_prediabetes_v1.7.yaml's FG_EX derivation matches SPEC's worked example (acceptance)", {
  def <- read_definition(shipped_yaml_path())
  fg <- def$variables[[which(vapply(def$variables, function(v) v$name, character(1)) == "FG_EX")]]

  expect_equal(fg$derivation$rule, "conditional_value")
  expect_equal(fg$derivation$value_from, "GLU_EX")
  expect_equal(fg$derivation$conditions, "Fast_EX == 1")
  expect_equal(fg$derivation[["else"]], "NA")
  expect_true("fasting_dependent" %in% fg$tags)
})

test_that("topmed_prediabetes_v1.7.yaml's blanking_rules match the two clean CSV trigger patterns (acceptance)", {
  def <- read_definition(shipped_yaml_path())
  expect_length(def$blanking_rules, 2)

  triggers <- vapply(def$blanking_rules, function(r) r$when, character(1))
  expect_true("T1D_EX == 1 | SDM_EX == 1 | AGE_lt_25_EX == 1 | PRG_EX == 1" %in% triggers)
  expect_true("Fast_EX == 0" %in% triggers)

  groups <- vapply(def$blanking_rules, function(r) r$set_na[[1]]$group, character(1))
  expect_setequal(groups, c("t2d_glycemic", "fasting_dependent"))

  t2d_tagged <- vapply(def$variables, function(v) "t2d_glycemic" %in% v$tags, logical(1))
  expect_setequal(
    vapply(def$variables[t2d_tagged], function(v) v$name, character(1)),
    c("T2D_self_report_EX", "T2D_physician_diagnosis_EX", "T2D_treatment_EX", "Reported_T2D_EX")
  )
})

test_that("topmed_prediabetes_v1.7.yaml's label feeds the {LABEL} placeholder", {
  def <- read_definition(shipped_yaml_path())
  expect_equal(def$harmonization$label, "Prediabetes")
  expect_match(def$harmonization$output_file_pattern, "\\{LABEL\\}", fixed = FALSE)
})

test_that("topmed_prediabetes_v1.7.yaml still loads as a study definition (D8 backward compat)", {
  def <- read_definition(shipped_yaml_path())
  expect_identical(definition_kind(def), "study")
})

# --- the bundled category library (D8/D9) ------------------------------

categories_dir <- function() {
  testthat::test_path("..", "..", "inst", "harmonizations", "categories")
}

test_that("the two reference category files load unmodified as category definitions", {
  demo <- read_definition(file.path(categories_dir(), "variable_category_Demographic_variables.yaml"))
  expect_identical(definition_kind(demo), "category")
  expect_equal(demo$harmonization$category_name, "Demographic_variables")
  expect_equal(demo$harmonization$label, "Demographics")
  expect_equal(demo$harmonization$version, "1")
  expect_null(demo$harmonization$name)
  expect_null(demo$harmonization$output_file_pattern)
  expect_identical(
    vapply(demo$variables, function(v) v$name, character(1)),
    c("Study_Site", "Attended_exam_EX", "Age_EX", "Sex")
  )

  core <- read_definition(file.path(categories_dir(), "variable_category_dbGAP_variables.yaml"))
  expect_identical(definition_kind(core), "category")
  expect_equal(core$harmonization$category_name, "dbGAP_variables")
  expect_identical(
    vapply(core$variables, function(v) v$name, character(1)),
    c("Cohort", "Cohort_Phase", "dbGaP_Subject_ID", "Subject_ID", "Cohort_ID")
  )
})

test_that("every bundled category file validates, follows the D9 filename convention, and round-trips", {
  paths <- list.files(categories_dir(), pattern = "\\.yaml$", full.names = TRUE)
  expect_length(paths, 10)
  for (path in paths) {
    def <- read_definition(path)
    expect_identical(definition_kind(def), "category")
    expect_equal(basename(path), sprintf("variable_category_%s.yaml", def$harmonization$category_name))

    out <- tempfile(fileext = ".yaml")
    write_definition(def, out)
    expect_identical(read_definition(out), def)
  }
})

test_that("the split category files partition the v1.7 study variables exactly", {
  study <- read_definition(shipped_yaml_path())
  study_names <- vapply(study$variables, function(v) v$name, character(1))

  paths <- list.files(categories_dir(), pattern = "\\.yaml$", full.names = TRUE)
  category_names <- unlist(lapply(paths, function(p) {
    vapply(read_definition(p)$variables, function(v) v$name, character(1))
  }))
  expect_identical(anyDuplicated(category_names), 0L)
  expect_setequal(category_names, study_names)
})

test_that("a study definition with sources and per-variable categories round-trips", {
  def <- sample_def()
  def$harmonization$sources <- list(
    list(file = "variable_category_dbGAP_variables.yaml", category_name = "dbGAP_variables", version = "1")
  )
  def$variables[[1]]$category <- "Demographic_variables"
  def$variables[[2]]$category <- "Glycemic_variables"

  path <- tempfile(fileext = ".yaml")
  write_definition(def, path)
  expect_identical(read_definition(path), def)
})
