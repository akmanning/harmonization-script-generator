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
