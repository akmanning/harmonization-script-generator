v17_csv_path <- function() {
  testthat::test_path("..", "..", "inst", "harmonizations", "TOPMed_Prediabetes_data_dictionary_v1.7.csv")
}

test_that("parse_coding_cell builds an ordered code->label map from clean 'code = label; ...' cells", {
  m <- parse_coding_cell("0 = No; 1 = Yes")
  expect_equal(m, list(`0` = "No", `1` = "Yes"))
})

test_that("parse_coding_cell preserves a label containing a comma", {
  m <- parse_coding_cell("0 = no treatment; 4 = diabetes treatment, medication not specified")
  expect_equal(m[["4"]], "diabetes treatment, medication not specified")
})

test_that("parse_coding_cell falls back to the raw string when not all segments are 'code = label'", {
  expect_equal(parse_coding_cell('e.g. "ARIC", "FHS"'), 'e.g. "ARIC", "FHS"')
  expect_equal(parse_coding_cell("Site codes"), "Site codes")
})

test_that("parse_coding_cell returns NULL for blank/NA cells", {
  expect_null(parse_coding_cell(NA_character_))
  expect_null(parse_coding_cell(""))
  expect_null(parse_coding_cell("   "))
})

test_that("import_definition_csv reads all 41 v1.7 variables in file order (acceptance)", {
  def <- import_definition_csv(v17_csv_path(), name = "TOPMed_Prediabetes", version = "1.7", validate = FALSE)
  expect_length(def$variables, 41)

  csv_order <- readr::read_csv(v17_csv_path(), col_types = readr::cols(.default = readr::col_character()))$variable_pattern
  expect_identical(vapply(def$variables, function(v) v$name, character(1)), csv_order)
})

test_that("import_definition_csv sets harmonization metadata from arguments, with the {LABEL} pattern", {
  def <- import_definition_csv(
    v17_csv_path(),
    name = "TOPMed_Prediabetes", version = "1.7", label = "Prediabetes", validate = FALSE
  )
  expect_equal(def$harmonization$name, "TOPMed_Prediabetes")
  expect_equal(def$harmonization$version, "1.7")
  expect_equal(def$harmonization$label, "Prediabetes")
  expect_equal(def$harmonization$output_file_pattern, "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}")
  expect_equal(def$harmonization$visit_placeholder, "_EX")
})

test_that("import_definition_csv marks 'Per file*' as exam_specific = FALSE with the raw text preserved", {
  def <- import_definition_csv(v17_csv_path(), name = "x", version = "1", validate = FALSE)
  prior <- def$variables[[which(vapply(def$variables, function(v) v$name, character(1)) == "Prior_exam_diabetes_diagnosis")]]
  expect_false(prior$exam_specific)
  expect_equal(prior$exam_specific_note, "Per file*")
})

test_that("import_definition_csv does not fabricate tags/derivation/blanking_rules (generic, trait-agnostic)", {
  def <- import_definition_csv(v17_csv_path(), name = "x", version = "1", validate = FALSE)
  expect_null(def$blanking_rules)
  expect_true(all(vapply(def$variables, function(v) is.null(v$derivation), logical(1))))
  expect_true(all(vapply(def$variables, function(v) is.null(v$tags), logical(1))))
})

test_that("import_definition_csv errors clearly on a CSV missing required columns", {
  bad_csv <- tempfile(fileext = ".csv")
  readr::write_csv(data.frame(variable_pattern = "x", type = "string"), bad_csv)
  expect_error(
    import_definition_csv(bad_csv, name = "x", version = "1"),
    "missing required column"
  )
})

test_that("CSV -> definition -> CSV round-trips the v1.7 file exactly (acceptance)", {
  def <- import_definition_csv(v17_csv_path(), name = "TOPMed_Prediabetes", version = "1.7", validate = FALSE)

  out_csv <- tempfile(fileext = ".csv")
  export_definition_csv(def, out_csv, validate = FALSE)

  original <- readr::read_csv(v17_csv_path(), col_types = readr::cols(.default = readr::col_character()))
  round_tripped <- readr::read_csv(out_csv, col_types = readr::cols(.default = readr::col_character()))

  expect_equal(dim(round_tripped), dim(original))
  expect_equal(names(round_tripped), names(original))
  expect_equal(as.data.frame(round_tripped), as.data.frame(original))
})

test_that("re-importing the exported CSV yields an identical definition (second round-trip leg)", {
  def <- import_definition_csv(v17_csv_path(), name = "TOPMed_Prediabetes", version = "1.7", validate = FALSE)
  out_csv <- tempfile(fileext = ".csv")
  export_definition_csv(def, out_csv, validate = FALSE)
  def2 <- import_definition_csv(out_csv, name = "TOPMed_Prediabetes", version = "1.7", validate = FALSE)
  expect_identical(def$variables, def2$variables)
})

test_that("export_definition_csv validates by default and rejects an invalid definition", {
  def <- list(harmonization = list(name = "x", version = "1"), variables = list(list(name = "v", type = "bogus")))
  expect_error(export_definition_csv(def, tempfile(fileext = ".csv")), "invalid type 'bogus'")
})

# --- category-level definitions (D8/D11) --------------------------------

test_that("import_definition_csv with category_name produces a valid category definition", {
  def <- import_definition_csv(v17_csv_path(), category_name = "Prediabetes_variables", version = "1")
  expect_identical(definition_kind(def), "category")
  expect_equal(def$harmonization$category_name, "Prediabetes_variables")
  expect_null(def$harmonization$name)
  expect_null(def$harmonization$output_file_pattern)
  expect_length(def$variables, 41)
})

test_that("import_definition_csv requires exactly one of name / category_name", {
  expect_error(
    import_definition_csv(v17_csv_path(), version = "1"),
    "Exactly one of 'name'.*or 'category_name'"
  )
  expect_error(
    import_definition_csv(v17_csv_path(), name = "x", category_name = "y", version = "1"),
    "Exactly one of 'name'.*or 'category_name'"
  )
})

test_that("import_definition_csv rejects an explicit output_file_pattern on a category import (D11)", {
  expect_error(
    import_definition_csv(
      v17_csv_path(), category_name = "x", version = "1",
      output_file_pattern = "{COHORT}_{EXAM}"
    ),
    "study-level only"
  )
})

test_that("export appends a category column only when a variable is categorized, and it re-imports", {
  def <- import_definition_csv(v17_csv_path(), name = "TOPMed_Prediabetes", version = "1.7", validate = FALSE)

  # uncategorized: legacy 9-column layout, no category column
  plain_csv <- tempfile(fileext = ".csv")
  export_definition_csv(def, plain_csv, validate = FALSE)
  expect_false("category" %in% names(readr::read_csv(plain_csv, col_types = readr::cols(.default = readr::col_character()))))

  # categorized: trailing category column, round-trips through import
  def$variables[[1]]$category <- "dbGAP_variables"
  def$variables[[2]]$category <- "dbGAP_variables"
  cat_csv <- tempfile(fileext = ".csv")
  export_definition_csv(def, cat_csv, validate = FALSE)

  exported <- readr::read_csv(cat_csv, col_types = readr::cols(.default = readr::col_character()))
  expect_identical(names(exported)[length(names(exported))], "category")
  expect_equal(exported$category[1:3], c("dbGAP_variables", "dbGAP_variables", NA))

  def2 <- import_definition_csv(cat_csv, name = "TOPMed_Prediabetes", version = "1.7", validate = FALSE)
  expect_identical(def$variables, def2$variables)
})
