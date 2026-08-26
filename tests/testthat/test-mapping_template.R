test_that("one row is generated per exam-expanded definition variable, in definition order", {
  df <- generate_blank_mapping_template(test_mapping_definition(), exam = 4)
  expect_equal(names(df), MAPPING_CSV_COLUMNS)
  expect_equal(df$final_variable_name, c("Sex", "Age_E4", "SBP_E4", "FG_E4", "Prior_dx"))
  expect_equal(df$final_data_type, c("categorical", "continuous", "continuous", "continuous", "categorical"))
})

test_that("source_type defaults to 'derived' only for variables with a derivation rule", {
  df <- generate_blank_mapping_template(test_mapping_definition(), exam = 4)
  expect_equal(df$source_type, c(NA, NA, NA, "derived", NA))
})

test_that("accession and cohort_label, when supplied, are filled into every row", {
  df <- generate_blank_mapping_template(test_mapping_definition(), exam = 4, accession = "phs999999.v1.p1", cohort_label = "TEST")
  expect_true(all(df$accession == "phs999999.v1.p1"))
  expect_true(all(df$cohort_label == "TEST"))
})

test_that("write_blank_mapping_template writes a file that round-trips through the parser", {
  path <- tempfile(fileext = ".csv")
  out <- write_blank_mapping_template(test_mapping_definition(), exam = 4, path = path)
  expect_equal(out, path)
  expect_true(file.exists(path))

  parsed <- parse_mapping_csv(path, exam = 4)
  expect_equal(parsed$data$final_variable_name, c("Sex", "Age_E4", "SBP_E4", "FG_E4", "Prior_dx"))
})

test_that("acceptance: the blank template validates with zero errors and only unmapped-variable warnings", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    def <- test_mapping_definition()
    path <- tempfile(fileext = ".csv")
    write_blank_mapping_template(def, exam = 4, path = path)

    res <- validate_mapping(parse_mapping_csv(path, exam = 4), def, con = con)
    expect_equal(nrow(res$findings[res$findings$severity == "error", ]), 0)
    expect_true(res$valid)
    expect_true(all(res$findings$check_id[res$findings$severity == "warning"] == "row_unmapped_variable"))
    # every non-derived variable (i.e. every row with no source_type) is unmapped
    expect_equal(sum(res$findings$check_id == "row_unmapped_variable"), 4)
  })
})

# ---- per-category templates (milestone 10, D14) -----------------------

categorized_template_definition <- function() {
  list(
    harmonization = list(name = "Cat_Harm", version = "1", visit_placeholder = "_EX"),
    variables = list(
      list(name = "Sex", type = "categorical", exam_specific = FALSE, category = "Demographic_variables"),
      list(name = "Age_EX", type = "continuous", exam_specific = TRUE, category = "Demographic_variables"),
      list(name = "HbA1c_EX", type = "continuous", exam_specific = TRUE, category = "Glycemic_variables")
    )
  )
}

test_that("a category template holds only that category's variables, pre-filled (D14)", {
  df <- generate_blank_mapping_template(categorized_template_definition(), 4,
                                        category = "Demographic_variables")
  expect_equal(names(df), MAPPING_CSV_COLUMNS)
  expect_equal(df$final_variable_name, c("Sex", "Age_E4"))
  expect_true(all(df$category == "Demographic_variables"))
})

test_that("a whole-definition template pre-fills each variable's own category", {
  df <- generate_blank_mapping_template(categorized_template_definition(), 4)
  expect_equal(df$category, c("Demographic_variables", "Demographic_variables", "Glycemic_variables"))
})

test_that("an unknown category errors clearly", {
  expect_error(
    generate_blank_mapping_template(categorized_template_definition(), 4, category = "Nope"),
    "no variables in category 'Nope'"
  )
})

test_that("a written category template round-trips its category through parsing", {
  path <- file.path(tempdir(), "mapping_template_exam4_Glycemic_variables.csv")
  write_blank_mapping_template(categorized_template_definition(), 4, path,
                               category = "Glycemic_variables")
  parsed <- parse_mapping_csv(path)
  expect_equal(parsed$exam, 4L)
  expect_equal(parsed$category, "Glycemic_variables")
})
