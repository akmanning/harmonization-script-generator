# coverage_status_for_exam() / coverage_matrix() (SPEC section 3.8) and
# summarize_findings(). Reuses helper-mapping.R's definition + row builders.

coverage_mapping_e4 <- function() {
  rbind(
    mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                source_type = "dbgap_variable", variable_name = "GENDER"),
    mapping_row(final_variable_name = "Age_E4", final_data_type = "continuous",
                source_type = "dbgap_variable", variable_name = "V4AGE41"),
    mapping_row(final_variable_name = "FG_E4", final_data_type = "continuous",
                source_type = "derived"),
    mapping_row(final_variable_name = "Prior_dx", final_data_type = "categorical",
                source_type = "constant", note = "always 0"),
    # helper + merge_key rows never produce a final column
    mapping_row(variable_name = "FAST0841", source_type = "helper"),
    mapping_row(variable_name = "SUBJECT_ID", source_type = "merge_key")
  )
}

test_that("coverage_status_for_exam reports every status in definition order", {
  status <- coverage_status_for_exam(coverage_mapping_e4(), test_mapping_definition(), 4)

  expect_equal(status$variable, c("Sex", "Age_EX", "SBP_EX", "FG_EX", "Prior_dx"))
  expect_equal(status$expanded_name, c("Sex", "Age_E4", "SBP_E4", "FG_E4", "Prior_dx"))
  expect_equal(status$status, c("mapped", "mapped", "missing", "derived", "constant"))
  expect_true(all(status$status %in% COVERAGE_STATUSES))
})

test_that("not_available rows and useTF=FALSE rows are honored", {
  mapping <- rbind(
    # production files mark not_available rows useTF = FALSE: still counted
    mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                source_type = "not_available", useTF = "FALSE"),
    # an unused dbGaP candidate (useTF = FALSE) does NOT count as coverage
    mapping_row(final_variable_name = "Age_E4", final_data_type = "continuous",
                source_type = "dbgap_variable", useTF = "FALSE")
  )
  status <- coverage_status_for_exam(mapping, test_mapping_definition(), 4)
  expect_equal(status$status[status$variable == "Sex"], "not available")
  expect_equal(status$status[status$variable == "Age_EX"], "missing")
})

test_that("a mapping without a source_type column still counts as mapped", {
  mapping <- mapping_row(final_variable_name = "Sex", final_data_type = "categorical")
  mapping$source_type <- NULL
  status <- coverage_status_for_exam(mapping, test_mapping_definition(), 4)
  expect_equal(status$status[status$variable == "Sex"], "mapped")
})

test_that("coverage_matrix orders exams numerically and keeps definition order", {
  def <- test_mapping_definition()
  m <- coverage_matrix(list("10" = coverage_mapping_e4(), "2" = coverage_mapping_e4()), def)

  expect_equal(names(m), c("variable", "type", "exam_2", "exam_10"))
  expect_equal(m$variable, c("Sex", "Age_EX", "SBP_EX", "FG_EX", "Prior_dx"))
  # exam-specific rows differ per exam: the E4-named mapping covers neither exam 2 nor 10
  expect_equal(m$exam_2[m$variable == "Age_EX"], "missing")
  expect_equal(m$exam_2[m$variable == "Sex"], "mapped")
})

test_that("coverage_matrix with no mappings is just the variable/type frame", {
  m <- coverage_matrix(list(), test_mapping_definition())
  expect_equal(names(m), c("variable", "type"))
  expect_equal(nrow(m), 5)
})

test_that("summarize_findings counts by severity with zero-filled levels", {
  findings <- rbind(
    hsgen:::new_finding("a", "error", "boom"),
    hsgen:::new_finding("b", "warning", c("w1", "w2"))
  )
  counts <- summarize_findings(findings)
  expect_equal(counts, c(error = 1L, warning = 2L, info = 0L))
  expect_equal(summarize_findings(hsgen:::empty_findings()), c(error = 0L, warning = 0L, info = 0L))
})
