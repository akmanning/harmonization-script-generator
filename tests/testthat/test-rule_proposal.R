test_that("FAST0841 ({0,1,T} observed) proposes map_values T->-9", {
  row <- list(variable_name = "FAST0841", final_variable_name = "Fast_E4")
  rule <- propose_rule(row, exam = 4, observed_codes = c("0", "1", "T"), definition = proposal_test_definition())
  expect_equal(rule, list(rule = "map_values", input = "FAST0841", mapping = list(T = "-9"), na_to = "-9"))
})

test_that("MSRA08F ({N,Y,U}) proposes N->0, Y->4, U->-9 for T2D_treatment", {
  row <- list(variable_name = "MSRA08F", final_variable_name = "T2D_treatment_E4")
  rule <- propose_rule(row, exam = 4, observed_codes = c("N", "Y", "U"), definition = proposal_test_definition())
  expect_equal(rule$rule, "map_values")
  expect_equal(rule$input, "MSRA08F")
  expect_equal(rule$mapping, list(N = "0", Y = "4", U = "-9"))
  expect_equal(rule$na_to, "-9")
})

test_that("a proposed map_values rule compiles and executes correctly", {
  row <- list(variable_name = "MSRA08F", final_variable_name = "T2D_treatment_E4")
  rule <- propose_rule(row, exam = 4, observed_codes = c("N", "Y", "U"), definition = proposal_test_definition())
  code <- compile_rule(rule, output = "T2D_treatment_E4")
  out <- run_rule_code(code, data.frame(MSRA08F = c("N", "Y", "U", NA), stringsAsFactors = FALSE))
  expect_equal(out$T2D_treatment_E4, c("0", "4", "-9", "-9"))
})

test_that("no proposal when every observed code already matches the target coding", {
  row <- list(variable_name = "FAST0841", final_variable_name = "Fast_E4")
  rule <- propose_rule(row, exam = 4, observed_codes = c("0", "1"), definition = proposal_test_definition())
  expect_null(rule)
})

test_that("no proposal for a continuous target", {
  row <- list(variable_name = "V4AGE41", final_variable_name = "Age_E4")
  rule <- propose_rule(row, exam = 4, observed_codes = c("40", "50"), definition = proposal_test_definition())
  expect_null(rule)
})

test_that("no proposal when the final_variable_name isn't in the active definition for this exam", {
  row <- list(variable_name = "X", final_variable_name = "Not_A_Target_E4")
  rule <- propose_rule(row, exam = 4, observed_codes = c("N", "Y"), definition = proposal_test_definition())
  expect_null(rule)
})

test_that("propose_map_values_rule falls back to the missing code for an unrecognized residual code", {
  rule <- propose_map_values_rule("x", c("0", "1", "Q"), list(`0` = "No", `1` = "Yes"), "-9")
  expect_equal(rule$mapping, list(Q = "-9"))
})
