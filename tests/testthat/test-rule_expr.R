test_that("a well-formed comparison expression over allowed columns validates", {
  result <- validate_expression("Fast_EX == 1", allowed_columns = c("Fast_EX", "GLU_EX"))
  expect_true(result$valid)
  expect_true(is.na(result$error))
})

test_that("a compound logical expression validates", {
  result <- validate_expression(
    "T1D_EX == 1 | SDM_EX == 1 | AGE_lt_25_EX == 1 | PRG_EX == 1",
    allowed_columns = c("T1D_EX", "SDM_EX", "AGE_lt_25_EX", "PRG_EX")
  )
  expect_true(result$valid)
})

test_that("is.na(), parentheses, and arithmetic are allowed", {
  expect_true(validate_expression("is.na(GLU_EX)", allowed_columns = "GLU_EX")$valid)
  expect_true(validate_expression("(GLU_EX / 88.57) > 1", allowed_columns = "GLU_EX")$valid)
})

test_that("an unknown column is rejected with a clear error", {
  result <- validate_expression("Fast_EX == 1", allowed_columns = c("GLU_EX"))
  expect_false(result$valid)
  expect_match(result$error, "unknown column 'Fast_EX'")
})

test_that("with allowed_columns = NULL, any bare symbol is accepted (function whitelist only)", {
  expect_true(validate_expression("Fast_EX == 1")$valid)
})

test_that("a disallowed function call is rejected with a clear error, not compiled", {
  result <- validate_expression("system('rm -rf /')", allowed_columns = NULL)
  expect_false(result$valid)
  expect_match(result$error, "disallowed function call 'system'")
})

test_that("assignment is rejected (not in the operator whitelist)", {
  result <- validate_expression("Fast_EX <- 1", allowed_columns = "Fast_EX")
  expect_false(result$valid)
})

test_that("a syntactically malformed expression is rejected with a parse error", {
  result <- validate_expression("Fast_EX ==", allowed_columns = "Fast_EX")
  expect_false(result$valid)
  expect_match(result$error, "could not parse expression")
})

test_that("multiple statements (';'-separated) are rejected", {
  result <- validate_expression("Fast_EX == 1; system('x')", allowed_columns = "Fast_EX")
  expect_false(result$valid)
})

test_that("assert_valid_expression stops with the validator's error message", {
  expect_error(assert_valid_expression("system('x')"), "disallowed function call")
  expect_silent(assert_valid_expression("Fast_EX == 1", allowed_columns = "Fast_EX"))
})
