minimal_valid_def <- function() {
  list(
    harmonization = list(name = "Test_Harmonization", version = "1.0"),
    variables = list(
      list(name = "Sex", type = "categorical"),
      list(name = "Age_EX", type = "continuous")
    )
  )
}

test_that("a minimal well-formed definition validates", {
  result <- validate_definition(minimal_valid_def())
  expect_true(result$valid)
  expect_length(result$errors, 0)
})

test_that("missing harmonization.name is reported clearly", {
  def <- minimal_valid_def()
  def$harmonization$name <- NULL
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "harmonization.name: required", all = FALSE)
})

test_that("a blank harmonization.name (empty string) is also reported", {
  def <- minimal_valid_def()
  def$harmonization$name <- "   "
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "harmonization.name: required", all = FALSE)
})

test_that("a missing variable name is reported with its position", {
  def <- minimal_valid_def()
  def$variables[[2]]$name <- NULL
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "variables\\[2\\]: missing required field 'name'", all = FALSE)
})

test_that("a bad/unknown type is reported with the allowed vocabulary", {
  def <- minimal_valid_def()
  def$variables[[1]]$type <- "float"
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(
    result$errors,
    "variables\\[1\\] \\(Sex\\): invalid type 'float' \\(must be one of: categorical, continuous, character, string\\)",
    all = FALSE
  )
})

test_that("duplicate variable names are reported", {
  def <- minimal_valid_def()
  def$variables[[2]]$name <- "Sex"
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "variables\\[2\\] \\(Sex\\): duplicate variable name 'Sex'", all = FALSE)
})

test_that("an unknown derivation rule reference is reported with the rule vocabulary", {
  def <- minimal_valid_def()
  def$variables[[2]]$derivation <- list(rule = "made_up_rule")
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "variables\\[2\\] \\(Age_EX\\): unknown derivation rule 'made_up_rule'", all = FALSE)
  expect_match(result$errors, "conditional_value", all = FALSE)
})

test_that("a known derivation rule passes", {
  def <- minimal_valid_def()
  def$variables[[2]]$derivation <- list(rule = "conditional_value", value_from = "Sex")
  expect_true(validate_definition(def)$valid)
})

test_that("a blanking rule referencing an untagged group is reported", {
  def <- minimal_valid_def()
  def$blanking_rules <- list(list(when = "Sex == 1", set_na = list(list(group = "nonexistent_group"))))
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "unknown rule reference - no variable is tagged 'nonexistent_group'", all = FALSE)
})

test_that("a blanking rule referencing a tag that a variable actually carries passes", {
  def <- minimal_valid_def()
  def$variables[[2]]$tags <- list("some_group")
  def$blanking_rules <- list(list(when = "Sex == 1", set_na = list(list(group = "some_group"))))
  expect_true(validate_definition(def)$valid)
})

test_that("a blanking rule referencing an unknown variable name (not a group) is reported", {
  def <- minimal_valid_def()
  def$blanking_rules <- list(list(when = "Sex == 1", set_na = list("Nonexistent_Var")))
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "unknown rule reference - no variable named 'Nonexistent_Var'", all = FALSE)
})

test_that("an empty variables list is reported", {
  def <- minimal_valid_def()
  def$variables <- list()
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "variables: must be a non-empty list", all = FALSE)
})

test_that("a missing top-level harmonization block is reported", {
  result <- validate_definition(list(variables = list(list(name = "x", type = "string"))))
  expect_false(result$valid)
  expect_match(result$errors, "missing required top-level 'harmonization' block", all = FALSE)
})

test_that("assert_valid_definition throws with all messages, and returns the def invisibly when valid", {
  def <- minimal_valid_def()
  def$variables[[1]]$type <- "float"
  expect_error(assert_valid_definition(def), "invalid type 'float'")
  expect_identical(assert_valid_definition(minimal_valid_def()), minimal_valid_def())
})
