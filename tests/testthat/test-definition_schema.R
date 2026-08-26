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

# --- definition kinds: study vs category (D8-D11) ----------------------

minimal_category_def <- function() {
  list(
    harmonization = list(category_name = "Demographic_variables", version = "1"),
    variables = list(
      list(name = "Sex", type = "categorical"),
      list(name = "Age_EX", type = "continuous")
    )
  )
}

test_that("a minimal category-level definition validates", {
  result <- validate_definition(minimal_category_def())
  expect_true(result$valid)
  expect_length(result$errors, 0)
})

test_that("definition_kind is inferred from the header key (D8)", {
  expect_identical(definition_kind(minimal_valid_def()), "study")
  expect_identical(definition_kind(minimal_category_def()), "category")
})

test_that("definition_kind errors when neither or both identity keys are present", {
  neither <- minimal_valid_def()
  neither$harmonization$name <- NULL
  expect_error(definition_kind(neither), "exactly one of")

  both <- minimal_valid_def()
  both$harmonization$category_name <- "X"
  expect_error(definition_kind(both), "exactly one of")
})

test_that("a definition with both name and category_name is rejected", {
  def <- minimal_valid_def()
  def$harmonization$category_name <- "Demographic_variables"
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "'name' and 'category_name' are mutually exclusive", all = FALSE)
})

test_that("a definition with neither name nor category_name is rejected, pointing at both options", {
  def <- minimal_valid_def()
  def$harmonization$name <- NULL
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "harmonization.name: required.*category_name", all = FALSE)
})

test_that("output_file_pattern on a category definition is rejected (D11)", {
  def <- minimal_category_def()
  def$harmonization$output_file_pattern <- "{COHORT}_{EXAM}"
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "output_file_pattern: not allowed on a category-level definition", all = FALSE)
})

test_that("sources on a category definition is rejected (study-only, D10)", {
  def <- minimal_category_def()
  def$harmonization$sources <- list(list(file = "x.yaml", category_name = "X", version = "1"))
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "sources: not allowed on a category-level definition", all = FALSE)
})

test_that("well-formed sources on a study definition validate (D10)", {
  def <- minimal_valid_def()
  def$harmonization$sources <- list(
    list(file = "variable_category_dbGAP_variables.yaml", category_name = "dbGAP_variables", version = "1"),
    list(file = "variable_category_Demographic_variables.yaml", category_name = "Demographic_variables", version = "1")
  )
  expect_true(validate_definition(def)$valid)
})

test_that("a sources entry missing category_name is rejected", {
  def <- minimal_valid_def()
  def$harmonization$sources <- list(list(file = "x.yaml", version = "1"))
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "sources\\[1\\].*'category_name'", all = FALSE)
})

test_that("a per-variable category string is accepted on a study definition", {
  def <- minimal_valid_def()
  def$variables[[1]]$category <- "Demographic_variables"
  expect_true(validate_definition(def)$valid)
})

test_that("a non-string per-variable category is rejected", {
  def <- minimal_valid_def()
  def$variables[[1]]$category <- list("a", "b")
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "'category' must be a single non-empty string", all = FALSE)
})

test_that("in a category file, a variable's category must match the header's category_name", {
  def <- minimal_category_def()
  def$variables[[1]]$category <- "Some_other_category"
  result <- validate_definition(def)
  expect_false(result$valid)
  expect_match(result$errors, "'category' is 'Some_other_category' but this category-level definition is 'Demographic_variables'", all = FALSE)

  def$variables[[1]]$category <- "Demographic_variables"
  expect_true(validate_definition(def)$valid)
})

test_that("a category definition may omit blanking_rules, tags, and derivation entirely", {
  def <- minimal_category_def()
  expect_null(def$blanking_rules)
  expect_true(validate_definition(def)$valid)
})

test_that("assert_valid_definition throws with all messages, and returns the def invisibly when valid", {
  def <- minimal_valid_def()
  def$variables[[1]]$type <- "float"
  expect_error(assert_valid_definition(def), "invalid type 'float'")
  expect_identical(assert_valid_definition(minimal_valid_def()), minimal_valid_def())
})
