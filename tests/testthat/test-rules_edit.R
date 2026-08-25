# Rule-editor helpers (rules_edit.R): get/set/remove entries + YAML preview.

valid_entry <- function() {
  list(rule = "map_values", input = "Fast_E4",
       mapping = list(N = "0", Y = "1"), na_to = "-9")
}

test_that("rules_set_entry creates the structure from NULL and stores the entry", {
  rules <- rules_set_entry(NULL, 4, "Fast_E4", valid_entry())
  expect_equal(names(rules$exams), "4")
  expect_equal(rules_get_entry(rules, 4, "Fast_E4")$rule, "map_values")
  # exam key is matched as a string either way
  expect_equal(rules_get_entry(rules, "4", "Fast_E4")$rule, "map_values")
  expect_null(rules_get_entry(rules, 5, "Fast_E4"))
  expect_null(rules_get_entry(NULL, 4, "Fast_E4"))
})

test_that("rules_set_entry replaces an existing entry and rejects invalid rules", {
  rules <- rules_set_entry(NULL, 4, "Fast_E4", valid_entry())
  updated <- valid_entry()
  updated$mapping$U <- "-9"
  rules <- rules_set_entry(rules, 4, "Fast_E4", updated)
  expect_equal(rules_get_entry(rules, 4, "Fast_E4")$mapping$U, "-9")
  expect_equal(length(rules$exams[["4"]]), 1)

  expect_error(rules_set_entry(rules, 4, "Bad", list(rule = "no_such_rule")))
  expect_error(rules_set_entry(rules, 4, "Bad", list(rule = "map_values")))
  # a failed set leaves the rules untouched structure-wise
  expect_null(rules_get_entry(rules, 4, "Bad"))
})

test_that("rules_remove_entry drops the entry and prunes an emptied exam", {
  rules <- rules_set_entry(NULL, 4, "Fast_E4", valid_entry())
  rules <- rules_set_entry(rules, 4, "Sex", list(rule = "recode_sex", input = "Sex",
                                                 mapping = list(F = "2", M = "1")))
  rules <- rules_remove_entry(rules, 4, "Sex")
  expect_null(rules_get_entry(rules, 4, "Sex"))
  expect_equal(names(rules$exams[["4"]]), "Fast_E4")

  rules <- rules_remove_entry(rules, 4, "Fast_E4")
  expect_null(rules$exams[["4"]])
})

test_that("preview_rule_entry_yaml compiles a valid entry to code", {
  result <- preview_rule_entry_yaml(
    "rule: map_values\ninput: Fast_E4\nmapping: {N: '0', Y: '1'}\nna_to: '-9'",
    output = "Fast_E4"
  )
  expect_null(result$error)
  expect_equal(result$entry$rule, "map_values")
  expect_match(result$code, "Fast_E4")
  expect_match(result$code, "case_when|mutate")
})

test_that("preview_rule_entry_yaml surfaces YAML and rule errors instead of throwing", {
  bad_yaml <- preview_rule_entry_yaml("rule: [unclosed", output = "X")
  expect_null(bad_yaml$code)
  expect_match(bad_yaml$error, "YAML parse error")

  bad_rule <- preview_rule_entry_yaml("rule: no_such_rule", output = "X")
  expect_equal(bad_rule$entry$rule, "no_such_rule")
  expect_null(bad_rule$code)
  expect_true(nzchar(bad_rule$error))

  expect_equal(preview_rule_entry_yaml("", output = "X")$error, "empty rule")
  expect_equal(preview_rule_entry_yaml(NULL, output = "X")$error, "empty rule")
})
