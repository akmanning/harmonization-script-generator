shipped_rules_path <- function() {
  testthat::test_path("..", "..", "inst", "examples", "ARIC", "rules.yaml")
}

sample_rules <- function() {
  list(exams = list(`4` = list(
    Cohort = list(rule = "constant", value = "ARIC"),
    Fast_E4 = list(rule = "map_values", input = "Fast_E4", mapping = list(T = "-9"), na_to = "-9")
  )))
}

test_that("write_rules then read_rules round-trips a rules file exactly", {
  path <- tempfile(fileext = ".yaml")
  write_rules(sample_rules(), path)
  round_tripped <- read_rules(path)
  expect_equal(round_tripped, sample_rules())
})

test_that("a well-formed rules file validates with zero findings", {
  result <- validate_rules(sample_rules())
  expect_equal(nrow(result$findings), 0)
  expect_true(result$valid)
})

test_that("a rules file with no 'exams' block is an error", {
  result <- validate_rules(list())
  expect_false(result$valid)
  expect_match(result$findings$check_id, "rules_missing_exams", all = FALSE)
})

test_that("a rule with a missing required parameter is reported as a compile-error finding", {
  rules <- list(exams = list(`4` = list(Fast_E4 = list(rule = "map_values", input = "Fast_E4"))))
  result <- validate_rules(rules)
  expect_false(result$valid)
  f <- result$findings[result$findings$check_id == "rules_compile_error", ]
  expect_equal(nrow(f), 1)
  expect_equal(f$column, "Fast_E4")
  expect_match(f$message, "requires a non-empty, named 'mapping'")
})

test_that("an unknown rule type is reported as a compile-error finding", {
  rules <- list(exams = list(`4` = list(Foo = list(rule = "made_up_rule"))))
  result <- validate_rules(rules)
  expect_false(result$valid)
  expect_match(result$findings$message, "unknown rule type 'made_up_rule'", all = FALSE)
})

test_that("assert_valid_rules stops with a formatted, located error", {
  rules <- list(exams = list(`4` = list(Fast_E4 = list(rule = "map_values"))))
  expect_error(assert_valid_rules(rules), "Invalid rules file")
  expect_error(assert_valid_rules(rules), "\\[exam 4\\]")
})

test_that("compile_rules_for_exam compiles every entry for the requested exam, in order", {
  compiled <- compile_rules_for_exam(sample_rules(), 4)
  expect_named(compiled, c("Cohort", "Fast_E4"))
  expect_match(compiled$Cohort, "constant")
  expect_match(compiled$Fast_E4, "map_values")
})

test_that("compile_rules_for_exam errors clearly for an exam not in the file", {
  expect_error(compile_rules_for_exam(sample_rules(), 99), "no rules found for exam '99'")
})

test_that("the shipped ARIC Exam 4 rules.yaml fixture loads, validates, and compiles every rule", {
  rules <- read_rules(shipped_rules_path())
  result <- validate_rules(rules)
  expect_equal(nrow(result$findings), 0, info = paste(capture.output(print(result$findings)), collapse = "\n"))
  expect_true(result$valid)

  compiled <- compile_rules_for_exam(rules, 4)
  expect_gt(length(compiled), 15)
  expect_true(all(vapply(compiled, function(code) is.character(code) && nzchar(code), logical(1))))

  # every rule type from SPEC 5.3 that the ARIC fixture uses is represented
  rule_types_used <- vapply(rules$exams[["4"]], function(entry) {
    step1 <- if (is.null(entry$rule)) entry[[1]] else entry
    step1$rule
  }, character(1))
  expect_true(all(c(
    "constant", "map_values", "recode_sex", "any_of", "flag_with_exclusion_list",
    "threshold_flag", "not_available_fill", "conditional_value", "unit_convert",
    "prior_exam_composite"
  ) %in% rule_types_used))
})

test_that("the shipped CA_E4 skin-cancer rule reproduces the documented cases end-to-end", {
  rules <- read_rules(shipped_rules_path())
  code <- compile_rules_for_exam(rules, 4)$CA_E4
  df <- data.frame(
    PHXB6F_derive_CA_E4 = c("Y", "Y", "U"),
    PHXB6G_derive_CA_E4 = c("BASAL CELL FACE", "MELANOMA", NA),
    stringsAsFactors = FALSE
  )
  out <- run_rule_code(code, df)
  expect_equal(out$CA_E4, c("0", "1", "-9"))
})
