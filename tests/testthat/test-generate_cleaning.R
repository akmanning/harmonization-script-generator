test_that("cleaning model emits variable blocks in definition order with before/after and assertions", {
  mapping <- test_generation_mapping()
  config <- test_project_config()
  definition <- test_generation_definition()
  rules <- test_generation_rules()

  result <- build_cleaning_script_model(mapping, definition, rules, config, exam = 1)
  text <- render_script_model(result$model)

  # definition order: Cohort ... Sex ... Fast_E1 ... FG_E1
  pos <- vapply(
    c("### Cohort", "### Sex", "### Fast_E1", "### FG_E1"),
    function(h) regexpr(h, text, fixed = TRUE)[1], numeric(1)
  )
  expect_true(all(pos > 0))
  expect_true(all(diff(pos) > 0))

  # before/after tables and the assertion for a coded categorical
  expect_match(text, 'print(table(df$Fast_E1, useNA = "always"))', fixed = TRUE)
  expect_match(text, 'stopifnot(all(is.na(df$Fast_E1) | df$Fast_E1 %in% c("0", "1", "-9")))', fixed = TRUE)
  expect_match(text, "print(summary(df$Age_E1))", fixed = TRUE)
  expect_match(text, "stopifnot(is.numeric(df$Age_E1) || all(is.na(df$Age_E1)))", fixed = TRUE)

  # rule-driven blocks compile through the milestone-4 rule library
  expect_match(text, "df <- df %>%", fixed = TRUE)
  expect_match(text, 'Sex == "M" ~ "1"', fixed = TRUE)

  # direct copies are documented, not silently skipped
  expect_match(text, "# direct copy: Age_E1", fixed = TRUE)

  # derivations run inside variable blocks; blanking comes after all blocks
  fg_pos <- regexpr("conditional_value", text, fixed = TRUE)[1]
  blank_pos <- regexpr("## Blanking rules", text, fixed = TRUE)[1]
  final_pos <- regexpr("expected_colnames <- c(", text, fixed = TRUE)[1]
  expect_true(fg_pos < blank_pos && blank_pos < final_pos)

  # blanking rule expanded for the exam and targeting the tagged group
  expect_match(text, "with(df, Fast_E1 == 0)", fixed = TRUE)
  expect_match(text, 'df[blank_when, c("FG_E1")] <- NA', fixed = TRUE)

  # final column set in definition order, output named by the pattern
  expect_match(text, '"Cohort",\n  "dbGaP_Subject_ID",\n  "Subject_ID",\n  "Sex"', fixed = TRUE)
  expect_match(text, "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}", fixed = TRUE)
  expect_match(text, "params$output_dd_file", fixed = TRUE)
  expect_match(text, "sessionInfo()", fixed = TRUE)
})

test_that("not_available mappings auto-fill and definition derivations are used when rules are absent", {
  mapping <- test_generation_mapping()
  config <- test_project_config()
  definition <- test_generation_definition()

  # no rules at all: FG_E1 must fall back to the definition's derivation,
  # HbA1c_E1 must auto-fill from its not_available mapping row
  result <- build_cleaning_script_model(mapping, definition, rules = NULL, config, exam = 1)
  text <- render_script_model(result$model)
  expect_match(text, "conditional_value", fixed = TRUE)
  expect_match(text, "Fast_E1 == 1", fixed = TRUE)
  expect_match(text, "not_available_fill", fixed = TRUE)
  expect_match(text, "dplyr::mutate(HbA1c_E1 = NA_real_)", fixed = TRUE)

  # Cohort (constant, no rule, not produced by extraction) is flagged
  expect_true(any(result$findings$check_id == "cleaning_rule_missing" &
                    result$findings$column == "Cohort"))
})

test_that("rules referencing columns extraction does not produce yield a warning finding and a WARNING comment", {
  mapping <- test_generation_mapping()
  config <- test_project_config()
  definition <- test_generation_definition()
  rules <- test_generation_rules()
  rules$exams[["1"]]$FG_E1$conditions <- list("Fast_E1 == 1", "Diabetes_status_E0 == 0")

  result <- build_cleaning_script_model(mapping, definition, rules, config, exam = 1)
  expect_true(any(result$findings$check_id == "rule_input_unknown" &
                    result$findings$column == "FG_E1"))
  text <- render_script_model(result$model)
  expect_match(text, "# WARNING:", fixed = TRUE)
  expect_match(text, "Diabetes_status_E0", fixed = TRUE)
})

test_that("attendance chunk is emitted when configured and skipped (with a finding) when unknown", {
  mapping <- test_generation_mapping()
  definition <- test_generation_definition()
  rules <- test_generation_rules()

  config <- test_project_config(attendance_variable = "Fast_EX", attendance_mode = "filter")
  result <- build_cleaning_script_model(mapping, definition, rules, config, exam = 1)
  text <- render_script_model(result$model)
  expect_match(text, "attendance_mode: filter", fixed = TRUE)
  expect_match(text, 'identical(params$attendance_mode, "filter")', fixed = TRUE)
  expect_match(text, "dplyr::filter(Fast_E1 == 1)", fixed = TRUE)

  config2 <- test_project_config(attendance_variable = "Attended_exam_EX")
  result2 <- build_cleaning_script_model(mapping, definition, rules, config2, exam = 1)
  expect_true(any(result2$findings$check_id == "attendance_variable_unknown"))
})

test_that("build_output_data_dictionary covers every definition variable with sources and transformations", {
  mapping <- test_generation_mapping()
  definition <- test_generation_definition()
  rules <- test_generation_rules()

  dd <- build_output_data_dictionary(definition, mapping, rules, exam = 1)
  expect_equal(dd$variable, definition_names_for_exam(definition, 1))

  sex <- dd[dd$variable == "Sex", ]
  expect_equal(sex$coding, "1=male; 2=female")
  expect_match(sex$source_variable, "GENDER (phv00204711.v3.p3)", fixed = TRUE)
  expect_match(sex$transformation, "recode_sex", fixed = TRUE)

  fg <- dd[dd$variable == "FG_E1", ]
  expect_match(fg$transformation, "conditional_value: GLU_E1 when Fast_E1 == 1", fixed = TRUE)

  age <- dd[dd$variable == "Age_E1", ]
  expect_equal(age$transformation, "direct copy of V1AGE01")
  expect_equal(age$units, "years")

  hba1c <- dd[dd$variable == "HbA1c_E1", ]
  expect_match(hba1c$transformation, "not available", fixed = TRUE)
})
