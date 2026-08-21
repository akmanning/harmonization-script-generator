# One snapshot test per rule type (emitted code) plus one execution test per
# rule type (eval generated code on a synthetic tibble) - SPEC section 5.3 /
# milestone 4 acceptance criteria.

# ---- map_values / recode_sex ------------------------------------------------

test_that("map_values: emitted code (snapshot)", {
  rule <- list(rule = "map_values", input = "Fast_E4", mapping = list(T = "-9"), na_to = "-9")
  expect_snapshot(cat(compile_rule(rule, output = "Fast_E4")))
})

test_that("map_values: N/Y/NA -> 0/1/-9", {
  rule <- list(rule = "map_values", input = "x", mapping = list(N = "0", Y = "1"), na_to = "-9")
  code <- compile_rule(rule, output = "x")
  out <- run_rule_code(code, data.frame(x = c("N", "Y", NA), stringsAsFactors = FALSE))
  expect_equal(out$x, c("0", "1", "-9"))
})

test_that("map_values: treatment-style Y -> 4", {
  rule <- list(rule = "map_values", input = "x", mapping = list(N = "0", Y = "4"), na_to = "-9")
  code <- compile_rule(rule, output = "x")
  out <- run_rule_code(code, data.frame(x = c("N", "Y", NA), stringsAsFactors = FALSE))
  expect_equal(out$x, c("0", "4", "-9"))
})

test_that("map_values: FAST0841-style {0,1,T} -> unmapped codes pass through, T -> -9", {
  rule <- list(rule = "map_values", input = "x", mapping = list(T = "-9"), na_to = "-9")
  code <- compile_rule(rule, output = "x")
  out <- run_rule_code(code, data.frame(x = c("0", "1", "T", NA), stringsAsFactors = FALSE))
  expect_equal(out$x, c("0", "1", "-9", "-9"))
})

test_that("recode_sex: F/M -> 2/1", {
  rule <- list(rule = "recode_sex", input = "Sex", mapping = list(F = "2", M = "1"))
  code <- compile_rule(rule, output = "Sex")
  out <- run_rule_code(code, data.frame(Sex = c("F", "M"), stringsAsFactors = FALSE))
  expect_equal(out$Sex, c("2", "1"))
})

# ---- unit_convert -------------------------------------------------------------

test_that("unit_convert: emitted code (snapshot)", {
  rule <- list(rule = "unit_convert", input = "INS_E4", factor = 6.945, operation = "multiply", citation = "PMC6501531 / NIDDK")
  expect_snapshot(cat(compile_rule(rule, output = "INS_E4")))
})

test_that("unit_convert: insulin uIU/mL -> pmol/L is *6.945, NOT *6", {
  rule <- list(rule = "unit_convert", input = "x", factor = 6.945, operation = "multiply")
  code <- compile_rule(rule, output = "x")
  out <- run_rule_code(code, data.frame(x = 10))
  expect_equal(out$x, 69.45)
  expect_false(isTRUE(all.equal(out$x, 60)))
})

test_that("unit_convert: triglycerides mg/dL -> mmol/L is /88.57", {
  rule <- list(rule = "unit_convert", input = "x", factor = 88.57, operation = "divide")
  code <- compile_rule(rule, output = "x")
  out <- run_rule_code(code, data.frame(x = c(88.57, 177.14)))
  expect_equal(out$x, c(1, 2))
})

test_that("unit_convert: an 'expression' form is validated and used verbatim", {
  rule <- list(rule = "unit_convert", input = "x", expression = "x / 88.57")
  code <- compile_rule(rule, output = "x")
  out <- run_rule_code(code, data.frame(x = 88.57))
  expect_equal(out$x, 1)
})

test_that("unit_convert: an unsafe 'expression' is rejected, not compiled", {
  rule <- list(rule = "unit_convert", input = "x", expression = "system('x')")
  expect_error(compile_rule(rule, output = "x"), "disallowed function call")
})

# ---- any_of / case_when_generic ------------------------------------------------

test_that("any_of: emitted code (snapshot)", {
  rule <- list(
    rule = "any_of", inputs = list("T2D_self_report_E4", "T2D_physician_diagnosis_E4"),
    equals = "1", na_values = list("-9"), na_value = "-9"
  )
  expect_snapshot(cat(compile_rule(rule, output = "Reported_T2D_E4")))
})

test_that("any_of: Reported_T2D-style OR-composite with a missing-coded 'all missing' case", {
  rule <- list(
    rule = "any_of", inputs = list("a", "b"), equals = "1",
    na_values = list("-9"), na_value = "-9"
  )
  code <- compile_rule(rule, output = "out")
  out <- run_rule_code(code, data.frame(
    a = c("1", "-9", "-9", "0"), b = c("-9", "1", "-9", "0"), stringsAsFactors = FALSE
  ))
  expect_equal(out$out, c("1", "1", "-9", "0"))
})

test_that("case_when_generic: emitted code (snapshot)", {
  rule <- list(
    rule = "case_when_generic", output = "out",
    cases = list(list(when = "a == 1 & b == 1", value = "1"), list(when = "a == 1 | b == 1", value = "1")),
    `else` = "0"
  )
  expect_snapshot(cat(compile_rule(rule, output = "out", allowed_columns = c("a", "b"))))
})

test_that("case_when_generic: evaluates cases in order with a fallback else", {
  rule <- list(
    rule = "case_when_generic",
    cases = list(list(when = "a == 1", value = "yes"), list(when = "a == 0", value = "no")),
    `else` = "unknown"
  )
  code <- compile_rule(rule, output = "out", allowed_columns = "a")
  out <- run_rule_code(code, data.frame(a = c(1, 0, 2)))
  expect_equal(out$out, c("yes", "no", "unknown"))
})

test_that("case_when_generic: a malformed condition (unknown column) is rejected, not compiled", {
  rule <- list(rule = "case_when_generic", cases = list(list(when = "z == 1", value = "1")))
  expect_error(compile_rule(rule, output = "out", allowed_columns = "a"), "unknown column 'z'")
})

test_that("case_when_generic: a malformed condition (disallowed function call) is rejected, not compiled", {
  rule <- list(rule = "case_when_generic", cases = list(list(when = "system('x') == 1", value = "1")))
  expect_error(compile_rule(rule, output = "out", allowed_columns = "a"), "disallowed function call")
})

# ---- flag_with_exclusion_list ---------------------------------------------------

skin_cancer_rule <- function() {
  list(
    rule = "flag_with_exclusion_list",
    yes_no_input = "PHXB6F_derive_CA_E4", qualifier_input = "PHXB6G_derive_CA_E4",
    exclusion_list = list("BASAL CELL FACE", "SKIN OF FACE", "SKIN CANCER")
  )
}

test_that("flag_with_exclusion_list: emitted code (snapshot), including the qualifier frequency table", {
  expect_snapshot(cat(compile_rule(skin_cancer_rule(), output = "CA_E4")))
})

test_that("flag_with_exclusion_list: N -> 0, U -> -9, excluded qualifier -> 0, other qualifier -> 1", {
  code <- compile_rule(skin_cancer_rule(), output = "CA_E4")
  df <- data.frame(
    PHXB6F_derive_CA_E4 = c("N", "U", "Y", "Y", NA),
    PHXB6G_derive_CA_E4 = c(NA, NA, "BASAL CELL FACE", "MELANOMA", NA),
    stringsAsFactors = FALSE
  )
  out <- run_rule_code(code, df)
  expect_equal(out$CA_E4, c("0", "-9", "0", "1", "-9"))
})

test_that("flag_with_exclusion_list: the generated code always emits the qualifier frequency table", {
  code <- compile_rule(skin_cancer_rule(), output = "CA_E4")
  expect_match(code, "table\\(df\\$PHXB6G_derive_CA_E4", fixed = FALSE)
})

# ---- conditional_value ----------------------------------------------------------

fg_rule <- function(condition_value) {
  list(
    rule = "conditional_value", value_from = "GLU_E4", type = "continuous",
    conditions = list(sprintf("Fast_E4 == %d", condition_value)),
    exclude_if = list(
      "T2D_self_report_E4 == 1", "T2D_physician_diagnosis_E4 == 1",
      "T2D_treatment_E4 == 1", "Reported_T2D_E4 == 1"
    )
  )
}

test_that("conditional_value: emitted code (snapshot)", {
  expect_snapshot(cat(compile_rule(fg_rule(1), output = "FG_E4", allowed_columns = c(
    "GLU_E4", "Fast_E4", "T2D_self_report_E4", "T2D_physician_diagnosis_E4", "T2D_treatment_E4", "Reported_T2D_E4"
  ))))
})

test_that("conditional_value: FG_EX conditional-NA logic including the T2D-indicator override", {
  code <- compile_rule(fg_rule(1), output = "FG_E4")
  df <- data.frame(
    GLU_E4 = c(100, 100, NA, 100),
    Fast_E4 = c(1, 0, 1, 1),
    T2D_self_report_E4 = c(0, 0, 0, 1),
    T2D_physician_diagnosis_E4 = c(0, 0, 0, 0),
    T2D_treatment_E4 = c(0, 0, 0, 0),
    Reported_T2D_E4 = c(0, 0, 0, 0)
  )
  out <- run_rule_code(code, df)
  # row 1: fasting + no T2D indicator -> passes through
  # row 2: not fasting -> NA
  # row 3: missing glucose -> NA
  # row 4: fasting, but T2D_self_report is positive -> NA (the override)
  expect_equal(out$FG_E4, c(100, NA, NA, NA))
})

test_that("conditional_value: RNDGL_EX is FG_EX's complement (Fast_EX == 0)", {
  code <- compile_rule(fg_rule(0), output = "RNDGL_E4")
  df <- data.frame(
    GLU_E4 = c(100, 100),
    Fast_E4 = c(0, 1),
    T2D_self_report_E4 = c(0, 0), T2D_physician_diagnosis_E4 = c(0, 0),
    T2D_treatment_E4 = c(0, 0), Reported_T2D_E4 = c(0, 0)
  )
  out <- run_rule_code(code, df)
  expect_equal(out$RNDGL_E4, c(100, NA))
})

test_that("conditional_value: an empty 'conditions' list means only exclude_if applies", {
  rule <- list(rule = "conditional_value", value_from = "x", type = "continuous", conditions = list(), exclude_if = list("y == 1"))
  code <- compile_rule(rule, output = "x")
  out <- run_rule_code(code, data.frame(x = c(1, 2), y = c(0, 1)))
  expect_equal(out$x, c(1, NA))
})

test_that("conditional_value: a malformed condition (unknown column) is rejected, not compiled", {
  rule <- list(rule = "conditional_value", value_from = "x", conditions = list("z == 1"))
  expect_error(compile_rule(rule, output = "x", allowed_columns = "x"), "unknown column 'z'")
})

# ---- threshold_flag ------------------------------------------------------------

test_that("threshold_flag: emitted code (snapshot)", {
  rule <- list(rule = "threshold_flag", input = "Age_E4", operator = "<", threshold = 25)
  expect_snapshot(cat(compile_rule(rule, output = "AGE_lt_25_E4")))
})

test_that("threshold_flag: AGE_lt_25-style rule", {
  rule <- list(rule = "threshold_flag", input = "Age_E4", operator = "<", threshold = 25)
  code <- compile_rule(rule, output = "AGE_lt_25_E4")
  out <- run_rule_code(code, data.frame(Age_E4 = c(10, 30, 25)))
  expect_equal(out$AGE_lt_25_E4, c("1", "0", "0"))
})

# ---- prior_exam_composite -------------------------------------------------------

test_that("prior_exam_composite: emitted code (snapshot)", {
  rule <- list(rule = "prior_exam_composite", inputs = list("Diabetes_status_E1", "Diabetes_status_E3"))
  expect_snapshot(cat(compile_rule(rule, output = "Prior_exam_diabetes_diagnosis")))
})

test_that("prior_exam_composite: both T -> NA; either = 1 -> 1; else 0 (matches the legacy notebook)", {
  rule <- list(rule = "prior_exam_composite", inputs = list("a", "b"))
  code <- compile_rule(rule, output = "out")
  df <- data.frame(
    a = c("T", "T", "1", NA, "0", NA),
    b = c("T", "1", "0", NA, "0", "T"),
    stringsAsFactors = FALSE
  )
  out <- run_rule_code(code, df)
  expect_equal(out$out, c(NA, "1", "1", NA, "0", "0"))
})

# ---- constant / not_available_fill -----------------------------------------------

test_that("constant: emitted code (snapshot) and execution", {
  rule <- list(rule = "constant", value = "ARIC")
  code <- compile_rule(rule, output = "Cohort")
  expect_snapshot(cat(code))
  out <- run_rule_code(code, data.frame(id = 1:3))
  expect_equal(out$Cohort, rep("ARIC", 3))
})

test_that("not_available_fill: emitted code (snapshot) and execution for categorical and continuous", {
  cat_rule <- list(rule = "not_available_fill", type = "categorical", missing_code = "-9")
  cont_rule <- list(rule = "not_available_fill", type = "continuous")
  expect_snapshot(cat(compile_rule(cat_rule, output = "T2D_physician_diagnosis_E4")))

  cat_out <- run_rule_code(compile_rule(cat_rule, output = "x"), data.frame(id = 1:2))
  expect_equal(cat_out$x, rep("-9", 2))

  cont_out <- run_rule_code(compile_rule(cont_rule, output = "x"), data.frame(id = 1:2))
  expect_true(all(is.na(cont_out$x)))
  expect_type(cont_out$x, "double")
})

# ---- compile_rule_entry (chained steps) ------------------------------------------

test_that("compile_rule_entry chains multiple steps for one output (e.g. insulin: convert then blank)", {
  entry <- list(
    list(rule = "unit_convert", input = "INS_E4", output = "INS_E4", factor = 6.945),
    list(rule = "conditional_value", value_from = "INS_E4", output = "INS_E4", type = "continuous", conditions = list("Fast_E4 == 1"))
  )
  code <- compile_rule_entry(entry, output = "INS_E4")
  out <- run_rule_code(code, data.frame(INS_E4 = c(10, 10), Fast_E4 = c(1, 0)))
  expect_equal(out$INS_E4, c(69.45, NA))
})

# ---- dispatcher error handling ----------------------------------------------------

test_that("an unknown rule type is rejected with the rule-type vocabulary", {
  expect_error(compile_rule(list(rule = "made_up_rule"), output = "x"), "unknown rule type 'made_up_rule'")
})

test_that("a rule field spliced as a bare identifier is validated (no code injection via input/output)", {
  rule <- list(rule = "map_values", input = "x); system('rm -rf /'); (", mapping = list(N = "0"))
  expect_error(compile_rule(rule, output = "x"), "not a syntactically valid R column name")
})
