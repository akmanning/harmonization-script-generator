#' Evaluate generated rule code against a tibble bound to `df`
#'
#' @param code character scalar of generated R code (as returned by
#'   [compile_rule()]/[compile_rule_entry()])
#' @param df a data.frame/tibble to bind as `df` before evaluating
#' @return the resulting `df` after evaluation
run_rule_code <- function(code, df) {
  env <- new.env()
  env$df <- df
  eval(parse(text = code), envir = env)
  env$df
}

#' A small harmonization definition with just enough categorical coding for
#' rule-proposal-engine tests (Fast_EX-style binary, T2D_treatment_EX-style
#' 5-category)
proposal_test_definition <- function() {
  list(
    harmonization = list(
      name = "Test_Harmonization", version = "1.0", visit_placeholder = "_EX",
      missing_codes = list(categorical = "-9", continuous = NA)
    ),
    variables = list(
      list(
        name = "Fast_EX", type = "categorical", exam_specific = TRUE,
        coding = list(`0` = "No", `1` = "Yes")
      ),
      list(
        name = "T2D_treatment_EX", type = "categorical", exam_specific = TRUE,
        coding = list(
          `0` = "no treatment", `1` = "oral hypoglycemic agent (OHA)", `2` = "insulin",
          `3` = "OHA+insulin", `4` = "diabetes treatment, medication not specified"
        )
      ),
      list(name = "Age_EX", type = "continuous", exam_specific = TRUE)
    )
  )
}
