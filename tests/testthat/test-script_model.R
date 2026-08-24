test_that("render_script_model emits YAML params and fenced chunks in order", {
  model <- script_model(
    kind = "extraction",
    title = "Test script",
    params = list(exam = "4", data_mode = "gsutil", dbgap_root = "gs://bucket/dbgap"),
    chunks = list(
      chunk_md("# Heading"),
      chunk_r("setup", "library(dplyr)", options = "message=FALSE"),
      chunk_r("work", "x <- 1")
    )
  )
  text <- render_script_model(model)
  expect_match(text, "title: \"Test script\"", fixed = TRUE)
  expect_match(text, "params:\n  exam: '4'\n  data_mode: gsutil", fixed = TRUE)
  expect_match(text, "```{r setup, message=FALSE}\nlibrary(dplyr)\n```", fixed = TRUE)
  # chunk order preserved: heading before setup before work
  expect_true(
    regexpr("# Heading", text, fixed = TRUE) <
      regexpr("{r setup", text, fixed = TRUE)
  )
  expect_true(
    regexpr("{r setup", text, fixed = TRUE) <
      regexpr("{r work", text, fixed = TRUE)
  )
})

test_that("render_script_model sanitizes and dedupes chunk labels", {
  model <- script_model(
    kind = "x", title = "t", params = list(a = 1),
    chunks = list(
      chunk_r("extract pht0001.v1.p3", "x <- 1"),
      chunk_r("extract pht0001.v1.p3", "y <- 2")
    )
  )
  text <- render_script_model(model)
  expect_match(text, "```{r extract-pht0001-v1-p3}", fixed = TRUE)
  expect_match(text, "```{r extract-pht0001-v1-p3-1}", fixed = TRUE)
})

test_that("render_template renders whisker templates without HTML-escaping code", {
  out <- render_template("blanking_rule.R.tmpl", list(
    when_expr = 'T1D_E4 == 1 & Sex != "x"',
    when_label = "T1D_E4 == 1",
    targets_label = "a, b",
    target_vector = '"a", "b"'
  ))
  expect_match(out, 'T1D_E4 == 1 & Sex != "x"', fixed = TRUE)
  expect_no_match(out, "&amp;", fixed = TRUE)
})
