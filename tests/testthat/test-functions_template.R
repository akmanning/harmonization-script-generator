# Unit tests for the generated scripts' shared runtime helpers
# (inst/templates/functions.R), sourced and tested directly (SPEC section 4:
# the notebook pasted bind_rows_with_coercion nine times, twice truncated;
# the generator ships one tested copy instead).

test_that("bind_rows_with_coercion binds identically-typed frames unchanged", {
  env <- functions_env()
  a <- dplyr::tibble(SUBJECT_ID = c("1", "2"), X = c(1.5, 2.5))
  b <- dplyr::tibble(SUBJECT_ID = c("3", "4"), X = c(3.5, 4.5))
  out <- env$bind_rows_with_coercion(list(a, b))
  expect_equal(nrow(out), 4)
  expect_type(out$X, "double")
})

test_that("bind_rows_with_coercion coerces type-mismatched columns to character", {
  env <- functions_env()
  a <- dplyr::tibble(SUBJECT_ID = c("1", "2"), FAST = c(0, 1))       # numeric in c1
  b <- dplyr::tibble(SUBJECT_ID = c("3", "4"), FAST = c("1", "T"))   # character in c2
  out <- env$bind_rows_with_coercion(list(a, b))
  expect_type(out$FAST, "character")
  expect_equal(out$FAST, c("0", "1", "1", "T"))
})

test_that("bind_rows_with_coercion fills columns missing from one frame with NA of the right type", {
  env <- functions_env()
  a <- dplyr::tibble(SUBJECT_ID = c("1", "2"), ONLY_A = c(10L, 20L))
  b <- dplyr::tibble(SUBJECT_ID = c("3", "4"))
  out <- env$bind_rows_with_coercion(list(a, b))
  expect_equal(out$ONLY_A, c(10L, 20L, NA_integer_, NA_integer_))
  expect_type(out$ONLY_A, "integer")
})

test_that("bind_rows_with_coercion rejects an empty list", {
  env <- functions_env()
  expect_error(env$bind_rows_with_coercion(list()), "empty")
})

test_that("acquire_file local mode resolves existing files and fails loudly otherwise", {
  env <- functions_env()
  root <- tempfile("fixture_root_")
  dir.create(file.path(root, "sub"), recursive = TRUE)
  writeLines("x", file.path(root, "sub", "a.txt"))

  expect_equal(
    env$acquire_file("sub/a.txt", "local", root),
    file.path(root, "sub", "a.txt")
  )
  expect_error(env$acquire_file("sub/missing.txt", "local", root), "not found")
  expect_error(env$acquire_file("sub/a.txt", "ftp", root), "data_mode")
})

test_that("deliver_output local mode copies into {root}/{subdir}", {
  env <- functions_env()
  src <- tempfile(fileext = ".csv")
  writeLines("a,b", src)
  root <- tempfile("out_root_")
  env$deliver_output(src, root, "raw_data", "local")
  expect_true(file.exists(file.path(root, "raw_data", basename(src))))
  expect_error(env$deliver_output(tempfile(), root, "raw_data", "local"), "does not exist")
})

test_that("read_dbgap_tsv skips '#' header lines", {
  env <- functions_env()
  path <- tempfile(fileext = ".txt")
  writeLines(c("# Study accession: phs000000.v1.p1", "#", "SUBJECT_ID\tX", "1\t5", "2\t6"), path)
  df <- env$read_dbgap_tsv(path)
  expect_equal(colnames(df), c("SUBJECT_ID", "X"))
  expect_equal(nrow(df), 2)
})

test_that("assert_varnames_present passes when present and reports every missing VARNAME", {
  env <- functions_env()
  df <- data.frame(SUBJECT_ID = 1, FAST0841 = 1)
  expect_true(env$assert_varnames_present(df, c("SUBJECT_ID", "FAST0841"), dataset = "d"))
  expect_error(
    env$assert_varnames_present(df, c("SUBJECT_ID", "NOPE1", "NOPE2"), dataset = "pht000001.v1 (D)"),
    "NOPE1, NOPE2"
  )
})

test_that("missingness_table and check_duplicate_ids report correctly", {
  env <- functions_env()
  df <- data.frame(id = c("a", "b", "b"), x = c(1, NA, NA))
  mt <- env$missingness_table(df)
  expect_equal(mt$n_missing[mt$column == "x"], 2L)
  expect_equal(mt$pct_missing[mt$column == "x"], 66.67)
  expect_warning(env$check_duplicate_ids(df, "id"), "duplicated id")
  expect_message(env$check_duplicate_ids(df[1:2, ], "id"), "No duplicated")
})

test_that("expand_file_pattern expands, sanitizes, appends extension, and fails on leftovers", {
  env <- functions_env()
  out <- env$expand_file_pattern(
    "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}",
    c(COHORT = "ARIC", PHASE = "N/A", EXAM = "E4", ANALYST = "AMB",
      DATE = "AUG2026", LABEL = "Prediabetes")
  )
  # "N/A" must not introduce a path separator
  expect_equal(out, "ARIC_N-A_E4_AMB_AUG2026_Prediabetes.csv")
  expect_equal(
    env$expand_file_pattern("{A}.tsv", c(A = "x")),
    "x.tsv"
  )
  expect_error(env$expand_file_pattern("{A}_{B}", c(A = "x")), "\\{B\\}")
})
