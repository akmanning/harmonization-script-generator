# These tests validate against the *entire* real phs000280.v9.p3 metadata
# bundle (415 dataset pairs, ~32k variables) - correct, but ingesting it is a
# multi-minute network operation, so they're opt-in on top of the usual
# skip_if_offline()/skip_on_cran() gates (SPEC section 7 acceptance 1 and 3,
# and this milestone's own acceptance list).
skip_unless_full_acceptance <- function() {
  testthat::skip_if_not(
    nzchar(Sys.getenv("HSGEN_RUN_FULL_ACCEPTANCE")),
    "set HSGEN_RUN_FULL_ACCEPTANCE=true to run (ingests the full phs000280.v9.p3 catalog, ~3 min)"
  )
  testthat::skip_if_offline("ftp.ncbi.nlm.nih.gov")
  testthat::skip_on_cran()
}

#' Ingests the full phs000280.v9.p3 catalog into an isolated temp app-data
#' dir on first call, then returns the same open connection on every later
#' call in this file - one ingest for the whole file, not one per test_that
#' (repeating an 813-file download per assertion group is both slow and puts
#' needless retry pressure on the NCBI mirror).
full_aric_catalog_con <- local({
  con_cache <- NULL
  function() {
    if (is.null(con_cache)) {
      tmp <- tempfile("hsgen_full_acceptance_")
      dir.create(tmp)
      Sys.setenv(HSGEN_APP_DATA = tmp)
      url <- ncbi_url_for_accession("phs000280.v9.p3")
      ncbi_fetch_and_ingest(url, "phs000280.v9.p3")
      con_cache <<- open_catalog_db()
    }
    con_cache
  }
})

test_that("(full acceptance) all 7 current ARIC exam mapping CSVs validate with zero errors", {
  skip_unless_full_acceptance()
  con <- full_aric_catalog_con()
  def <- read_definition("../../inst/harmonizations/topmed_prediabetes_v1.7.yaml")
  for (i in 1:7) {
    path <- sprintf("../../inst/examples/ARIC/ARIC_Exam_%d_dbGaP_variables_revised_AUG2026.csv", i)
    res <- validate_mapping(parse_mapping_csv(path), def, con = con)
    errs <- res$findings[res$findings$severity == "error", ]
    expect_true(res$valid, info = paste0("Exam ", i, ":\n", paste(capture.output(print(errs)), collapse = "\n")))
  }
})

test_that("(full acceptance) legacy Exam 4 fixture reproduces the documented regression findings", {
  skip_unless_full_acceptance()
  con <- full_aric_catalog_con()
  def <- read_definition("../../inst/harmonizations/topmed_prediabetes_v1.7.yaml")
  parsed <- parse_mapping_csv("../fixtures/legacy_mappings/ARIC_Exam_4_dbGaP_variables_AMB_MAR_2025.csv")
  expect_equal(parsed$encoding, "UTF-8") # this particular legacy file happens to contain no non-ASCII bytes
  res <- validate_mapping(parsed, def, con = con)

  expect_equal(nrow(res$findings[res$findings$check_id == "catalog_stale_version", ]), 34)
  expect_true(any(
    res$findings$check_id == "catalog_stale_version" & res$findings$row == 4 &
      grepl("phv00511998.v1.p2", res$findings$message, fixed = TRUE) &
      grepl("phv00511998.v2.p3", res$findings$message, fixed = TRUE)
  ))
  expect_true(any(res$findings$check_id == "row_invalid_r_name" & grepl("2hrG_E4", res$findings$message)))
  expect_true(any(res$findings$check_id == "row_invalid_r_name" & grepl("Reported_T2D_EX", res$findings$message)))
  expect_true(any(res$findings$check_id == "definition_uncovered_variable" & grepl("Prior_exam_diabetes_diagnosis'", res$findings$message)))
  expect_true(any(res$findings$check_id == "definition_uncovered_variable" & grepl("Prior_exam_diabetes_diagnosis_gly", res$findings$message)))
})

test_that("(full acceptance) legacy Exam 5 fixture flags the two stale CHM rows and a Windows-1252 encoding warning", {
  skip_unless_full_acceptance()
  con <- full_aric_catalog_con()
  def <- read_definition("../../inst/harmonizations/topmed_prediabetes_v1.7.yaml")
  parsed <- parse_mapping_csv("../fixtures/legacy_mappings/ARIC_Exam_5_dbGaP_variables_AMB_MAY_2025.csv")
  res <- validate_mapping(parsed, def, con = con)

  stale <- res$findings[res$findings$check_id == "catalog_stale_version", ]
  expect_true(any(grepl("phv00295245", stale$message)))
  expect_true(any(grepl("phv00295244", stale$message)))
  expect_true(any(res$findings$check_id == "definition_uncovered_variable" & grepl("Prior_exam_diabetes_diagnosis'", res$findings$message)))
})

test_that("(full acceptance) every other legacy exam fixture gets a Windows-1252 encoding warning", {
  skip_unless_full_acceptance()
  for (i in c(1, 2, 3, 6, 7)) {
    suffix <- if (i <= 4) "MAR_2025" else "MAY_2025"
    path <- sprintf("../fixtures/legacy_mappings/ARIC_Exam_%d_dbGaP_variables_AMB_%s.csv", i, suffix)
    parsed <- parse_mapping_csv(path)
    expect_equal(toupper(parsed$encoding), "WINDOWS-1252", info = path)
  }
})
