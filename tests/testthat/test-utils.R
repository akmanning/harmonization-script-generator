test_that("parse_phs_accession splits phs/version/participant-set", {
  full <- parse_phs_accession("phs000280.v9.p3")
  expect_equal(full$phs, "phs000280")
  expect_equal(full$v, "v9")
  expect_equal(full$p, "p3")

  bare <- parse_phs_accession("phs000280")
  expect_equal(bare$phs, "phs000280")
  expect_true(is.na(bare$v))
  expect_true(is.na(bare$p))

  vonly <- parse_phs_accession("phs000280.v9")
  expect_equal(vonly$v, "v9")
  expect_true(is.na(vonly$p))
})

test_that("parse_phs_accession rejects malformed input", {
  expect_error(parse_phs_accession("not-a-phs-id"), "Not a valid phs accession")
})

test_that("expand_path_template fills placeholders", {
  out <- expand_path_template(
    "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/{phs}/{phs}.{v}.{p}/pheno_variable_summaries/",
    list(phs = "phs000280", v = "v9", p = "p3")
  )
  expect_equal(out, "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/phs000280/phs000280.v9.p3/pheno_variable_summaries/")
})

test_that("expand_path_template errors clearly when a placeholder is missing", {
  expect_error(
    expand_path_template("{bucket}/{phs}.{cN}/file.txt.gz", list(bucket = "gs://x")),
    "missing values for: phs, cN"
  )
})

test_that("ncbi_url_for_accession pre-fills from a full accession", {
  expect_equal(
    ncbi_url_for_accession("phs000280.v9.p3"),
    "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/phs000280/phs000280.v9.p3/pheno_variable_summaries/"
  )
  expect_error(ncbi_url_for_accession("phs000280"), "needs a full phs.vN.pN accession")
})

test_that("build_search_text lowercases and concatenates, dropping NAs/blanks", {
  txt <- build_search_text("ANTA07A", "Waist girth", "ANTA", c("Computer", NA, ""))
  expect_equal(txt, "anta07a waist girth anta computer")
})

test_that("app_data_dir and catalog_db_path honor HSGEN_APP_DATA", {
  with_temp_catalog({
    expect_equal(app_data_dir(), Sys.getenv("HSGEN_APP_DATA"))
    expect_true(dir.exists(app_data_dir()))
    expect_equal(dirname(catalog_db_path()), app_data_dir())
  })
})
