test_that("NCBI_URL_TEMPLATE matches the spec's documented template", {
  expect_equal(
    NCBI_URL_TEMPLATE,
    "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/{phs}/{phs}.{v}.{p}/pheno_variable_summaries/"
  )
})

test_that("(live) NCBI listing finds all phs000280.v9.p3 metadata files with no credentials (acceptance 0b)", {
  testthat::skip_if_offline("ftp.ncbi.nlm.nih.gov")
  skip_on_cran()

  url <- ncbi_url_for_accession("phs000280.v9.p3")
  files <- ncbi_list_files(url, "phs000280.v9.p3")

  # Real counts observed on phs000280.v9.p3 as of this writing; a moving target
  # (dbGaP releases can add datasets) is tolerated with a floor, not an exact
  # match, so the test doesn't rot the next time NCBI updates the study.
  expect_true(all(startsWith(files, "phs000280.v9.")))
  expect_gte(sum(grepl("\\.data_dict\\.xml$", files)), 400)
  expect_gte(sum(grepl("\\.var_report\\.xml$", files)), 380)
  # cross-study companion files must be excluded, not just phs000280 ones included
  expect_false(any(grepl("^phs000090", files)))
  expect_false(any(grepl("^phs000668", files)))
})

test_that("(live) fetching a real dataset end-to-end reproduces acceptance-0 values", {
  testthat::skip_if_offline("ftp.ncbi.nlm.nih.gov")
  skip_on_cran()

  with_temp_catalog({
    url <- ncbi_url_for_accession("phs000280.v9.p3")
    files <- ncbi_list_files(url, "phs000280.v9.p3")
    derive13_files <- files[grepl("pht004063\\.v4", files)]
    expect_length(derive13_files, 2)

    dest <- tempfile("ncbi_dl_")
    dir.create(dest)
    base_url <- url
    for (f in derive13_files) {
      utils::download.file(paste0(base_url, f), file.path(dest, f), quiet = TRUE, mode = "wb")
    }
    summary_ <- ingest_study(dest, "phs000280.v9.p3", source = "ncbi", staging_dir = dest)
    expect_equal(summary_$datasets_found, 1)

    bmi <- get_variable_detail(
      search_variables("BMI01")$phv_id[search_variables("BMI01")$var_name == "BMI01"]
    )
    expect_equal(bmi$variable$mean, 27.72)
  })
})

test_that("ncbi_list_files gives a clear error for an unreachable URL", {
  expect_error(
    ncbi_list_files("https://ftp.ncbi.nlm.nih.gov/dbgap/studies/does-not-exist-xyz/", "phs000000.v1.p1"),
    "Could not reach NCBI URL|404"
  )
})
