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
  dicts <- files[grepl("\\.data_dict\\.xml$", files)]
  reports <- files[grepl("\\.var_report\\.xml$", files)]
  expect_true(all(startsWith(dicts, "phs000280.v9.")))
  expect_gte(length(dicts), 400)
  # every dictionary has a report, including datasets whose report lives under
  # a substudy accession (GENEVA/PAGE/ESP/... phs prefix)
  expect_gte(length(reports), length(dicts))
  expect_true(any(grepl("^phs000090\\.", reports)))
})

test_that("(live) NCBI listing pairs substudy var_reports for phs000280.v8.p2", {
  testthat::skip_if_offline("ftp.ncbi.nlm.nih.gov")
  skip_on_cran()

  files <- ncbi_list_files(ncbi_url_for_accession("phs000280.v8.p2"), "phs000280.v8.p2")
  key <- function(x) sub(".*?(pht[0-9]+\\.v[0-9]+).*", "\\1", x, perl = TRUE)
  dicts <- files[grepl("\\.data_dict\\.xml$", files)]
  reports <- files[grepl("\\.var_report\\.xml$", files)]
  expect_gte(length(dicts), 368)
  expect_setequal(key(reports), key(dicts))
  expect_true(any(grepl("^phs000223\\.", reports)))
})

test_that("select_study_metadata_files keeps substudy var_reports that pair with the study's dicts", {
  files <- c(
    "phs000280.v8.pht001440.v6.ARIC_Subject.data_dict.xml",
    "phs000280.v8.pht001440.v6.p2.ARIC_Subject.var_report.xml",
    "phs000280.v8.pht000114.v4.GENEVA_ARIC_Subject_Phenotypes.data_dict.xml",
    "phs000090.v8.pht000114.v4.p2.GENEVA_ARIC_Subject_Phenotypes.var_report.xml",
    # a foreign dataset the study does not define: must stay excluded
    "phs000090.v8.pht009999.v1.p2.GENEVA_Other.var_report.xml",
    "phs000090.v8.pht009999.v1.GENEVA_Other.data_dict.xml",
    # same dataset id but a different version is a different dataset
    "phs000668.v6.pht001440.v7.p2.Other_Version.var_report.xml",
    "datadict_v2.xsl"
  )
  out <- select_study_metadata_files(files, "phs000280", "v8")
  expect_setequal(out, files[1:4])
  # version-agnostic (GCS) matching works the same way
  expect_setequal(select_study_metadata_files(files, "phs000280"), files[1:4])
  # full paths are returned as given
  paths <- paste0("gs://b/dbgap/phs000280.v8.p2.c1/", files)
  expect_setequal(select_study_metadata_files(paths, "phs000280"), paths[1:4])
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

test_that("parse_ncbi_dataset_descriptions reads PHT and descriptions from HTML", {
  html <- paste(
    "<table>",
    "<tr><th>Dataset accession</th><th>Dataset name</th><th>Description</th></tr>",
    "<tr><td>pht004032.v4</td><td>ANTA</td><td>Anthropometry measures</td></tr>",
    "<tr><td>pht004063.v4</td><td>DERIVE13</td><td>Cohort visit derived variables, Visit 1</td></tr>",
    "</table>",
    sep = "\n"
  )
  parsed <- parse_ncbi_dataset_descriptions(html)
  expect_equal(parsed$accession, c("pht004032.v4", "pht004063.v4"))
  expect_equal(parsed$name, c("ANTA", "DERIVE13"))
  expect_equal(parsed$description, c("Anthropometry measures", "Cohort visit derived variables, Visit 1"))
})
