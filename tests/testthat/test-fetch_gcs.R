# The GCS fetch path is exercised for real on Terra against a workspace
# bucket (spec acceptance 0b); it cannot be tested live here (no Terra
# workspace in this environment), so `gsutil` invocations are mocked.

test_that("gsutil_available reflects whether gsutil is on PATH", {
  expect_type(gsutil_available(), "logical")
})

test_that("run_gsutil errors clearly when gsutil is not on PATH", {
  testthat::local_mocked_bindings(gsutil_available = function() FALSE)
  expect_error(gcs_list_files("gs://fake-bucket/dbgap", "phs000280"), "gsutil is not on PATH")
})

test_that("gcs_list_files searches consent-group subfolders for both file types and degrades gracefully on error", {
  seen_args <- list()
  testthat::local_mocked_bindings(
    run_gsutil = function(args) {
      seen_args[[length(seen_args) + 1]] <<- args
      if (grepl("data_dict", args[2])) {
        c(
          "gs://fake-bucket/dbgap/phs000280.v9.p3.c1/phs000280.v9.pht000001.v1.X.data_dict.xml",
          "gs://fake-bucket/dbgap/phs000280.v9.p3.c2/phs000280.v9.pht000001.v1.X.data_dict.xml"
        )
      } else {
        stop("CommandException: One or more URLs matched no objects.")
      }
    }
  )
  files <- gcs_list_files("gs://fake-bucket/dbgap/", "phs000280")
  expect_length(files, 2)
  expect_true(all(grepl("data_dict", files)))
  expect_match(seen_args[[1]][2], "gs://fake-bucket/dbgap/\\*\\*/\\*phs000280\\*data_dict\\.xml")
  expect_match(seen_args[[2]][2], "gs://fake-bucket/dbgap/\\*\\*/\\*var_report\\.xml")
})

test_that("gcs_list_files keeps substudy var_reports that pair with the study's dicts and drops foreign ones", {
  d <- "gs://fake-bucket/dbgap/phs000280.v8.p2.c1/"
  testthat::local_mocked_bindings(
    run_gsutil = function(args) {
      if (grepl("data_dict", args[2])) {
        paste0(d, "phs000280.v8.pht000114.v4.GENEVA_ARIC_Subject_Phenotypes.data_dict.xml")
      } else {
        c(
          paste0(d, "phs000090.v8.pht000114.v4.p2.GENEVA_ARIC_Subject_Phenotypes.var_report.xml"),
          paste0(d, "phs000090.v8.pht009999.v1.p2.GENEVA_Other.var_report.xml")
        )
      }
    }
  )
  files <- gcs_list_files("gs://fake-bucket/dbgap/", "phs000280")
  expect_length(files, 2)
  expect_true(any(grepl("pht000114\\.v4\\.p2.*var_report", files)))
  expect_false(any(grepl("pht009999", files)))
})

test_that("gcs_fetch_and_ingest copies matched objects then ingests them", {
  copy_calls <- list()
  testthat::local_mocked_bindings(
    gcs_list_files = function(bucket_prefix, phs) {
      c(
        file.path(fixture_dir(), "phs000280.v9.pht004032.v4.ANTA.data_dict.xml"),
        file.path(fixture_dir(), "phs000280.v9.pht004032.v4.p3.ANTA.var_report.xml")
      )
    },
    run_gsutil = function(args) {
      copy_calls[[length(copy_calls) + 1]] <<- args
      # simulate `gsutil -m cp` by actually copying, so ingest_study has files to read
      dest <- args[length(args)]
      srcs <- args[3:(length(args) - 1)]
      file.copy(srcs, dest)
      character(0)
    }
  )

  with_temp_catalog({
    dest <- tempfile("gcs_dl_")
    summary_ <- gcs_fetch_and_ingest("gs://fake-bucket/dbgap/", "phs000280.v9.p3", dest_dir = dest)
    expect_equal(summary_$datasets_found, 1)
    expect_equal(summary_$files_downloaded, 2)

    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    studies <- DBI::dbGetQuery(con, "SELECT source FROM studies")
    expect_equal(studies$source, "gcs")
  })
})

test_that("gcs_fetch_and_ingest errors clearly when nothing matches", {
  testthat::local_mocked_bindings(gcs_list_files = function(bucket_prefix, phs) character(0))
  expect_error(
    gcs_fetch_and_ingest("gs://fake-bucket/dbgap/", "phs000280.v9.p3"),
    "No \\*\\.data_dict\\.xml"
  )
})
