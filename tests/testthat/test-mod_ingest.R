# Study ingestion module (mod_ingest.R): the three acquisition paths, the
# completion summary, the study picker, and re-ingest. Network paths are
# exercised through mocked fetchers that record the exact calls constructed
# from the form inputs (SPEC 3.1; NCBI/GCS URL & command construction is
# unit-tested in test-fetch_ncbi.R / test-fetch_gcs.R).

library(shiny)

recording_fetchers <- function(calls_env) {
  list(
    gcs_list = function(bucket_prefix, phs) {
      calls_env$gcs_list <- list(bucket_prefix = bucket_prefix, phs = phs)
      c("gs://b/x.data_dict.xml", "gs://b/x.var_report.xml")
    },
    gcs = function(bucket_prefix, accession) {
      calls_env$gcs <- list(bucket_prefix = bucket_prefix, accession = accession)
      fake_ingest_summary()
    },
    ncbi_list = function(url, accession) {
      calls_env$ncbi_list <- list(url = url, accession = accession)
      c("a.data_dict.xml")
    },
    ncbi = function(url, accession, progress = NULL) {
      calls_env$ncbi <- list(url = url, accession = accession)
      if (!is.null(progress)) progress(1, 1, "a.data_dict.xml")
      fake_ingest_summary()
    },
    local = function(dir, accession) {
      calls_env$local <- list(dir = dir, accession = accession)
      fake_ingest_summary()
    }
  )
}

test_that("GCS buttons pass the bare phs id to list and the full accession to fetch", {
  with_temp_catalog({
    state <- app_state()
    calls <- new.env()
    testServer(mod_ingest_server, args = list(state = state, fetchers = recording_fetchers(calls)), {
      session$setInputs(gcs_bucket = "gs://fc-secure-abc/dbgap/", gcs_accession = "phs000280.v9.p3")
      session$setInputs(gcs_list = 1)
      expect_equal(calls$gcs_list, list(bucket_prefix = "gs://fc-secure-abc/dbgap/", phs = "phs000280"))
      expect_equal(output$gcs_count, "2 matching files found - confirm with Fetch & ingest.")

      session$setInputs(gcs_fetch = 1)
      expect_equal(calls$gcs$accession, "phs000280.v9.p3")
      expect_equal(state$active_study(), "phs000280.v9.p3")
      expect_equal(state$catalog_rev(), 1L)
      expect_equal(session$getReturned()$last_summary()$variables_indexed, 69L)
    })
  })
})

test_that("NCBI buttons pass the editable URL + accession through to the fetcher", {
  with_temp_catalog({
    state <- app_state()
    calls <- new.env()
    testServer(mod_ingest_server, args = list(state = state, fetchers = recording_fetchers(calls)), {
      url <- ncbi_url_for_accession("phs000280.v9.p3")
      session$setInputs(ncbi_accession = "phs000280.v9.p3", ncbi_url = url)
      session$setInputs(ncbi_list = 1)
      expect_equal(calls$ncbi_list, list(url = url, accession = "phs000280.v9.p3"))
      expect_equal(output$ncbi_count, "1 matching files found - confirm with Fetch & ingest.")

      # the URL field is editable: a hand-edited URL is what gets fetched
      edited <- sub("v9", "v8", url)
      session$setInputs(ncbi_url = edited)
      session$setInputs(ncbi_fetch = 1)
      expect_equal(calls$ncbi$url, edited)
      expect_equal(state$active_study(), "phs000280.v9.p3")
    })
  })
})

test_that("local-folder ingest of the ministudy populates the catalog, summary, and picker", {
  with_temp_catalog({
    state <- app_state()
    testServer(mod_ingest_server, args = list(state = state), {
      session$setInputs(local_dir = ministudy_dir(), local_accession = MINISTUDY_ACCESSION)
      session$setInputs(local_ingest = 1)

      summary <- session$getReturned()$last_summary()
      expect_equal(summary$datasets_found, 10L)
      expect_equal(summary$paired, 10L)
      expect_equal(summary$variables_indexed, 69L)
      expect_equal(state$active_study(), MINISTUDY_ACCESSION)
      expect_equal(state$catalog_rev(), 1L)

      studies <- session$getReturned()$studies()
      expect_equal(studies$accession, MINISTUDY_ACCESSION)
      expect_equal(normalizePath(studies$staging_dir), normalizePath(ministudy_dir()))
    })
  })
})

test_that("re-ingest replays the selected study from its recorded staging folder", {
  with_temp_catalog({
    state <- app_state()
    calls <- new.env()
    fetchers <- recording_fetchers(calls)
    fetchers$local <- function(dir, accession) {
      calls$local <- list(dir = dir, accession = accession)
      local_fetch_and_ingest(dir, accession)
    }
    testServer(mod_ingest_server, args = list(state = state, fetchers = fetchers), {
      session$setInputs(local_dir = ministudy_dir(), local_accession = MINISTUDY_ACCESSION)
      session$setInputs(local_ingest = 1)
      expect_equal(state$catalog_rev(), 1L)

      session$setInputs(study = MINISTUDY_ACCESSION)
      session$setInputs(reingest = 1)
      expect_equal(calls$local$accession, MINISTUDY_ACCESSION)
      expect_equal(normalizePath(calls$local$dir), normalizePath(ministudy_dir()))
      expect_equal(state$catalog_rev(), 2L) # idempotent re-ingest still bumps the revision
    })
  })
})

test_that("a failing fetcher surfaces as a notification, not a crash, and changes nothing", {
  with_temp_catalog({
    state <- app_state()
    fetchers <- recording_fetchers(new.env())
    fetchers$local <- function(dir, accession) stop("No such directory: nope")
    testServer(mod_ingest_server, args = list(state = state, fetchers = fetchers), {
      session$setInputs(local_dir = "nope", local_accession = MINISTUDY_ACCESSION)
      session$setInputs(local_ingest = 1)
      expect_null(session$getReturned()$last_summary())
      expect_equal(state$catalog_rev(), 0L)
      expect_null(state$active_study())
    })
  })
})
