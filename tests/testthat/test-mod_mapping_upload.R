# Mapping upload & validation module (mod_mapping_upload.R): gating on a
# missing definition, upload -> parse -> validate against the ministudy
# catalog, structured findings, and severity accounting.

library(shiny)

test_that("uploads are refused (state untouched) until a definition is loaded", {
  with_temp_catalog({
    state <- app_state()
    testServer(mod_mapping_upload_server, args = list(state = state), {
      session$setInputs(files = file_input_value(aric_e4_csv()))
      expect_equal(length(state$mappings()), 0)
    })
  })
})

test_that("the E4 mapping validates with zero errors against the ministudy catalog", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$definition(v17_definition())
    testServer(mod_mapping_upload_server, args = list(state = state), {
      # stage under a shinyupload-style datapath; the module must key off name
      datapath <- file.path(tempdir(), "0.csv")
      file.copy(aric_e4_csv(), datapath, overwrite = TRUE)
      session$setInputs(files = file_input_value(datapath, names = basename(aric_e4_csv())))

      mappings <- state$mappings()
      expect_equal(names(mappings), "4")
      expect_true(mappings[["4"]]$validation$valid)

      findings <- all_findings()
      counts <- summarize_findings(findings)
      expect_equal(counts[["error"]], 0L)

      # the staged working copy is the source of truth for generation
      expect_true(file.exists(mappings[["4"]]$path))
      expect_equal(basename(mappings[["4"]]$path), basename(aric_e4_csv()))
    })
  })
})

test_that("a filename without an exam number is rejected without clobbering state", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$definition(v17_definition())
    testServer(mod_mapping_upload_server, args = list(state = state), {
      datapath <- file.path(tempdir(), "1.csv")
      file.copy(aric_e4_csv(), datapath, overwrite = TRUE)
      session$setInputs(files = file_input_value(datapath, names = "mapping_no_exam.csv"))
      expect_equal(length(state$mappings()), 0)
    })
  })
})

test_that("validation errors are detected and gate state_has_validation_errors", {
  with_temp_catalog({
    # empty catalog: every accession in the mapping is now an existence error
    state <- app_state()
    state$definition(v17_definition())
    has_errors <- NULL
    testServer(mod_mapping_upload_server, args = list(state = state), {
      datapath <- file.path(tempdir(), "2.csv")
      file.copy(aric_e4_csv(), datapath, overwrite = TRUE)
      session$setInputs(files = file_input_value(datapath, names = basename(aric_e4_csv())))
      expect_false(state$mappings()[["4"]]$validation$valid)
      expect_gt(summarize_findings(all_findings())[["error"]], 0L)
    })
    expect_true(isolate(state_has_validation_errors(state)()))
  })
})
