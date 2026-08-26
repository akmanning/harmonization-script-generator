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

# ---- category slices (milestone 10, D14/D15) --------------------------

upload_composed_definition <- function() {
  categories_dir <- system.file("harmonizations", "categories", package = "hsgen")
  compose_definitions(
    list(
      file.path(categories_dir, "variable_category_Demographic_variables.yaml"),
      file.path(categories_dir, "variable_category_Glycemic_variables.yaml")
    ),
    name = "Upload_Test_Study", version = "1"
  )
}

write_upload_slice <- function(filename, ...) {
  path <- file.path(tempdir(), filename)
  readr::write_csv(do.call(rbind, list(...)), path, na = "")
  path
}

test_that("two category files for one exam compose into a single study mapping", {
  with_temp_catalog({
    state <- app_state()
    state$definition(upload_composed_definition())
    state$config(aric_config())
    testServer(mod_mapping_upload_server, args = list(state = state), {
      demo <- write_upload_slice(
        "ministudy_exam4_Demographic_variables.csv",
        mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                    source_type = "not_available"),
        mapping_row(final_variable_name = "Age_E4", final_data_type = "continuous",
                    source_type = "not_available")
      )
      gly <- write_upload_slice(
        "ministudy_exam4_Glycemic_variables.csv",
        mapping_row(final_variable_name = "HbA1c_E4", final_data_type = "continuous",
                    source_type = "not_available")
      )
      session$setInputs(files = file_input_value(c(demo, gly)))

      mappings <- state$mappings()
      expect_equal(names(mappings), "4")
      m <- mappings[["4"]]
      expect_setequal(names(m$slices), c("Demographic_variables", "Glycemic_variables"))
      # composed frame: 5 auto core rows (D15) + 2 + 1 slice rows
      expect_equal(nrow(m$parsed$data), 8)
      expect_true(all(c("Cohort", "dbGaP_Subject_ID", "Sex", "HbA1c_E4") %in%
                        m$parsed$data$final_variable_name))
      expect_equal(basename(m$path), "composed_exam4.csv")
      # uploading a second file for the same exam did not clobber the first
      expect_equal(nrow(m$slices$Demographic_variables$parsed$data), 2)
    })
  })
})

test_that("a file claiming the core dbGAP_variables category is rejected (D15)", {
  with_temp_catalog({
    state <- app_state()
    state$definition(upload_composed_definition())
    testServer(mod_mapping_upload_server, args = list(state = state), {
      core <- write_upload_slice(
        "ministudy_exam4_dbGAP_variables.csv",
        mapping_row(final_variable_name = "Cohort", final_data_type = "string",
                    source_type = "constant")
      )
      session$setInputs(files = file_input_value(core))
      expect_equal(length(state$mappings()), 0)
    })
  })
})

test_that("the template category picker lists the definition's categories minus the core (D15)", {
  with_temp_catalog({
    state <- app_state()
    state$definition(upload_composed_definition())
    testServer(mod_mapping_upload_server, args = list(state = state), {
      html <- paste(as.character(output$template_category_ui$html), collapse = "\n")
      expect_match(html, "Demographic_variables")
      expect_match(html, "Glycemic_variables")
      expect_no_match(html, CORE_CATEGORY_NAME)
    })
  })
})
