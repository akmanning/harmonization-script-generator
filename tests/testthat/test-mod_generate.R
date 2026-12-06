# Generate module (mod_generate.R): the SPEC 3.7 guardrails (generation
# DISABLED while any validation error exists, or while config/definition/
# mappings are missing) and a real generation run against the ministudy.

library(shiny)

test_that("generation is blocked until config, definition, and mappings exist", {
  with_temp_catalog({
    state <- app_state()
    testServer(mod_generate_server, args = list(state = state), {
      expect_false(can_generate())
      expect_length(blockers(), 3)

      state$config(aric_config()); session$flushReact()
      expect_length(blockers(), 2)
      state$definition(v17_definition()); session$flushReact()
      expect_length(blockers(), 1)
      expect_match(blockers(), "no mapping CSVs uploaded")

      # clicking generate while blocked does nothing
      session$setInputs(out_dir = tempfile("gen_blocked_"), exams = character(0))
      session$setInputs(generate = 1)
      expect_null(last_result())
    })
  })
})

test_that("a mapping with validation errors keeps Generate disabled", {
  with_temp_catalog({
    state <- app_state()
    state$config(aric_config())
    state$definition(v17_definition())
    entry <- mapping_state_entry(validate = FALSE)
    entry$validation <- list(
      valid = FALSE,
      findings = hsgen:::new_finding("catalog_missing_accession", "error", "phv gone", exam = "4"),
      exam = "4"
    )
    state$mappings(list("4" = entry))
    testServer(mod_generate_server, args = list(state = state), {
      expect_false(can_generate())
      expect_match(blockers(), "validation errors", all = FALSE)

      # fixing the validation flips the gate with no other change
      fixed <- state$mappings()
      fixed[["4"]]$validation$valid <- TRUE
      state$mappings(fixed); session$flushReact()
      expect_true(can_generate())
    })
  })
})

test_that("generation writes both Rmds, dictionaries, functions.R, and README", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$config(aric_config())
    state$definition(v17_definition())
    state$rules(read_rules(system.file("examples", "ARIC", "rules.yaml", package = "hsgen")))
    state$mappings(list("4" = mapping_state_entry())) # real validation: zero errors
    testServer(mod_generate_server, args = list(state = state), {
      expect_true(can_generate())
      out_dir <- tempfile("gen_ok_")
      session$setInputs(exams = "4", out_dir = out_dir)
      session$setInputs(generate = 1)

      result <- last_result()
      expect_false(is.null(result))
      files <- basename(result$files)
      expect_true("ARIC_Exam4_extraction.Rmd" %in% files)
      expect_true("ARIC_Exam4_cleaning.Rmd" %in% files)
      expect_true("functions.R" %in% files)
      expect_true("README.md" %in% files)
      expect_true(all(file.exists(result$files)))
      expect_false(any(result$findings$severity == "error"))
    })
  })
})

# ---- trait data source (decision D16) ----------------------------------------

test_that("choosing PIC-SURE without usable settings blocks generation with the reasons", {
  with_temp_catalog({
    state <- app_state()
    config <- aric_config()
    config$picsure <- NULL # a config with no PIC-SURE block
    state$config(config)
    state$definition(v17_definition())
    state$mappings(list("4" = mapping_state_entry(validate = FALSE)))
    testServer(mod_generate_server, args = list(state = state), {
      session$setInputs(trait_source = "dbgap_files")
      expect_false(any(grepl("PIC-SURE", blockers())))

      session$setInputs(trait_source = "picsure")
      expect_true(any(grepl("PIC-SURE settings incomplete", blockers())))
      expect_false(can_generate())
    })
  })
})

test_that("the radio follows the config's method; generating with PIC-SURE writes its extraction script", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$config(aric_config())
    state$definition(v17_definition())
    state$rules(read_rules(system.file("examples", "ARIC", "rules.yaml", package = "hsgen")))
    state$mappings(list("4" = mapping_state_entry()))
    testServer(mod_generate_server, args = list(state = state), {
      out_dir <- tempfile("gen_picsure_")
      session$setInputs(exams = "4", out_dir = out_dir, trait_source = "picsure")
      expect_true(can_generate())
      session$setInputs(generate = 1)

      files <- basename(last_result()$files)
      expect_true(all(c("ARIC_Exam4_extraction_picsure.Rmd", "picsure_functions.R",
                        "ARIC_Exam4_cleaning.Rmd") %in% files))
      expect_false("ARIC_Exam4_extraction.Rmd" %in% files)
      expect_false(any(last_result()$findings$severity == "error"))

      # switching back regenerates the dbGaP-file script
      out2 <- tempfile("gen_dbgap_")
      session$setInputs(out_dir = out2, trait_source = "dbgap_files")
      session$setInputs(generate = 2)
      expect_true("ARIC_Exam4_extraction.Rmd" %in% basename(last_result()$files))
    })
  })
})
