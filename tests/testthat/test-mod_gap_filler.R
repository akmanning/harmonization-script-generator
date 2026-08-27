# Catalog Gap Filler module (mod_gap_filler.R, milestone 11): scope picking,
# gap computation, basket-to-target row insertion (single- and multi-source),
# working-file save, and adoption into state$mappings.

library(shiny)

gap_filler_definition <- function() {
  categories_dir <- system.file("harmonizations", "categories", package = "hsgen")
  compose_definitions(
    list(
      file.path(categories_dir, "variable_category_Demographic_variables.yaml"),
      file.path(categories_dir, "variable_category_Glycemic_variables.yaml")
    ),
    name = "GapFill_Test_Study", version = "1"
  )
}

gap_filler_state <- function() {
  state <- app_state()
  state$catalog_rev(1L)
  state$active_study(MINISTUDY_ACCESSION)
  state$definition(gap_filler_definition())
  state$config(aric_config())
  state
}

test_that("gap list: the working category's variables with per-exam status; core excluded from scope", {
  with_temp_catalog({
    ingest_ministudy()
    state <- gap_filler_state()
    testServer(mod_gap_filler_server, args = list(state = state), {
      session$setInputs(category = "Glycemic_variables", exam = 4)

      wd <- working_definition()
      expect_equal(wd$harmonization$category_name, "Glycemic_variables")
      expect_length(wd$variables, 7)

      g <- gap_status()
      expect_equal(nrow(g), 7)
      expect_equal(g$expanded_name[1], "Fast_E4")
      expect_true(all(g$status == "missing")) # nothing mapped yet

      # selecting a gap sets the current target
      session$setInputs(gaps_rows_selected = 1)
      target <- current_target()
      expect_equal(target$name, "Fast_E4")
      expect_equal(target$type, "categorical")
    })
  })
})

test_that("an already-adopted study mapping feeds the gap status", {
  with_temp_catalog({
    ingest_ministudy()
    state <- gap_filler_state()
    # the full ARIC e4 mapping covers the glycemic variables
    state$mappings(list("4" = mapping_state_entry(definition = state$definition(), validate = FALSE)))
    testServer(mod_gap_filler_server, args = list(state = state), {
      session$setInputs(category = "Glycemic_variables", exam = 4)
      g <- gap_status()
      expect_equal(g$status[g$expanded_name == "Fast_E4"], "mapped")
      expect_equal(g$status[g$expanded_name == "FG_E4"], "derived")
    })
  })
})

test_that("single-source basket assignment writes a dbgap_variable row plus its merge key", {
  with_temp_catalog({
    ingest_ministudy()
    state <- gap_filler_state()
    testServer(mod_gap_filler_server, args = list(state = state), {
      session$setInputs(category = "Glycemic_variables", exam = 4)
      session$setInputs(gaps_rows_selected = 1) # Fast_E4

      session$setInputs(`search-query` = "FAST0841", `search-dataset` = "", `search-type` = "")
      session$setInputs(`search-results_rows_selected` = 1)
      session$setInputs(`search-basket_add` = 1)
      session$setInputs(`search-use_basket` = 1)
      session$setInputs(assign_source_type = "dbgap_variable", assign_note = "gap fill",
                        assign_merge_keys = TRUE)
      session$setInputs(assign_confirm = 1)

      data <- working_data()
      main <- data[!is.na(data$final_variable_name) & data$final_variable_name == "Fast_E4", ]
      expect_equal(nrow(main), 1)
      expect_equal(main$variable_name, "FAST0841")
      expect_equal(main$source_type, "dbgap_variable")
      expect_equal(main$needs_derived, "N")
      expect_equal(main$category, "Glycemic_variables")
      expect_equal(main$note, "gap fill")
      expect_equal(main$cohort_label, "ARIC")

      # the source's dataset got its SUBJECT_ID merge-key row automatically
      keys <- data[data$source_type == "merge_key", ]
      expect_equal(nrow(keys), 1)
      expect_equal(keys$variable_name, "SUBJECT_ID")
      expect_equal(keys$dataset_accession, main$dataset_accession)

      # the gap list updates live
      g <- gap_status()
      expect_equal(g$status[g$expanded_name == "Fast_E4"], "mapped")

      # the working CSV on disk follows the D14 naming convention
      w <- working()[["4|Glycemic_variables"]]
      expect_equal(basename(w$path), "aric_exam4_Glycemic_variables.csv")
      expect_true(file.exists(w$path))
      expect_equal(parse_mapping_csv(w$path)$category, "Glycemic_variables")
    })
  })
})

test_that("multi-source basket assignment emits the ARIC derived + helper convention", {
  with_temp_catalog({
    ingest_ministudy()
    state <- gap_filler_state()
    testServer(mod_gap_filler_server, args = list(state = state), {
      session$setInputs(category = "Glycemic_variables", exam = 4)
      session$setInputs(gaps_rows_selected = 7) # TwohrG_E4

      session$setInputs(`search-query` = "GTAA1AHM", `search-dataset` = "", `search-type` = "")
      session$setInputs(`search-results_rows_selected` = 1)
      session$setInputs(`search-basket_add` = 1)
      session$setInputs(`search-query` = "GTAA3AHM")
      session$setInputs(`search-results_rows_selected` = 1)
      session$setInputs(`search-basket_add` = 2)
      session$setInputs(`search-use_basket` = 1)
      session$setInputs(assign_note = "", assign_merge_keys = TRUE)
      session$setInputs(assign_confirm = 1)

      data <- working_data()
      derived <- data[!is.na(data$source_type) & data$source_type == "derived", ]
      expect_equal(nrow(derived), 1)
      expect_equal(derived$final_variable_name, "TwohrG_E4")
      expect_equal(derived$needs_derived, "Y")
      expect_match(derived$note, "GTAA1AHM")
      expect_match(derived$note, "GTAA3AHM")

      helpers <- data[!is.na(data$source_type) & data$source_type == "helper", ]
      expect_equal(nrow(helpers), 2)
      expect_setequal(helpers$variable_name, c("GTAA1AHM", "GTAA3AHM"))
      expect_true(all(helpers$needs_derived == "Y"))
      expect_true(all(is.na(helpers$final_variable_name)))
      expect_match(helpers$note[1], "GTAA1AHM_derive_TwohrG_E4")

      # one shared dataset -> exactly one merge-key row
      keys <- data[!is.na(data$source_type) & data$source_type == "merge_key", ]
      expect_equal(nrow(keys), 1)
      expect_equal(keys$dataset_accession, helpers$dataset_accession[1])

      expect_equal(gap_status()$status[7], "derived")
    })
  })
})

test_that("adopt into study registers the working CSV as a category slice with core rows (D15)", {
  with_temp_catalog({
    ingest_ministudy()
    state <- gap_filler_state()
    testServer(mod_gap_filler_server, args = list(state = state), {
      session$setInputs(category = "Glycemic_variables", exam = 4)
      session$setInputs(gaps_rows_selected = 1)
      session$setInputs(`search-query` = "FAST0841", `search-dataset` = "", `search-type` = "")
      session$setInputs(`search-results_rows_selected` = 1)
      session$setInputs(`search-basket_add` = 1)
      session$setInputs(`search-use_basket` = 1)
      session$setInputs(assign_source_type = "dbgap_variable", assign_note = "",
                        assign_merge_keys = TRUE)
      session$setInputs(assign_confirm = 1)

      session$setInputs(adopt = 1)
      entry <- state$mappings()[["4"]]
      expect_false(is.null(entry))
      expect_true("Glycemic_variables" %in% names(entry$slices))
      # composed with the auto-generated core rows from the project config
      expect_true(all(c("Cohort", "dbGaP_Subject_ID", "Fast_E4") %in%
                        entry$parsed$data$final_variable_name))
      # no validation errors: catalog-current accessions + auto merge key
      errors <- entry$validation$findings[entry$validation$findings$severity == "error", ]
      expect_equal(nrow(errors), 0, info = paste(capture.output(print(errors)), collapse = "\n"))
    })
  })
})

test_that("an existing category mapping CSV loads into the working set", {
  with_temp_catalog({
    ingest_ministudy()
    state <- gap_filler_state()
    testServer(mod_gap_filler_server, args = list(state = state), {
      session$setInputs(category = "Glycemic_variables", exam = 4)

      csv <- file.path(tempdir(), "ministudy_exam2_Glycemic_variables.csv")
      readr::write_csv(
        mapping_row(final_variable_name = "HbA1c_E2", final_data_type = "continuous",
                    source_type = "not_available"),
        csv, na = ""
      )
      session$setInputs(load_csv = file_input_value(csv))
      session$setInputs(exam = 2) # follow the loaded file's exam
      expect_equal(nrow(working_data()), 1)
      expect_equal(working_data()$final_variable_name, "HbA1c_E2")
      # both (exam, category) working files stay open side by side
      expect_setequal(names(working()), c("2|Glycemic_variables"))
    })
  })
})

test_that("a core-category CSV is refused by the loader (D15)", {
  with_temp_catalog({
    ingest_ministudy()
    state <- gap_filler_state()
    testServer(mod_gap_filler_server, args = list(state = state), {
      session$setInputs(category = "Glycemic_variables", exam = 4)
      csv <- file.path(tempdir(), "ministudy_exam4_dbGAP_variables.csv")
      readr::write_csv(
        mapping_row(final_variable_name = "Cohort", final_data_type = "string",
                    source_type = "constant"),
        csv, na = ""
      )
      session$setInputs(load_csv = file_input_value(csv))
      expect_length(working(), 0)
    })
  })
})

test_that("a bundled category definition can be the scope without any active definition", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$catalog_rev(1L)
    state$active_study(MINISTUDY_ACCESSION)
    testServer(mod_gap_filler_server, args = list(state = state), {
      path <- system.file("harmonizations", "categories",
                          "variable_category_Lipid_variables.yaml", package = "hsgen")
      session$setInputs(category = path, exam = 4)
      wd <- working_definition()
      expect_equal(wd$harmonization$category_name, "Lipid_variables")
      g <- gap_status()
      expect_equal(nrow(g), 3)
      expect_setequal(g$expanded_name, c("HDL_E4", "LDL_E4", "TG_E4"))
    })
  })
})
