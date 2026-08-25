# Mapping review module (mod_mapping_review.R): exam selection, and the
# fill-gaps flow - a catalog detail inserted as a mapping row, written back
# to the working CSV, and re-validated.

library(shiny)

test_that("the review tab tracks the selected exam's mapping", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$definition(v17_definition())
    state$mappings(list("4" = mapping_state_entry()))
    testServer(mod_mapping_review_server, args = list(state = state), {
      session$setInputs(exam = "4", source_types = SOURCE_TYPE_VALUES, dataset = "")
      m <- current_mapping()
      expect_equal(m$parsed$exam, 4)
      expect_gt(nrow(m$parsed$data), 50)
    })
  })
})

test_that("use-as-source inserts a row, writes the CSV back, and re-validates", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$catalog_rev(1L)
    state$active_study(MINISTUDY_ACCESSION)
    state$definition(v17_definition())
    state$mappings(list("4" = mapping_state_entry()))
    testServer(mod_mapping_review_server, args = list(state = state), {
      session$setInputs(exam = "4", source_types = SOURCE_TYPE_VALUES, dataset = "")
      before <- nrow(current_mapping()$parsed$data)
      expect_true(current_mapping()$validation$valid)

      # pick a variable in the embedded search, fire the action, fill the modal
      session$setInputs(`search-query` = "FAST0841", `search-dataset` = "", `search-type` = "")
      session$setInputs(`search-results_rows_selected` = 1)
      session$setInputs(`search-use_as_source` = 1)
      session$setInputs(insert_target = "Fast_E4", insert_source_type = "dbgap_variable",
                        insert_note = "inserted from review tab")
      session$setInputs(insert_confirm = 1)

      m <- state$mappings()[["4"]]
      expect_equal(nrow(m$parsed$data), before + 1)
      inserted <- m$parsed$data[nrow(m$parsed$data), ]
      expect_equal(inserted$variable_name, "FAST0841")
      expect_equal(inserted$final_variable_name, "Fast_E4")

      # the working CSV was rewritten (generation re-parses from disk) ...
      reread <- parse_mapping_csv(m$path)
      expect_equal(nrow(reread$data), before + 1)
      # ... and re-validation now flags the duplicate final name as an error
      expect_false(m$validation$valid)
      expect_true(any(m$validation$findings$check_id == "final_name_duplicate" |
                        grepl("Fast_E4", m$validation$findings$message)))
    })
  })
})
