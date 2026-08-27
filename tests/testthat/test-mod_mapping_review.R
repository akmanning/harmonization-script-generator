# Mapping review module (mod_mapping_review.R): exam selection, the grouped
# mapping table, and coverage. The fill-gaps flow moved to the Gap Filler tab
# (milestone 11); its row-insertion mechanics are covered by
# test-mapping_slices.R and test-mod_gap_filler.R.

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

test_that("a slice adopted by the Gap Filler shows up in the review tab's mapping", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$definition(v17_definition())
    state$mappings(list("4" = mapping_state_entry()))
    testServer(mod_mapping_review_server, args = list(state = state), {
      session$setInputs(exam = "4", source_types = SOURCE_TYPE_VALUES, dataset = "")
      before <- nrow(current_mapping()$parsed$data)

      # simulate the Gap Filler registering a new slice for the same exam
      slice_csv <- file.path(tempdir(), "review_exam4_Extra_category.csv")
      readr::write_csv(
        mapping_row(final_variable_name = "PBF_E4", final_data_type = "continuous",
                    source_type = "not_available"),
        slice_csv, na = ""
      )
      slices <- hsgen:::entry_slices(state$mappings()[["4"]])
      parsed <- parse_mapping_csv(slice_csv)
      slices[["Extra_category"]] <- list(name = basename(slice_csv), path = slice_csv,
                                         parsed = parsed,
                                         validation = validate_mapping(parsed, state$definition()))
      entry <- compose_mapping_entry(slices, state$definition(), NULL, "4", dir = tempdir())
      mappings <- state$mappings()
      mappings[["4"]] <- entry
      state$mappings(mappings)

      m <- current_mapping()
      expect_gt(nrow(m$parsed$data), before)
      expect_true("PBF_E4" %in% m$parsed$data$final_variable_name)
    })
  })
})
