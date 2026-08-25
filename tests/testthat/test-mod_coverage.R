# Coverage report module (mod_coverage.R): the definition x exam matrix.

library(shiny)

test_that("the matrix is gated on a definition and reflects uploaded mappings", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    testServer(mod_coverage_server, args = list(state = state), {
      expect_null(matrix_data())

      state$definition(v17_definition()); session$flushReact()
      m <- matrix_data()
      expect_equal(names(m), c("variable", "type"))
      expect_equal(nrow(m), 41)

      state$mappings(list("4" = mapping_state_entry())); session$flushReact()
      m <- matrix_data()
      expect_equal(names(m), c("variable", "type", "exam_4"))
      expect_true(all(m$exam_4 %in% COVERAGE_STATUSES))
      # the E4 reference mapping fully covers the v1.7 definition
      expect_false(any(m$exam_4 == "missing"))
      expect_true(any(m$exam_4 == "mapped"))
      expect_true(any(m$exam_4 == "constant")) # Cohort etc.
    })
  })
})
