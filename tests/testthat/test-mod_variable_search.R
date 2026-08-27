# Reusable variable search module (mod_variable_search.R): search over the
# ingested catalog, the var_report detail panel, and the two one-click
# actions relayed to host tabs.

library(shiny)

test_that("search matches the ministudy catalog and the detail panel resolves", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$catalog_rev(1L)
    state$active_study(MINISTUDY_ACCESSION)
    testServer(mod_variable_search_server, args = list(state = state), {
      session$setInputs(query = "fast", dataset = "", type = "")
      res <- results()
      expect_gt(nrow(res), 0)
      expect_true("FAST0841" %in% res$var_name)

      idx <- which(res$var_name == "FAST0841")[1]
      session$setInputs(results_rows_selected = idx)
      detail <- selected_detail()
      expect_equal(detail$variable$var_name, "FAST0841")
      expect_gt(nrow(detail$enums), 0) # coded-value frequency table from the var_report
      expect_false(is.na(detail$variable$n))
    })
  })
})

test_that("dataset filter restricts results and action buttons emit events", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$catalog_rev(1L)
    state$active_study(MINISTUDY_ACCESSION)
    testServer(mod_variable_search_server, args = list(state = state), {
      session$setInputs(query = "", dataset = "pht004032.v4", type = "")
      expect_equal(nrow(results()), 0) # ANTA is not part of the ministudy

      session$setInputs(query = "", dataset = "pht004124.v4", type = "")
      expect_true(all(results()$dataset_accession == "pht004124.v4")) # LIPD04 only

      session$setInputs(results_rows_selected = 1)
      returned <- session$getReturned()
      expect_null(returned$use_as_source())
      session$setInputs(use_as_source = 1)
      event <- returned$use_as_source()
      expect_true(!is.null(event$detail))
      expect_equal(event$detail$variable$dataset_accession, "pht004124.v4")

      session$setInputs(seed_target = 1)
      expect_true(!is.null(returned$seed_target()$detail))
    })
  })
})

test_that("without any ingested catalog the module degrades to empty results", {
  with_temp_catalog({
    state <- app_state()
    testServer(mod_variable_search_server, args = list(state = state), {
      session$setInputs(query = "waist", dataset = "", type = "")
      expect_equal(nrow(results()), 0)
      expect_null(selected_detail())
    })
  })
})

# ---- multi-select + basket (milestone 11) ------------------------------

test_that("selection = 'multiple': rows accumulate in the basket across searches, dedup by phv", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$catalog_rev(1L)
    state$active_study(MINISTUDY_ACCESSION)
    testServer(mod_variable_search_server,
               args = list(state = state, selection = "multiple"), {
      session$setInputs(query = "GTAA1AHM", dataset = "", type = "")
      session$setInputs(results_rows_selected = 1)
      session$setInputs(basket_add = 1)
      expect_equal(nrow(basket()), 1)

      # a second search does not clear the basket (persistent across queries)
      session$setInputs(query = "GTAA3AHM")
      session$setInputs(results_rows_selected = 1)
      session$setInputs(basket_add = 2)
      b <- basket()
      expect_equal(nrow(b), 2)
      expect_setequal(b$var_name, c("GTAA1AHM", "GTAA3AHM"))

      # re-adding the same variable does not duplicate it
      session$setInputs(basket_add = 3)
      expect_equal(nrow(basket()), 2)

      # remove one, then use the basket: the event carries full details
      session$setInputs(basket_rows_selected = 1)
      session$setInputs(basket_remove = 1)
      expect_equal(nrow(basket()), 1)

      returned <- session$getReturned()
      expect_null(returned$use_many_as_sources())
      session$setInputs(use_basket = 1)
      event <- returned$use_many_as_sources()
      expect_length(event$details, 1)
      expect_equal(event$details[[1]]$variable$var_name, basket()$var_name[1])

      session$setInputs(basket_clear = 1)
      expect_equal(nrow(basket()), 0)
    })
  })
})

test_that("multi-row DT selection adds several rows to the basket in one click", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$catalog_rev(1L)
    state$active_study(MINISTUDY_ACCESSION)
    testServer(mod_variable_search_server,
               args = list(state = state, selection = "multiple"), {
      session$setInputs(query = "GTAA", dataset = "", type = "")
      res <- results()
      expect_gte(nrow(res), 2)
      session$setInputs(results_rows_selected = c(1, 2))
      session$setInputs(basket_add = 1)
      expect_equal(nrow(basket()), 2)
    })
  })
})
