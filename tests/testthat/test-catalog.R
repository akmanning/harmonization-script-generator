test_that("ingest_study populates studies/datasets/variables from paired dict+report", {
  with_temp_catalog({
    summary_ <- ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")

    expect_equal(summary_$datasets_found, 3)
    expect_equal(summary_$paired, 2)
    expect_equal(summary_$dict_only, 1)
    expect_equal(summary_$report_only, 0)
    expect_length(summary_$warnings, 1)
    expect_match(summary_$warnings, "No var_report matched for dataset pht000114")

    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))

    studies <- DBI::dbGetQuery(con, "SELECT * FROM studies")
    expect_equal(studies$accession, "phs000280.v9.p3")
    expect_equal(studies$source, "local")

    datasets <- DBI::dbGetQuery(con, "SELECT * FROM datasets ORDER BY accession")
    expect_equal(nrow(datasets), 3)
    expect_equal(sort(datasets$name), sort(c("ANTA", "DERIVE13", "GENEVA_ARIC_Subject_Phenotypes")))

    geneva <- datasets[datasets$name == "GENEVA_ARIC_Subject_Phenotypes", ]
    expect_equal(geneva$has_dict, 1)
    expect_equal(geneva$has_report, 0)
  })
})

test_that("dict-only datasets are ingested with definitions but no stats", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))

    fast_dict_only <- DBI::dbGetQuery(
      con, "SELECT * FROM variables WHERE var_name = 'fast0802'"
    )
    expect_equal(nrow(fast_dict_only), 1)
    expect_equal(fast_dict_only$has_dict, 1)
    expect_equal(fast_dict_only$has_report, 0)
    expect_true(is.na(fast_dict_only$n))
  })
})

test_that("re-ingesting the same accession replaces rows idempotently", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    summary2 <- ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")

    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    expect_equal(nrow(DBI::dbGetQuery(con, "SELECT * FROM studies")), 1)
    expect_equal(nrow(DBI::dbGetQuery(con, "SELECT * FROM datasets")), 3)
    expect_equal(summary2$variables_indexed, nrow(DBI::dbGetQuery(con, "SELECT * FROM variables")))
  })
})

test_that("the catalog persists across a fresh connection (survives app restart)", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    # simulate an app restart: open a brand new connection, no re-ingestion
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    expect_equal(nrow(DBI::dbGetQuery(con, "SELECT * FROM studies")), 1)
    bmi <- DBI::dbGetQuery(con, "SELECT mean FROM variables WHERE var_name = 'BMI01'")
    expect_equal(bmi$mean, 27.72)
  })
})

test_that("remove_study removes all of a study's rows across tables", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    remove_study(con, "phs000280.v9.p3")

    for (tbl in c("studies", "datasets", "variables", "variable_enums", "variable_dict_values", "variable_consent_stats")) {
      expect_equal(nrow(DBI::dbGetQuery(con, paste0("SELECT * FROM ", tbl))), 0, info = tbl)
    }
  })
})

test_that("ingest_study errors clearly when the directory has no matching XMLs", {
  with_temp_catalog({
    empty_dir <- tempfile("empty_")
    dir.create(empty_dir)
    expect_error(ingest_study(empty_dir, "phs000280.v9.p3"), "No \\*\\.data_dict\\.xml")
  })
})
