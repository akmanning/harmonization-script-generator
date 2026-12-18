test_that("searching 'waist' returns WSTHPR/ANT* variables across datasets (acceptance 0)", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    res <- search_variables("waist", dataset_accession = "pht004032.v4")
    expect_setequal(res$var_name, "ANTA07A")

    res_all <- search_variables("waist")
    expect_true(all(c("ANTA07A", "WSTHPR01") %in% res_all$var_name))
    expect_true(all(c("ANTA", "DERIVE13") %in% res_all$dataset_name))
  })
})

test_that("search matches on description text, not just variable name", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    res <- search_variables("skinfold")
    expect_true(all(grepl("Skinfold", res$description, ignore.case = TRUE)))
    expect_gt(nrow(res), 0)
  })
})

test_that("search matches on coded-value labels via the precomputed search text", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    res <- search_variables("fasting 8 hours")
    expect_true("FAST0802" %in% res$var_name)
  })
})

test_that("search can be restricted by dataset_accession and study_accession", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    res <- search_variables(dataset_accession = "pht004032.v4")
    expect_true(all(res$dataset_accession == "pht004032.v4"))
    expect_gt(nrow(res), 0)

    none <- search_variables("waist", study_accession = "phs999999.v1.p1")
    expect_equal(nrow(none), 0)
  })
})

test_that("get_variable_detail returns the exact BMI01/FAST0802 acceptance-0 values", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")

    bmi_id <- search_variables("BMI01")
    bmi_id <- bmi_id$phv_id[bmi_id$var_name == "BMI01"]
    bmi <- get_variable_detail(bmi_id)
    expect_equal(bmi$variable$mean, 27.72)
    expect_equal(bmi$variable$min, 14.2)
    expect_equal(bmi$variable$max, 65.91)
    expect_equal(bmi$variable$units, "Kg/(m2)")

    fast_id <- search_variables("FAST0802")
    fast_id <- fast_id$phv_id[fast_id$var_name == "FAST0802"]
    fast <- get_variable_detail(fast_id)
    enums <- fast$enums[order(fast$enums$code), ]
    expect_equal(enums$count, c(519, 15046, 71))
    expect_equal(fast$variable$n, 15636)
  })
})

test_that("get_variable_detail and search_variables include dataset descriptions", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(
      con,
      "UPDATE datasets SET description = 'Visit 1 derived variables' WHERE accession = 'pht004063.v4';"
    )

    search_row <- search_variables("BMI01", con = con)
    search_row <- search_row[search_row$var_name == "BMI01", , drop = FALSE]
    expect_equal(nrow(search_row), 1)
    detail <- get_variable_detail(search_row$phv_id[1], con = con)

    expect_equal(search_row$dataset_description[1], "Visit 1 derived variables")
    expect_equal(detail$variable$dataset_description[1], "Visit 1 derived variables")
  })
})

test_that("get_variable_detail errors clearly on an unknown phv_id", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    expect_error(get_variable_detail("phv99999999.v1.p1"), "No variable with phv_id")
  })
})

test_that("list_datasets returns a study's datasets ordered by name", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    ds <- list_datasets("phs000280.v9.p3")
    expect_true(all(c("accession", "name") %in% names(ds)))
    expect_true(all(c("ANTA", "DERIVE13") %in% ds$name))
    expect_equal(ds$name, sort(ds$name))
    expect_equal(nrow(list_datasets("phs999999.v1.p1")), 0)
    # NULL study lists everything
    expect_gte(nrow(list_datasets()), nrow(ds))
  })
})

test_that("enum_codes_for_base finds total-group codes from any accession form", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    fast <- search_variables("FAST0802")
    base <- fast$phv_base[fast$var_name == "FAST0802"][1]
    codes <- enum_codes_for_base(base)
    expect_setequal(codes, c("0", "1", "T"))
    # a full versioned accession reduces to the same base
    expect_setequal(enum_codes_for_base(paste0(base, ".v1.p3")), codes)
    expect_length(enum_codes_for_base("phv99999999"), 0)
  })
})

test_that("list_variable_types returns the catalog's distinct types", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    types <- list_variable_types("phs000280.v9.p3")
    expect_gt(length(types), 0)
    expect_equal(types, sort(unique(types)))
    expect_equal(list_variable_types("phs999999.v1.p1"), character(0))
  })
})

test_that("search reports a message and attributes when results exceed limit", {
  with_temp_catalog({
    ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
    total <- nrow(search_variables(limit = 100000))
    expect_gt(total, 2)
    expect_message(res <- search_variables(limit = 2), "only the first 2")
    expect_equal(nrow(res), 2)
    expect_true(attr(res, "truncated"))
    expect_equal(attr(res, "total"), total)
    expect_equal(attr(res, "limit"), 2)
    # exactly at the limit is not truncation
    expect_no_message(res2 <- search_variables(limit = total))
    expect_null(attr(res2, "truncated"))
  })
})
