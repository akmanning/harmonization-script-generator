# Synthetic dbGaP fixture generator + the milestone-5 round-trip: generate
# fixtures from the catalog, generate the scripts, then actually execute the
# extraction and cleaning Rmds (data_mode = "local") end to end.

test_that("generate_synthetic_fixtures writes dbGaP-shaped files driven by the catalog", {
  skip_if_not_installed("knitr")
  with_temp_catalog({
    ingest_sample_study()
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    mapping <- test_generation_mapping()
    config <- test_project_config()
    fixture_root <- tempfile("dbgap_fixtures_")

    manifest <- generate_synthetic_fixtures(mapping, config, fixture_root, exam = 1, n = 40, con = con)

    # c1 + c2 per dataset, plus the linkage MULTI file
    expect_equal(sum(manifest$consent_group == "c1"), 2)
    expect_equal(sum(manifest$consent_group == "c2"), 2)
    expect_equal(sum(manifest$consent_group == "MULTI"), 1)
    expect_true(all(file.exists(manifest$path)))
    expect_true(all(grepl("\\.txt\\.gz$", manifest$path)))

    # files land at the template-derived relative paths
    expect_true(file.exists(file.path(
      fixture_root,
      "phs000280.v9.p3.c1/phs000280.v9.pht004063.v4.p3.c1.DERIVE13.HMB-IRB.txt.gz"
    )))

    # '#' comment header before the column header
    lines <- readLines(gzfile(file.path(
      fixture_root,
      "phs000280.v9.p3.c2/phs000280.v9.pht004063.v4.p3.c2.DERIVE13.DS-CVD-IRB.txt.gz"
    )))
    expect_true(startsWith(lines[1], "# Study accession: phs000280.v9.p3"))
    header_row <- which(!startsWith(lines, "#"))[1]
    expect_setequal(
      strsplit(lines[header_row], "\t")[[1]],
      c("SUBJECT_ID", "GENDER", "V1AGE01", "BMI01", "FAST0802", "GLUCOS01", "DIABTS03")
    )

    env <- functions_env()
    c1 <- env$read_dbgap_tsv(file.path(
      fixture_root, "phs000280.v9.p3.c1/phs000280.v9.pht004063.v4.p3.c1.DERIVE13.HMB-IRB.txt.gz"
    ))
    c2 <- env$read_dbgap_tsv(file.path(
      fixture_root, "phs000280.v9.p3.c2/phs000280.v9.pht004063.v4.p3.c2.DERIVE13.DS-CVD-IRB.txt.gz"
    ))

    # values drawn from observed enum codes / stat ranges
    expect_true(all(na.omit(as.character(c2$GENDER)) %in% c("F", "M")))
    expect_true(all(na.omit(c1$V1AGE01) >= 44 & na.omit(c1$V1AGE01) <= 66))
    expect_true(all(na.omit(c1$BMI01) >= 14.2 & na.omit(c1$BMI01) <= 65.91))

    # the deliberate type wobble: c1 numeric-only codes, c2 forces a
    # non-numeric code in (FAST0802's 'T'), so the types disagree
    expect_true(all(na.omit(as.character(c1$FAST0802)) %in% c("0", "1")))
    expect_true("T" %in% c2$FAST0802)
    expect_false(identical(typeof(c1$FAST0802), typeof(c2$FAST0802)))

    # consent-group subject pools are disjoint
    expect_length(intersect(c1$SUBJECT_ID, c2$SUBJECT_ID), 0)

    # reproducible under the same seed
    fixture_root2 <- tempfile("dbgap_fixtures_")
    generate_synthetic_fixtures(mapping, config, fixture_root2, exam = 1, n = 40, con = con)
    c1_again <- env$read_dbgap_tsv(file.path(
      fixture_root2, "phs000280.v9.p3.c1/phs000280.v9.pht004063.v4.p3.c1.DERIVE13.HMB-IRB.txt.gz"
    ))
    expect_equal(as.data.frame(c1_again), as.data.frame(c1))
  })
})

test_that("generated extraction and cleaning Rmds run end-to-end on synthetic fixtures (data_mode = local)", {
  skip_if_not_installed("knitr")
  with_temp_catalog({
    ingest_sample_study()
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    mapping <- test_generation_mapping()
    config <- test_project_config()
    definition <- test_generation_definition()
    rules <- test_generation_rules()

    fixture_root <- tempfile("dbgap_fixtures_")
    output_root <- tempfile("output_root_")
    out_dir <- tempfile("scripts_")
    workdir <- tempfile("workdir_")
    dir.create(output_root)
    dir.create(workdir)

    generate_synthetic_fixtures(mapping, config, fixture_root, exam = 1, n = 40, con = con)

    mapping_path <- file.path(tempdir(), "TEST_Exam_1_mapping.csv")
    readr::write_csv(mapping, mapping_path, na = "")
    generated <- generate_scripts(
      mapping_paths = mapping_path, definition = definition, rules = rules,
      config = config, out_dir = out_dir, con = con
    )
    expect_false(any(generated$findings$severity == "error"))

    base_params <- list(
      exam = "1", cohort = "ARIC", analyst = "AMB", date_string = "AUG2026",
      data_mode = "local", workdir = workdir,
      functions_path = file.path(out_dir, "functions.R"),
      raw_dd_file = file.path(out_dir, "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv")
    )

    # ---- extraction ----
    ext_env <- run_generated_rmd(
      file.path(out_dir, "ARIC_Exam1_extraction.Rmd"),
      c(base_params, list(dbgap_root = fixture_root, output_root = output_root)),
      workdir
    )
    raw_csv <- file.path(output_root, "raw_data", "ARIC_Exam1_raw_dataframe_AMB_AUG2026.csv")
    expect_true(file.exists(raw_csv))
    expect_true(file.exists(file.path(output_root, "raw_data",
                                      "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv")))

    raw <- readr::read_csv(raw_csv, show_col_types = FALSE)
    expect_true(all(c("dbGaP_Subject_ID", "Subject_ID", "Sex", "Age_E1", "BMI_E1",
                      "Fast_E1", "GLU_E1", "WC_E1", "DIABTS03_derive_FG_E1") %in% colnames(raw)))
    # full join across both consent groups' pools; linkage matched everyone
    expect_true(nrow(raw) > 40)
    expect_false(any(is.na(raw$dbGaP_Subject_ID)))
    expect_false(any(duplicated(raw$Subject_ID)))
    # the type wobble survived the coercion bind: FAST codes include T
    expect_true("T" %in% raw$Fast_E1)

    # ---- cleaning ----
    clean_env <- run_generated_rmd(
      file.path(out_dir, "ARIC_Exam1_cleaning.Rmd"),
      c(base_params, list(
        phase = "N/A", output_root = output_root, attendance_mode = "keep_all",
        output_dd_file = file.path(out_dir, "ARIC_Exam1_output_datadictionary_AMB_AUG2026.csv")
      )),
      workdir
    )
    cleaned_csv <- file.path(output_root, "transformed_data", "ARIC_N-A_E1_AMB_AUG2026_Mini.csv")
    expect_true(file.exists(cleaned_csv))
    expect_true(file.exists(file.path(output_root, "transformed_data",
                                      "ARIC_Exam1_output_datadictionary_AMB_AUG2026.csv")))

    cleaned <- readr::read_csv(cleaned_csv, show_col_types = FALSE)
    # exact definition column order
    expect_equal(colnames(cleaned), definition_names_for_exam(definition, 1))
    # constants, recodes, and codings hold
    expect_true(all(cleaned$Cohort == "ARIC"))
    expect_true(all(is.na(cleaned$Sex) | cleaned$Sex %in% c(1, 2)))
    expect_true(all(is.na(cleaned$Fast_E1) | cleaned$Fast_E1 %in% c("0", "1", "-9")))
    expect_true(all(is.na(cleaned$HbA1c_E1)))
    # FG derivation + blanking: FG only where fasting confirmed
    expect_true(all(is.na(cleaned$FG_E1[is.na(cleaned$Fast_E1) | cleaned$Fast_E1 != "1"])))
    expect_true(any(!is.na(cleaned$FG_E1)))
    expect_true(all(cleaned$FG_E1[!is.na(cleaned$FG_E1)] ==
                      cleaned$GLU_E1[!is.na(cleaned$FG_E1)]))
  })
})
