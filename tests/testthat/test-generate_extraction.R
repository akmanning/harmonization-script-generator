test_that("extraction_plan groups datasets, renames, and separates the linkage dataset", {
  mapping <- test_generation_mapping()
  config <- test_project_config()
  plan <- extraction_plan(mapping, config, exam = 1, rules = test_generation_rules())

  expect_setequal(names(plan$datasets), c("pht004063.v4.p3", "pht004032.v4.p3"))
  d13 <- plan$datasets[["pht004063.v4.p3"]]
  expect_equal(d13$object, "df_pht004063_v4")
  # Subject_ID first, then mapping order
  expect_equal(unname(d13$renames[1]), "Subject_ID")
  expect_equal(unname(d13$renames["GENDER"]), "Sex")
  expect_equal(unname(d13$renames["FAST0802"]), "Fast_E1")
  # helper name resolved from the note's *_derive_* token
  expect_equal(unname(d13$renames["DIABTS03"]), "DIABTS03_derive_FG_E1")

  # one relpath per consent group from the config template
  expect_equal(
    unname(d13$relpaths["c2"]),
    "phs000280.v9.p3.c2/phs000280.v9.pht004063.v4.p3.c2.DERIVE13.DS-CVD-IRB.txt.gz"
  )

  expect_equal(plan$linkage$dbgap_id_column, "dbGaP_Subject_ID")
  expect_true("dbGaP_Subject_ID" %in% plan$output_columns)
  expect_true(all(c("Subject_ID", "Sex", "GLU_E1", "WC_E1") %in% plan$output_columns))
})

test_that("helper names fall back to the exam's rules, then to the raw VARNAME with a warning", {
  config <- test_project_config()

  # resolved from rules: the CA_E4-style pattern
  mapping <- rbind(
    mapping_row(
      dataset_accession = "pht004146.v4.p3", dataset_name = "PHXB04",
      variable_name = "SUBJECT_ID", source_type = "merge_key"
    ),
    mapping_row(
      dataset_accession = "pht004146.v4.p3", dataset_name = "PHXB04",
      variable_name = "PHXB6F", source_type = "helper",
      note = "Input to a derived variable above"
    )
  )
  rules <- list(exams = list(`4` = list(
    CA_E4 = list(
      rule = "flag_with_exclusion_list",
      yes_no_input = "PHXB6F_derive_CA_E4", qualifier_input = "PHXB6G_derive_CA_E4",
      exclusion_list = list("SKIN")
    )
  )))
  plan <- extraction_plan(mapping, config, exam = 4, rules = rules)
  expect_equal(
    unname(plan$datasets[["pht004146.v4.p3"]]$renames["PHXB6F"]),
    "PHXB6F_derive_CA_E4"
  )
  expect_false(any(plan$findings$check_id == "helper_name_unresolved"))

  # unresolved: no note token, no rule reference
  plan2 <- extraction_plan(mapping, config, exam = 4, rules = NULL)
  expect_equal(unname(plan2$datasets[["pht004146.v4.p3"]]$renames["PHXB6F"]), "PHXB6F")
  expect_true(any(plan2$findings$check_id == "helper_name_unresolved"))
})

test_that("build_extraction_script_model renders a complete, well-formed Rmd", {
  mapping <- test_generation_mapping()
  config <- test_project_config()
  result <- build_extraction_script_model(mapping, config, exam = 1, rules = test_generation_rules())
  text <- render_script_model(result$model)

  # params block with the data_mode switch and both roots
  expect_match(text, "data_mode: gsutil", fixed = TRUE)
  expect_match(text, "dbgap_root: gs://test-bucket/dbgap", fixed = TRUE)
  expect_match(text, "output_root: gs://test-bucket/harmonization", fixed = TRUE)

  # per-dataset acquisition: consent-group files, comment='#' reader, coercion bind
  expect_match(text, "phs000280.v9.p3.c1/phs000280.v9.pht004063.v4.p3.c1.DERIVE13.HMB-IRB.txt.gz", fixed = TRUE)
  expect_match(text, "phs000280.v9.p3.c2/phs000280.v9.pht004063.v4.p3.c2.DERIVE13.DS-CVD-IRB.txt.gz", fixed = TRUE)
  expect_match(text, "bind_rows_with_coercion(df_pht004063_v4_frames)", fixed = TRUE)
  expect_match(text, 'assert_varnames_present(df_pht004063_v4, c("SUBJECT_ID", "GENDER"', fixed = TRUE)
  expect_match(text, "`Sex` = `GENDER`", fixed = TRUE)

  # full join on Subject_ID, linkage merge, QC, outputs, sessionInfo
  expect_match(text, 'dplyr::full_join, by = "Subject_ID"', fixed = TRUE)
  expect_match(text, "phs000280.v9.p3.c1/phs000280.v9.pht001440.v7.p3.ARIC_Subject.MULTI.txt.gz", fixed = TRUE)
  expect_match(text, "check_duplicate_ids(merged_df, \"Subject_ID\")", fixed = TRUE)
  expect_match(text, "missingness_table(merged_df)", fixed = TRUE)
  expect_match(text, "_raw_dataframe_", fixed = TRUE)
  expect_match(text, "params$raw_dd_file", fixed = TRUE)
  expect_match(text, "sessionInfo()", fixed = TRUE)
})

test_that("a missing linkage config with a dbGaP ID mapping row is flagged", {
  mapping <- test_generation_mapping()
  mapping <- rbind(mapping, mapping_row(
    dataset_accession = "pht001440.v7.p3", dataset_name = "ARIC_Subject",
    variable_name = "SUBJECT_ID", final_variable_name = "dbGaP_Subject_ID",
    final_data_type = "character", source_type = "dbgap_variable"
  ))
  config <- test_project_config(linkage = FALSE)
  plan <- extraction_plan(mapping, config, exam = 1)
  expect_true(any(plan$findings$check_id == "linkage_unconfigured"))
  expect_null(plan$linkage)
})
