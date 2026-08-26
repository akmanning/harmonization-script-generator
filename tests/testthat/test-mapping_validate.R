catalog_row <- function(phv_id = "phv00000001.v2.p1", dataset_accession = "pht000001.v2.p1",
                        study_accession = "phs999999.v1.p1", var_name = "FOO") {
  data.frame(
    phv_id = phv_id, dataset_accession = dataset_accession,
    study_accession = study_accession, var_name = var_name,
    stringsAsFactors = FALSE
  )
}

test_that("a fully valid, fully-covered mapping validates with zero findings", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, rbind(
      catalog_row("phv00000001.v2.p1", "pht000001.v2.p1", var_name = "AGEVAR"),
      catalog_row("phv00000002.v2.p1", "pht000001.v2.p1", var_name = "SUBJECT_ID"),
      catalog_row("phv00000003.v2.p1", "pht000001.v2.p1", var_name = "SEXVAR")
    ))

    path <- write_mapping_fixture(
      mapping_row(
        dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000001.v2.p1",
        variable_name = "AGEVAR", final_variable_name = "Age_E4", final_data_type = "continuous",
        source_type = "dbgap_variable"
      ),
      mapping_row(
        dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000002.v2.p1",
        variable_name = "SUBJECT_ID", source_type = "merge_key"
      ),
      mapping_row(
        dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000003.v2.p1",
        variable_name = "SEXVAR", final_variable_name = "Sex", final_data_type = "categorical",
        source_type = "dbgap_variable"
      ),
      mapping_row(final_variable_name = "SBP_E4", final_data_type = "continuous", source_type = "not_available"),
      mapping_row(final_variable_name = "FG_E4", final_data_type = "continuous", source_type = "derived"),
      mapping_row(final_variable_name = "Prior_dx", final_data_type = "categorical", source_type = "derived"),
      filename = "ARIC_Exam_4_ok.csv"
    )
    parsed <- parse_mapping_csv(path)
    res <- validate_mapping(parsed, test_mapping_definition(), con = con)
    # the only finding on a clean legacy file is the D14 no-category info
    non_info <- res$findings[res$findings$severity != "info", , drop = FALSE]
    expect_equal(nrow(non_info), 0, info = paste(capture.output(print(res$findings)), collapse = "\n"))
    expect_equal(res$findings$check_id, "parse_no_category")
    expect_true(res$valid)
  })
})

test_that("catalog_variable_missing: a phv absent from the catalog is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, catalog_row())

    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht000009.v1.p1", variable_accession = "phv09999999.v1.p1",
      variable_name = "GHOST", final_variable_name = "Ghost_E4", final_data_type = "continuous",
      source_type = "dbgap_variable"
    ), filename = "ARIC_Exam_4_missing.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    f <- res$findings[res$findings$check_id == "catalog_variable_missing", ]
    expect_equal(nrow(f), 1)
    expect_equal(f$severity, "error")
    expect_equal(f$row, 1)
    expect_false(res$valid)
  })
})

test_that("catalog_varname_mismatch: a wrong VARNAME for a known phv is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, catalog_row(var_name = "REALNAME"))

    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000001.v2.p1",
      variable_name = "WRONGNAME", final_variable_name = "X_E4", final_data_type = "continuous",
      source_type = "dbgap_variable"
    ), filename = "ARIC_Exam_4_varname.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    f <- res$findings[res$findings$check_id == "catalog_varname_mismatch", ]
    expect_equal(nrow(f), 1)
    expect_equal(f$severity, "error")
    expect_match(f$message, "WRONGNAME")
    expect_match(f$message, "REALNAME")
  })
})

test_that("catalog_dataset_mismatch: a phv assigned to the wrong dataset is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, catalog_row(dataset_accession = "pht000001.v2.p1"))

    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht999999.v1.p1", variable_accession = "phv00000001.v2.p1",
      variable_name = "FOO", final_variable_name = "X_E4", final_data_type = "continuous",
      source_type = "dbgap_variable"
    ), filename = "ARIC_Exam_4_dataset.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    f <- res$findings[res$findings$check_id == "catalog_dataset_mismatch", ]
    expect_equal(nrow(f), 1)
    expect_equal(f$severity, "error")
  })
})

test_that("catalog_stale_version: an old version resolves the phv but warns, not errors", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, rbind(
      catalog_row("phv00000001.v3.p1", "pht000001.v3.p1", var_name = "FOO"),
      catalog_row("phv00000002.v3.p1", "pht000001.v3.p1", var_name = "SUBJECT_ID")
    ))

    path <- write_mapping_fixture(
      mapping_row(
        dataset_accession = "pht000001.v1.p1", variable_accession = "phv00000001.v1.p1",
        variable_name = "FOO", final_variable_name = "Age_E4", final_data_type = "continuous",
        source_type = "dbgap_variable"
      ),
      mapping_row(
        dataset_accession = "pht000001.v1.p1", variable_accession = "phv00000002.v1.p1",
        variable_name = "SUBJECT_ID", source_type = "merge_key"
      ),
      filename = "ARIC_Exam_4_stale.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    # both rows cite the same (stale) dataset version, so both are individually
    # stale too; the point of this test is that staleness alone never errors
    stale <- res$findings[res$findings$check_id == "catalog_stale_version", ]
    expect_equal(nrow(stale), 2)
    expect_true(all(stale$severity == "warning"))
    expect_match(stale$message[stale$row == 1], "phv00000001.v3.p1")
    expect_equal(nrow(res$findings[res$findings$severity == "error", ]), 0)
  })
})

test_that("row_missing_final_fields: a dbgap_variable row without final name/type is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, catalog_row())

    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000001.v2.p1",
      variable_name = "FOO", source_type = "dbgap_variable"
    ), filename = "ARIC_Exam_4_blank_final.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    f <- res$findings[res$findings$check_id == "row_missing_final_fields", ]
    expect_equal(nrow(f), 1)
    expect_equal(f$severity, "error")
  })
})

test_that("dataset_missing_merge_key: a used dataset with no SUBJECT_ID row is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, catalog_row())

    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000001.v2.p1",
      variable_name = "FOO", final_variable_name = "X_E4", final_data_type = "continuous",
      source_type = "dbgap_variable"
    ), filename = "ARIC_Exam_4_no_merge_key.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    f <- res$findings[res$findings$check_id == "dataset_missing_merge_key", ]
    expect_equal(nrow(f), 1)
    expect_equal(f$severity, "error")
    expect_match(f$message, "pht000001.v2.p1")
  })
})

test_that("dataset_missing_merge_key: a SUBJECT_ID column via a dbgap_variable row also satisfies it", {
  # mirrors the real ARIC_Subject/dbGaP_Subject_ID linkage dataset, which is
  # never given a separate source_type == 'merge_key' row (see check_dataset_merge_key())
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, catalog_row(var_name = "SUBJECT_ID"))

    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000001.v2.p1",
      variable_name = "SUBJECT_ID", final_variable_name = "dbGaP_Subject_ID", final_data_type = "character",
      source_type = "dbgap_variable"
    ), filename = "ARIC_Exam_4_linkage.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    expect_equal(nrow(res$findings[res$findings$check_id == "dataset_missing_merge_key", ]), 0)
  })
})

test_that("row_unmapped_variable: a blank source_type warns (only) when the column exists", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))

    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical", source_type = NA_character_),
      filename = "ARIC_Exam_4_unmapped.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    f <- res$findings[res$findings$check_id == "row_unmapped_variable", ]
    expect_equal(nrow(f), 1)
    expect_equal(f$severity, "warning")
    expect_match(f$message, "Sex")
  })
})

test_that("source_type-dependent checks are skipped (not errored) when the column is entirely absent", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- file.path(tempdir(), "ARIC_Exam_4_no_source_type_col.csv")
    readr::write_csv(data.frame(
      accession = "phs999999.v1.p1", cohort_label = "TEST",
      dataset_accession = NA, dataset_name = NA, dataset_description = NA,
      variable_accession = NA, variable_name = NA, variable_description = NA,
      useTF = "TRUE", needs_derived = "N",
      final_variable_name = "Sex", final_data_type = "categorical",
      stringsAsFactors = FALSE
    ), path, na = "")

    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    expect_equal(nrow(res$findings[res$findings$check_id == "row_unmapped_variable", ]), 0)
    expect_equal(nrow(res$findings[res$findings$check_id == "row_missing_final_fields", ]), 0)
    expect_equal(nrow(res$findings[res$findings$check_id == "dataset_missing_merge_key", ]), 0)
    # the missing-column problem itself is still reported, just once, at parse time
    expect_equal(nrow(res$findings[res$findings$check_id == "parse_missing_columns", ]), 1)
  })
})

test_that("definition_orphan_variable: a final name absent from the definition is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(mapping_row(
      final_variable_name = "NotInDefinition_E4", final_data_type = "continuous", source_type = "derived"
    ), filename = "ARIC_Exam_4_orphan.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    f <- res$findings[res$findings$check_id == "definition_orphan_variable", ]
    expect_equal(nrow(f), 1)
    expect_equal(f$severity, "error")
  })
})

test_that("definition_orphan_variable does not fire for helper/merge_key rows with a stray final name", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, catalog_row())
    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht000001.v2.p1", variable_accession = "phv00000001.v2.p1",
      variable_name = "FOO", final_variable_name = "not_a_target", source_type = "helper"
    ), filename = "ARIC_Exam_4_helper.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    expect_equal(nrow(res$findings[res$findings$check_id == "definition_orphan_variable", ]), 0)
  })
})

test_that("definition_uncovered_variable: an exam-expanded target with no row warns", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(mapping_row(
      final_variable_name = "Sex", final_data_type = "categorical", source_type = "derived"
    ), filename = "ARIC_Exam_4_gaps.csv")
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)

    f <- res$findings[res$findings$check_id == "definition_uncovered_variable", ]
    expect_setequal(
      sub(".*'(.+)'.*", "\\1", f$message),
      c("Age_E4", "SBP_E4", "FG_E4", "Prior_dx")
    )
    expect_true(all(f$severity == "warning"))
  })
})

test_that("row_duplicate_final_name: the same final name twice is an error on both rows", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical", source_type = "derived"),
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical", source_type = "derived"),
      filename = "ARIC_Exam_4_dup.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    f <- res$findings[res$findings$check_id == "row_duplicate_final_name", ]
    expect_equal(nrow(f), 2)
    expect_setequal(f$row, c(1, 2))
    expect_true(all(f$severity == "error"))
  })
})

test_that("row_duplicate_final_name does not fire across helper/merge_key rows sharing a blank name", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(source_type = "merge_key"),
      mapping_row(source_type = "merge_key"),
      filename = "ARIC_Exam_4_dup_blank.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    expect_equal(nrow(res$findings[res$findings$check_id == "row_duplicate_final_name", ]), 0)
  })
})

test_that("row_invalid_r_name: catches a leading-digit name and a leading-space name", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "2hrG_E4", final_data_type = "continuous", source_type = "derived"),
      mapping_row(final_variable_name = " Reported_T2D_EX", final_data_type = "categorical", source_type = "derived"),
      filename = "ARIC_Exam_4_badnames.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    f <- res$findings[res$findings$check_id == "row_invalid_r_name", ]
    expect_equal(nrow(f), 2)
    expect_true(all(f$severity == "error"))
    expect_match(f$message[f$row == 1], "2hrG_E4")
    expect_match(f$message[f$row == 2], "Reported_T2D_EX")
  })
})

test_that("row_invalid_r_name does not fire for a normal, valid name", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Age_E4", final_data_type = "continuous", source_type = "derived"),
      filename = "ARIC_Exam_4_validname.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    expect_equal(nrow(res$findings[res$findings$check_id == "row_invalid_r_name", ]), 0)
  })
})

test_that("row_note_flagged: CAUTION/verify/DO NOT USE notes warn", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical", source_type = "derived",
                  note = "CAUTION: check this"),
      mapping_row(final_variable_name = "Age_E4", final_data_type = "continuous", source_type = "derived",
                  note = "please verify units"),
      mapping_row(final_variable_name = "SBP_E4", final_data_type = "continuous", source_type = "derived",
                  note = "DO NOT USE without review"),
      mapping_row(final_variable_name = "FG_E4", final_data_type = "continuous", source_type = "derived",
                  note = "ordinary note, nothing to see here"),
      filename = "ARIC_Exam_4_notes.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    f <- res$findings[res$findings$check_id == "row_note_flagged", ]
    expect_equal(nrow(f), 3)
    expect_setequal(f$row, c(1, 2, 3))
    expect_true(all(f$severity == "warning"))
  })
})

test_that("definition checks are skipped with an info finding when the exam can't be determined", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "not_in_definition_at_all", source_type = "derived"),
      filename = "no_exam_here.csv"
    )
    parsed <- parse_mapping_csv(path)
    expect_true(is.na(parsed$exam))
    res <- validate_mapping(parsed, test_mapping_definition(), con = con)
    expect_equal(nrow(res$findings[res$findings$check_id == "definition_orphan_variable", ]), 0)
    expect_equal(nrow(res$findings[res$findings$check_id == "definition_uncovered_variable", ]), 0)
    expect_equal(nrow(res$findings[res$findings$check_id == "definition_checks_skipped", ]), 1)
  })
})

test_that("study_accession restricts the catalog lookup to one study", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    build_test_catalog(con, rbind(
      catalog_row("phv00000001.v1.p1", "pht000001.v1.p1", study_accession = "phs111111.v1.p1", var_name = "FOO"),
      catalog_row("phv00000002.v1.p1", "pht000002.v1.p1", study_accession = "phs222222.v1.p1", var_name = "BAR")
    ))
    path <- write_mapping_fixture(mapping_row(
      dataset_accession = "pht000001.v1.p1", variable_accession = "phv00000001.v1.p1",
      variable_name = "FOO", final_variable_name = "X_E4", final_data_type = "continuous",
      source_type = "dbgap_variable"
    ), filename = "ARIC_Exam_4_study_scoped.csv")

    res_scoped <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con, study_accession = "phs111111.v1.p1")
    expect_equal(nrow(res_scoped$findings[res_scoped$findings$check_id == "catalog_variable_missing", ]), 0)

    res_other <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con, study_accession = "phs222222.v1.p1")
    expect_equal(nrow(res_other$findings[res_other$findings$check_id == "catalog_variable_missing", ]), 1)
  })
})

# ---- category checks (milestone 10, D14/D15) --------------------------

categorized_validate_definition <- function() {
  def <- test_mapping_definition()
  def$variables[[1]]$category <- "Demographic_variables" # Sex
  def$variables[[2]]$category <- "Demographic_variables" # Age_EX
  def$variables[[3]]$category <- "Cardio_variables"      # SBP_EX
  # FG_EX and Prior_dx stay uncategorized
  def
}

test_that("check_category_known: an unknown mapping category is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                  source_type = "not_available", category = "Made_up_category"),
      filename = "test_Exam_4.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), categorized_validate_definition(), con = con)
    finding <- res$findings[res$findings$check_id == "category_unknown", ]
    expect_equal(nrow(finding), 1)
    expect_equal(finding$severity, "error")
    expect_match(finding$message, "Made_up_category")
    expect_match(finding$message, "Demographic_variables") # lists the known ones
    expect_false(res$valid)
  })
})

test_that("check_category_known: any category claim against an uncategorized definition is an error", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                  source_type = "not_available", category = "Demographic_variables"),
      filename = "test_Exam_4.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), test_mapping_definition(), con = con)
    finding <- res$findings[res$findings$check_id == "category_unknown", ]
    expect_equal(nrow(finding), 1)
    expect_match(finding$message, "no categorized variables")
  })
})

test_that("check_category_known: user rows claiming the core category are rejected, auto rows pass (D15)", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    def <- categorized_validate_definition()
    def$variables[[5]]$category <- CORE_CATEGORY_NAME # Prior_dx stands in for a core var

    user_path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Prior_dx", final_data_type = "categorical",
                  source_type = "constant", category = CORE_CATEGORY_NAME),
      filename = "test_Exam_4.csv"
    )
    res <- validate_mapping(parse_mapping_csv(user_path), def, con = con)
    finding <- res$findings[res$findings$check_id == "category_core_user_supplied", ]
    expect_equal(nrow(finding), 1)
    expect_equal(finding$severity, "error")
    expect_match(finding$message, "auto-generated")

    auto_path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Prior_dx", final_data_type = "categorical",
                  source_type = "constant", category = CORE_CATEGORY_NAME,
                  note = paste0(CORE_MAPPING_NOTE, ': constant "x"')),
      filename = "test_Exam_4.csv"
    )
    res2 <- validate_mapping(parse_mapping_csv(auto_path), def, con = con)
    expect_equal(nrow(res2$findings[res2$findings$check_id == "category_core_user_supplied", ]), 0)
  })
})

test_that("coverage of a categorized definition reads per category, not per variable (milestone 10)", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    # maps Sex (Demographic 1/2), nothing in Cardio (0/1); FG_E4/Prior_dx uncategorized
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                  source_type = "not_available", category = "Demographic_variables"),
      filename = "test_Exam_4.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), categorized_validate_definition(), con = con)

    per_category <- res$findings[res$findings$check_id == "category_uncovered", ]
    expect_true(any(grepl("Demographic_variables: 1/2 variables mapped .*Age_E4", per_category$message)))
    expect_true(any(grepl("Cardio_variables: 0/1 variables mapped", per_category$message)))

    # categorized variables get NO per-variable warnings; uncategorized ones keep them
    per_variable <- res$findings[res$findings$check_id == "definition_uncovered_variable", ]
    expect_false(any(grepl("Age_E4|SBP_E4", per_variable$message)))
    expect_true(any(grepl("FG_E4", per_variable$message)))
    expect_true(any(grepl("Prior_dx", per_variable$message)))
  })
})

test_that("the core category never appears in category coverage gaps (D15)", {
  with_temp_catalog({
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    def <- categorized_validate_definition()
    def$variables[[5]]$category <- CORE_CATEGORY_NAME # Prior_dx, unmapped
    path <- write_mapping_fixture(
      mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                  source_type = "not_available", category = "Demographic_variables"),
      filename = "test_Exam_4.csv"
    )
    res <- validate_mapping(parse_mapping_csv(path), def, con = con)
    per_category <- res$findings[res$findings$check_id == "category_uncovered", ]
    expect_false(any(grepl(CORE_CATEGORY_NAME, per_category$message)))
  })
})
