test_that("a well-formed mapping CSV parses with no findings", {
  path <- write_mapping_fixture(
    mapping_row(
      dataset_accession = "pht000001.v1.p1", variable_accession = "phv00000001.v1.p1",
      variable_name = "FOO", final_variable_name = "Foo_E4", final_data_type = "continuous",
      source_type = "dbgap_variable"
    ),
    filename = "ARIC_Exam_4_test.csv"
  )
  parsed <- parse_mapping_csv(path)
  expect_equal(names(parsed$data), MAPPING_CSV_COLUMNS)
  # a legacy 14-column file parses cleanly: category absent is an info
  # finding, never an error (D14)
  expect_equal(parsed$columns_present, setdiff(MAPPING_CSV_COLUMNS, "category"))
  expect_equal(parsed$encoding, "UTF-8")
  expect_equal(parsed$findings$check_id, "parse_no_category")
  expect_equal(parsed$findings$severity, "info")
  expect_true(is.na(parsed$category))
  expect_true(all(is.na(parsed$data$category)))
})

test_that("missing required columns are reported and filled with NA", {
  path <- file.path(tempdir(), "no_source_type.csv")
  readr::write_csv(data.frame(
    accession = "phs999999.v1.p1", cohort_label = "TEST",
    dataset_accession = NA, dataset_name = NA, dataset_description = NA,
    variable_accession = NA, variable_name = NA, variable_description = NA,
    useTF = "TRUE", needs_derived = "N",
    final_variable_name = "Foo", final_data_type = "continuous",
    stringsAsFactors = FALSE
  ), path, na = "")

  parsed <- parse_mapping_csv(path, exam = 1)
  expect_equal(parsed$columns_present, setdiff(MAPPING_CSV_COLUMNS, c("source_type", "note", "category")))
  expect_true(all(is.na(parsed$data$source_type)))
  expect_true(all(is.na(parsed$data$note)))

  finding <- parsed$findings[parsed$findings$check_id == "parse_missing_columns", ]
  expect_equal(nrow(finding), 1)
  expect_equal(finding$severity, "error")
  expect_match(finding$message, "source_type")
  expect_match(finding$message, "note")
})

test_that("an invalid source_type value is flagged with its row and column", {
  path <- write_mapping_fixture(
    mapping_row(final_variable_name = "A", source_type = "dbgap_variable"),
    mapping_row(final_variable_name = "B", source_type = "bogus_type"),
    mapping_row(final_variable_name = "C", source_type = NA_character_)
  )
  parsed <- parse_mapping_csv(path, exam = 1)
  finding <- parsed$findings[parsed$findings$check_id == "parse_invalid_source_type", ]
  expect_equal(nrow(finding), 1)
  expect_equal(finding$severity, "error")
  expect_equal(finding$row, 2)
  expect_equal(finding$column, "source_type")
  expect_match(finding$message, "bogus_type")
})

test_that("(legacy fixture) a Windows-1252 file is detected, warned on, and decoded correctly", {
  path <- test_path("..", "fixtures", "legacy_mappings", "ARIC_Exam_1_dbGaP_variables_AMB_MAR_2025.csv")
  parsed <- parse_mapping_csv(path)
  expect_equal(toupper(parsed$encoding), "WINDOWS-1252")

  finding <- parsed$findings[parsed$findings$check_id == "parse_non_utf8_encoding", ]
  expect_equal(nrow(finding), 1)
  expect_equal(finding$severity, "warning")

  # the 0x85 byte that made the file non-UTF-8 is a Windows-1252 ellipsis;
  # decoding with the detected encoding should render it as "…", not mangle it
  expect_match(parsed$data$variable_description, "De-identified ARIC subject ID… look in this file", all = FALSE)
})

test_that("(legacy fixture) a pure-ASCII file gets no encoding warning", {
  path <- test_path("..", "fixtures", "legacy_mappings", "ARIC_Exam_4_dbGaP_variables_AMB_MAR_2025.csv")
  parsed <- parse_mapping_csv(path)
  expect_equal(parsed$encoding, "UTF-8")
  expect_equal(nrow(parsed$findings[parsed$findings$check_id == "parse_non_utf8_encoding", ]), 0)
})

test_that("trailing wholly-blank rows are stripped but interior ones are kept", {
  path <- file.path(tempdir(), "trailing_blank.csv")
  lines <- c(
    paste(MAPPING_CSV_COLUMNS, collapse = ","),
    "phs1,C,,,,,,,,,,,,,",
    ",,,,,,,,,,,,,,",
    "phs1,C,,,,,,,,,B,,,,",
    ",,,,,,,,,,,,,,",
    ",,,,,,,,,,,,,,"
  )
  writeLines(lines, path)
  parsed <- parse_mapping_csv(path, exam = 1)
  expect_equal(nrow(parsed$data), 3)
  expect_true(is.na(parsed$data$final_variable_name[2]))
})

test_that("the exam number is inferred from the filename when not supplied", {
  path <- write_mapping_fixture(mapping_row(), filename = "ARIC_Exam_6_whatever.csv")
  expect_equal(parse_mapping_csv(path)$exam, 6)

  path2 <- write_mapping_fixture(mapping_row(), filename = "no_exam_token.csv")
  expect_true(is.na(parse_mapping_csv(path2)$exam))
})

test_that("an explicit exam argument overrides filename inference", {
  path <- write_mapping_fixture(mapping_row(), filename = "ARIC_Exam_6_whatever.csv")
  expect_equal(parse_mapping_csv(path, exam = 2)$exam, 2)
})

test_that("leading/trailing whitespace in cell values is preserved, not silently trimmed", {
  path <- file.path(tempdir(), "whitespace.csv")
  readr::write_csv(mapping_row(final_variable_name = " Reported_T2D_EX", final_data_type = "categorical"), path, na = "")
  parsed <- parse_mapping_csv(path, exam = 1)
  expect_equal(parsed$data$final_variable_name, " Reported_T2D_EX")
})

# ---- category resolution (milestone 10, D14) --------------------------

test_that("infer_category_from_filename matches only the exam<N>_<category>.csv convention", {
  expect_equal(infer_category_from_filename("ministudy_exam4_glycemic.csv"), "glycemic")
  expect_equal(infer_category_from_filename("mapping_template_exam2_Lipid_variables.csv"), "Lipid_variables")
  # legacy names (separator between 'Exam' and the number) stay uncategorized
  expect_true(is.na(infer_category_from_filename("ARIC_Exam_4_dbGaP_variables_revised_AUG2026.csv")))
  expect_true(is.na(infer_category_from_filename("composed_exam4.csv")))
  expect_true(is.na(infer_category_from_filename("mapping.csv")))
})

test_that("the filename convention fills the category when no column is present", {
  path <- write_mapping_fixture(
    mapping_row(final_variable_name = "HbA1c_E4", final_data_type = "continuous",
                source_type = "not_available"),
    filename = "ministudy_exam4_Glycemic_variables.csv"
  )
  parsed <- parse_mapping_csv(path)
  expect_equal(parsed$exam, 4L)
  expect_equal(parsed$category, "Glycemic_variables")
  expect_true(all(parsed$data$category == "Glycemic_variables"))
  # a resolvable category means no legacy-file info finding
  expect_false("parse_no_category" %in% parsed$findings$check_id)
})

test_that("an explicit category column wins over the filename (D14)", {
  path <- write_mapping_fixture(
    mapping_row(final_variable_name = "HbA1c_E4", final_data_type = "continuous",
                source_type = "not_available", category = "Anthropometry_variables"),
    filename = "ministudy_exam4_Glycemic_variables.csv"
  )
  parsed <- parse_mapping_csv(path)
  expect_equal(parsed$category, "Anthropometry_variables")
})

test_that("a multi-category file keeps its row values but has no single slice category", {
  path <- write_mapping_fixture(
    mapping_row(final_variable_name = "A", final_data_type = "continuous", category = "Cat_A"),
    mapping_row(final_variable_name = "B", final_data_type = "continuous", category = "Cat_B"),
    filename = "multi_Exam_4.csv"
  )
  parsed <- parse_mapping_csv(path)
  expect_true(is.na(parsed$category))
  expect_equal(parsed$data$category, c("Cat_A", "Cat_B"))
})

test_that("an explicit category argument overrides everything", {
  path <- write_mapping_fixture(
    mapping_row(final_variable_name = "A", final_data_type = "continuous"),
    filename = "ministudy_exam4_glycemic.csv"
  )
  parsed <- parse_mapping_csv(path, category = "Handpicked")
  expect_equal(parsed$category, "Handpicked")
  expect_true(all(parsed$data$category == "Handpicked"))
})
