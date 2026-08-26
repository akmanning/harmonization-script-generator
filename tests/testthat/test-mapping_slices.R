# Category mapping slices + composition (milestone 10, D14/D15):
# core_mapping_rows, compose_mapping_entry, mapping_entry_insert_row.

# a composed study definition (core auto-included) for slice tests
composed_test_definition <- function() {
  categories_dir <- testthat::test_path("..", "..", "inst", "harmonizations", "categories")
  compose_definitions(
    list(
      file.path(categories_dir, "variable_category_Demographic_variables.yaml"),
      file.path(categories_dir, "variable_category_Glycemic_variables.yaml")
    ),
    name = "Slice_Test_Study", version = "1"
  )
}

demographic_slice_csv <- function(dir = tempdir()) {
  path <- file.path(dir, "ministudy_exam4_Demographic_variables.csv")
  readr::write_csv(rbind(
    mapping_row(final_variable_name = "Sex", final_data_type = "categorical",
                source_type = "not_available"),
    mapping_row(final_variable_name = "Age_E4", final_data_type = "continuous",
                source_type = "not_available")
  ), path, na = "")
  path
}

glycemic_slice_csv <- function(dir = tempdir()) {
  path <- file.path(dir, "ministudy_exam4_Glycemic_variables.csv")
  readr::write_csv(
    mapping_row(final_variable_name = "HbA1c_E4", final_data_type = "continuous",
                source_type = "not_available"),
    path, na = ""
  )
  path
}

slice_from <- function(path, definition) {
  parsed <- parse_mapping_csv(path)
  list(name = basename(path), path = path, parsed = parsed,
       validation = validate_mapping(parsed, definition))
}

test_that("core_mapping_rows builds the D15 rows from the project config", {
  expect_equal(nrow(core_mapping_rows(NULL, 4)), 0)

  rows <- core_mapping_rows(aric_config(), 4)
  expect_equal(names(rows), MAPPING_CSV_COLUMNS)
  expect_identical(
    rows$final_variable_name,
    c("Cohort", "Cohort_Phase", "Cohort_ID", "dbGaP_Subject_ID", "Subject_ID")
  )
  expect_identical(rows$source_type, c(rep("constant", 3), rep("merge_key", 2)))
  expect_true(all(rows$category == CORE_CATEGORY_NAME))
  expect_true(all(startsWith(rows$note, CORE_MAPPING_NOTE)))
  # the linkage rows point at the configured linkage dataset's subject-ID column
  expect_equal(rows$dataset_accession[4], "pht001440.v7.p3")
  expect_equal(rows$variable_name[4], "SUBJECT_ID")
  expect_match(rows$note[1], 'constant "ARIC"')
})

test_that("mapping_slice_key maps NA categories to the uncategorized slice", {
  expect_equal(mapping_slice_key(list(category = NA_character_)), UNCATEGORIZED_SLICE)
  expect_equal(mapping_slice_key(list()), UNCATEGORIZED_SLICE)
  expect_equal(mapping_slice_key(list(category = "Glycemic_variables")), "Glycemic_variables")
})

test_that("a single uncategorized slice passes through compose untouched (legacy regression)", {
  with_temp_catalog({
    definition <- v17_definition()
    entry_in <- mapping_state_entry(definition = definition)
    entry <- compose_mapping_entry(entry_in$slices, definition, aric_config(), "4")

    # the entry path IS the uploaded file: generation stays byte-identical
    expect_identical(entry$path, entry_in$path)
    expect_identical(entry$name, entry_in$name)
    expect_identical(entry$parsed$data, entry_in$parsed$data)
    # no auto core rows sneak into the legacy workflow
    expect_false(any(grepl(CORE_MAPPING_NOTE, entry$parsed$data$note, fixed = TRUE), na.rm = TRUE))
  })
})

test_that("category slices compose into one study mapping with core rows prepended (D15)", {
  with_temp_catalog({
    definition <- composed_test_definition()
    work_dir <- file.path(tempdir(), "slice_compose_test")
    dir.create(work_dir, showWarnings = FALSE)

    slices <- list(
      Demographic_variables = slice_from(demographic_slice_csv(work_dir), definition),
      Glycemic_variables = slice_from(glycemic_slice_csv(work_dir), definition)
    )
    entry <- compose_mapping_entry(slices, definition, aric_config(), "4", dir = work_dir)

    # core rows first, then the slices' rows in order
    expect_equal(
      entry$parsed$data$final_variable_name[1:5],
      c("Cohort", "Cohort_Phase", "Cohort_ID", "dbGaP_Subject_ID", "Subject_ID")
    )
    expect_equal(nrow(entry$parsed$data), 5 + 3)
    expect_setequal(names(entry$slices), c("Demographic_variables", "Glycemic_variables"))

    # the composed CSV on disk is the source of truth for generation
    expect_true(file.exists(entry$path))
    expect_equal(basename(entry$path), "composed_exam4.csv")
    on_disk <- parse_mapping_csv(entry$path)
    expect_equal(nrow(on_disk$data), nrow(entry$parsed$data))

    # composed validation: no unknown-category or duplicate errors; coverage
    # reads per category ("category X: n/m variables mapped")
    findings <- entry$validation$findings
    expect_false(any(findings$check_id %in% c("category_unknown", "category_core_user_supplied")))
    uncovered <- findings[findings$check_id == "category_uncovered", ]
    expect_true(any(grepl("Demographic_variables: 2/4", uncovered$message)))
    # the core category never reports gaps
    expect_false(any(grepl(CORE_CATEGORY_NAME, uncovered$message)))
  })
})

test_that("without a project config the composed mapping simply has no core rows", {
  with_temp_catalog({
    definition <- composed_test_definition()
    work_dir <- file.path(tempdir(), "slice_noconfig_test")
    dir.create(work_dir, showWarnings = FALSE)
    slices <- list(Demographic_variables = slice_from(demographic_slice_csv(work_dir), definition))
    entry <- compose_mapping_entry(slices, definition, NULL, "4", dir = work_dir)
    expect_equal(nrow(entry$parsed$data), 2)
    expect_false("Cohort" %in% entry$parsed$data$final_variable_name)
  })
})

test_that("mapping_entry_insert_row appends to a legacy entry exactly as before", {
  with_temp_catalog({
    definition <- v17_definition()
    entry <- mapping_state_entry(definition = definition)
    n_before <- nrow(entry$parsed$data)

    row <- mapping_row(final_variable_name = "PBF_E4", final_data_type = "continuous",
                       source_type = "not_available")
    row$category <- NA_character_
    updated <- mapping_entry_insert_row(entry, row[, MAPPING_CSV_COLUMNS], definition, aric_config())

    expect_identical(updated$path, entry$path) # same working file
    expect_equal(nrow(updated$parsed$data), n_before + 1)
    expect_equal(utils::tail(updated$parsed$data$final_variable_name, 1), "PBF_E4")
  })
})

test_that("mapping_entry_insert_row creates an uncategorized slice on a composed entry", {
  with_temp_catalog({
    definition <- composed_test_definition()
    work_dir <- file.path(tempdir(), "slice_insert_test")
    dir.create(work_dir, showWarnings = FALSE)
    slices <- list(Glycemic_variables = slice_from(glycemic_slice_csv(work_dir), definition))
    entry <- compose_mapping_entry(slices, definition, aric_config(), "4", dir = work_dir)

    row <- mapping_row(final_variable_name = "FG_E4", final_data_type = "continuous",
                       source_type = "not_available")
    row$category <- NA_character_
    updated <- mapping_entry_insert_row(entry, row[, MAPPING_CSV_COLUMNS], definition, aric_config())

    expect_setequal(names(updated$slices), c("Glycemic_variables", UNCATEGORIZED_SLICE))
    expect_true("FG_E4" %in% updated$parsed$data$final_variable_name)
    expect_true(file.exists(updated$slices[[UNCATEGORIZED_SLICE]]$path))
  })
})

test_that("state_revalidate_mappings recomposes with the current definition and config", {
  with_temp_catalog({
    definition <- composed_test_definition()
    work_dir <- file.path(tempdir(), "slice_revalidate_test")
    dir.create(work_dir, showWarnings = FALSE)
    slices <- list(Demographic_variables = slice_from(demographic_slice_csv(work_dir), definition))

    state <- shiny::isolate({
      state <- app_state()
      state$definition(definition)
      entry <- compose_mapping_entry(slices, definition, NULL, "4", dir = work_dir)
      state$mappings(list("4" = entry))
      expect_false("Cohort" %in% entry$parsed$data$final_variable_name)

      # applying a config later brings the core rows in on recompose
      state$config(aric_config())
      state_revalidate_mappings(state)
      expect_true("Cohort" %in% state$mappings()[["4"]]$parsed$data$final_variable_name)
      state
    })
  })
})
