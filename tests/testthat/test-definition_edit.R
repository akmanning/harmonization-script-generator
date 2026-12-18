# Target-editor definition CRUD helpers (definition_edit.R).

fake_detail <- function(var_name = "BMI01", type = "decimal", units = "Kg/(m2)",
                        description = "Body mass index", enums = NULL,
                        dataset_description = "Anthropometry") {
  list(
    variable = data.frame(
      phv_id = "phv00203163.v4.p3", phv_base = "phv00203163",
      dataset_accession = "pht004032.v4", dataset_name = "ANTA",
      dataset_description = dataset_description,
      study_accession = "phs000280.v9.p3",
      var_name = var_name, description = description, type = type, units = units,
      stringsAsFactors = FALSE
    ),
    enums = enums
  )
}

test_that("definition_new builds a valid-shaped skeleton", {
  def <- definition_new("Test_Harm", "0.1", contacts = "a@b.org")
  expect_equal(def$harmonization$name, "Test_Harm")
  expect_equal(def$harmonization$version, "0.1")
  expect_equal(def$harmonization$visit_placeholder, "_EX")
  expect_equal(def$variables, list())
  # empty variable list is the one remaining validation failure by design
  errors <- validate_definition(def)$errors
  expect_true(any(grepl("variables", errors)))
})

test_that("definition_upsert_variable appends, replaces, and rejects duplicates", {
  def <- definition_new("T", "1")
  def <- definition_upsert_variable(def, list(name = "Sex", type = "categorical"))
  def <- definition_upsert_variable(def, list(name = "Age_EX", type = "continuous", exam_specific = TRUE))
  expect_equal(vapply(def$variables, `[[`, character(1), "name"), c("Sex", "Age_EX"))

  def <- definition_upsert_variable(def, list(name = "Sex", type = "categorical",
                                              coding = list("1" = "male", "2" = "female")), index = 1)
  expect_equal(def$variables[[1]]$coding[["1"]], "male")

  expect_error(definition_upsert_variable(def, list(name = "Sex", type = "categorical")), "already has")
  expect_error(definition_upsert_variable(def, list(name = "Age_EX", type = "continuous"), index = 1), "already has")
  expect_error(definition_upsert_variable(def, list(name = "", type = "categorical")), "name")
  expect_error(definition_upsert_variable(def, list(name = "X", type = NULL)), "type")
  expect_error(definition_upsert_variable(def, list(name = "X", type = "categorical"), index = 9), "index")
})

test_that("definition_remove_variable and definition_move_variable reorder correctly", {
  def <- definition_new("T", "1")
  for (nm in c("A", "B", "C")) def <- definition_upsert_variable(def, list(name = nm, type = "string"))

  moved <- definition_move_variable(def, 3, -1)
  expect_equal(vapply(moved$variables, `[[`, character(1), "name"), c("A", "C", "B"))
  # clamped at the ends
  expect_equal(definition_move_variable(def, 1, -1), def)
  expect_equal(definition_move_variable(def, 3, 5)$variables[[3]]$name, "C")

  removed <- definition_remove_variable(def, 2)
  expect_equal(vapply(removed$variables, `[[`, character(1), "name"), c("A", "C"))
  expect_error(definition_remove_variable(def, 4), "index")
})

test_that("coding text round-trips through coding_text_to_list / coding_list_to_text", {
  coding <- coding_text_to_list("0 = No\n1 = Yes")
  expect_equal(coding, list("0" = "No", "1" = "Yes"))
  expect_equal(coding_list_to_text(coding), "0 = No\n1 = Yes")

  # ;-separated (CSV cell convention) also accepted
  expect_equal(coding_text_to_list("0 = No; 1 = Yes"), list("0" = "No", "1" = "Yes"))
  # free text stays a string (polymorphic coding)
  expect_equal(coding_text_to_list('e.g. "ARIC", "FHS"'), 'e.g. "ARIC", "FHS"')
  expect_null(coding_text_to_list("  "))
  expect_null(coding_text_to_list(NULL))
  expect_equal(coding_list_to_text(NULL), "")
})

test_that("seed_variable_from_detail builds a coded categorical from enums", {
  enums <- data.frame(code = c("0", "1", "T"), label = c("No", "Yes", ""),
                      count = c(519L, 15046L, 71L), stringsAsFactors = FALSE)
  v <- seed_variable_from_detail(fake_detail(var_name = "FAST0802", type = "integer, encoded value",
                                             units = NA_character_, enums = enums))
  expect_equal(v$name, "FAST0802")
  expect_equal(v$type, "categorical")
  expect_equal(v$coding, list("0" = "No", "1" = "Yes", "T" = "T")) # blank label falls back to the code
  expect_null(v$units)
})

test_that("seed_variable_from_detail builds a continuous variable with units", {
  v <- seed_variable_from_detail(fake_detail())
  expect_equal(v$name, "BMI01")
  expect_equal(v$type, "continuous")
  expect_equal(v$units, "Kg/(m2)")
  expect_equal(v$description, "Body mass index")
  expect_null(v$coding)
})

test_that("mapping_row_from_detail emits exactly the mapping CSV columns", {
  row <- mapping_row_from_detail(fake_detail(), final_variable_name = "BMI_E4",
                                 final_data_type = "continuous", cohort_label = "ARIC")
  expect_equal(names(row), MAPPING_CSV_COLUMNS)
  expect_equal(nrow(row), 1)
  expect_equal(row$variable_accession, "phv00203163.v4.p3")
  expect_equal(row$dataset_accession, "pht004032.v4")
  expect_equal(row$dataset_description, "Anthropometry")
  expect_equal(row$variable_name, "BMI01")
  expect_equal(row$final_variable_name, "BMI_E4")
  expect_equal(row$source_type, "dbgap_variable")
  expect_equal(row$accession, "phs000280.v9.p3")
  expect_equal(row$useTF, "TRUE")
})

test_that("definition_new_category builds a valid-shaped category skeleton (D8/D11)", {
  def <- definition_new_category("Lipid_variables", "1", label = "Lipids")
  expect_identical(definition_kind(def), "category")
  expect_equal(def$harmonization$category_name, "Lipid_variables")
  expect_equal(def$harmonization$label, "Lipids")
  expect_null(def$harmonization$name)
  expect_null(def$harmonization$output_file_pattern)
  expect_length(def$variables, 0)

  def$variables <- list(list(name = "HDL_EX", type = "continuous"))
  expect_true(validate_definition(def)$valid)
})

test_that("definition_filename is kind-aware (D12)", {
  study <- definition_new("TOPMed_Lipids", "0.1")
  expect_equal(definition_filename(study), "TOPMed_Lipids_v0.1.yaml")
  expect_equal(definition_filename(study, "csv"), "TOPMed_Lipids_v0.1.csv")

  category <- definition_new_category("Lipid_variables", "1")
  expect_equal(definition_filename(category), "variable_category_Lipid_variables.yaml")
  expect_equal(definition_filename(category, "csv"), "variable_category_Lipid_variables.csv")
})

test_that("derived_mapping_rows mirrors the ARIC multi-source convention (milestone 11)", {
  a <- fake_detail(var_name = "GTAA1AHM", description = "Time began drinking glucola")
  b <- fake_detail(var_name = "GTAA3AHM", description = "Time of 2 hour blood sample")
  b$variable$phv_id <- "phv00206625.v3.p3"

  rows <- derived_mapping_rows(list(a, b), final_variable_name = "TwohrG_E4",
                               final_data_type = "continuous", cohort_label = "ARIC",
                               category = "Glycemic_variables")
  expect_equal(names(rows), MAPPING_CSV_COLUMNS)
  expect_equal(nrow(rows), 3)

  # first the derived row: final metadata, blank sources, default note
  expect_equal(rows$source_type[1], "derived")
  expect_equal(rows$needs_derived[1], "Y")
  expect_equal(rows$final_variable_name[1], "TwohrG_E4")
  expect_true(is.na(rows$variable_accession[1]))
  expect_equal(rows$note[1], "Derived from GTAA1AHM, GTAA3AHM")

  # then one helper per source: full metadata, blank final fields, resolvable note
  expect_equal(rows$source_type[2:3], c("helper", "helper"))
  expect_equal(rows$variable_name[2:3], c("GTAA1AHM", "GTAA3AHM"))
  expect_true(all(rows$dataset_description[2:3] == "Anthropometry"))
  expect_true(all(is.na(rows$final_variable_name[2:3])))
  expect_equal(rows$note[2], "Input to derived TwohrG_E4; extracted as GTAA1AHM_derive_TwohrG_E4")
  expect_true(all(rows$category == "Glycemic_variables"))
})

test_that("derived_mapping_rows keeps a user note on the derived row", {
  rows <- derived_mapping_rows(list(fake_detail()), final_variable_name = "BMI_E4",
                               final_data_type = "continuous", note = "custom recode")
  expect_equal(rows$note[1], "custom recode")
})
