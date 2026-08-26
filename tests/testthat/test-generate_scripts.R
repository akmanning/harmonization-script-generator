# End-to-end generation from the shipped ARIC reference project
# (inst/examples/ARIC): mapping CSV + config.yaml + rules.yaml against the
# TOPMed prediabetes v1.7 definition.

aric_example <- function(name) system.file("examples", "ARIC", name, package = "hsgen")

test_that("generate_scripts writes the full artifact set for ARIC exam 4", {
  out_dir <- tempfile("gen_aric_")
  definition <- read_definition(
    system.file("harmonizations", "topmed_prediabetes_v1.7.yaml", package = "hsgen")
  )
  rules <- read_rules(aric_example("rules.yaml"))
  config <- read_project_config(aric_example("config.yaml"))

  result <- generate_scripts(
    mapping_paths = aric_example("ARIC_Exam_4_dbGaP_variables_revised_AUG2026.csv"),
    definition = definition, rules = rules, config = config,
    out_dir = out_dir, exams = 4
  )

  expected <- c(
    "functions.R", "README.md",
    "ARIC_Exam4_extraction.Rmd", "ARIC_Exam4_cleaning.Rmd",
    "ARIC_Exam4_raw_datadictionary_AMB_AUG2026.csv",
    "ARIC_Exam4_output_datadictionary_AMB_AUG2026.csv"
  )
  expect_setequal(basename(result$files), expected)
  expect_true(all(file.exists(result$files)))

  extraction <- readLines(file.path(out_dir, "ARIC_Exam4_extraction.Rmd"))
  extraction_text <- paste(extraction, collapse = "\n")
  # every exam-4 dataset with extractable rows appears (incl. the prior-exam
  # DERIVE13/DERIVE37 helper pulls)
  for (pht in c("pht012813.v2.p3", "pht004146.v4.p3", "pht004136.v4.p3",
                "pht004035.v4.p3", "pht004124.v4.p3", "pht004195.v4.p3",
                "pht004095.v4.p3", "pht004063.v4.p3", "pht004064.v4.p3")) {
    expect_match(extraction_text, pht, fixed = TRUE)
  }
  # the linkage dataset is handled by the linkage chunk, not the dataset loop
  expect_match(extraction_text, "pht001440.v7.p3.ARIC_Subject.MULTI.txt.gz", fixed = TRUE)
  expect_no_match(extraction_text, "df_pht001440", fixed = TRUE)
  # helper renames resolved from the exam-4 rules (PHXB6F/PHXB6G feed CA_E4)
  expect_match(extraction_text, "`PHXB6F_derive_CA_E4` = `PHXB6F`", fixed = TRUE)
  expect_match(extraction_text, "`PHXB6G_derive_CA_E4` = `PHXB6G`", fixed = TRUE)
  # helper renames resolved from the note's *_derive_* token (prior-exam pulls)
  expect_match(extraction_text,
               "`DIABTS03_derive_Prior_exam_diabetes_diagnosis` = `DIABTS03`", fixed = TRUE)
  expect_match(extraction_text,
               "`DIABTS34_derive_Prior_exam_diabetes_diagnosis` = `DIABTS34`", fixed = TRUE)

  cleaning_text <- paste(readLines(file.path(out_dir, "ARIC_Exam4_cleaning.Rmd")), collapse = "\n")
  # variable blocks in v1.7 definition order, insulin D2 factor, blanking last
  expect_match(cleaning_text, "### T2D_treatment_E4", fixed = TRUE)
  expect_match(cleaning_text, "INS_E4 * 6.945", fixed = TRUE)
  expect_match(cleaning_text, "## Blanking rules", fixed = TRUE)
  expect_match(cleaning_text, "T1D_E4 == 1 | SDM_E4 == 1 | AGE_lt_25_E4 == 1 | PRG_E4 == 1", fixed = TRUE)
  expect_match(cleaning_text, "attendance_mode: keep_all", fixed = TRUE)
  expect_match(cleaning_text, "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}", fixed = TRUE)

  # the prior-exam composite's inputs are now pulled as DERIVE13/DERIVE37
  # helpers, so Prior_exam_diabetes_diagnosis compiles clean; only the _gly
  # variant (whose glycemic-derived inputs are a documented later step)
  # remains flagged
  gaps <- result$findings[result$findings$check_id == "rule_input_unknown", ]
  expect_false("Prior_exam_diabetes_diagnosis" %in% gaps$column)
  expect_true("Prior_exam_diabetes_diagnosis_gly" %in% gaps$column)

  # output data dictionary covers all 41 definition variables in order
  output_dd <- utils::read.csv(file.path(out_dir, "ARIC_Exam4_output_datadictionary_AMB_AUG2026.csv"))
  expect_equal(nrow(output_dd), length(definition$variables))
  expect_equal(output_dd$variable[1:6],
               c("Cohort", "Cohort_Phase", "Study_Site", "dbGaP_Subject_ID", "Subject_ID", "Cohort_ID"))
  ins <- output_dd[output_dd$variable == "INS_E4", ]
  expect_match(ins$transformation, "6.945", fixed = TRUE)

  readme <- paste(readLines(file.path(out_dir, "README.md")), collapse = "\n")
  expect_match(readme, "Run order", fixed = TRUE)
  expect_match(readme, "data_mode", fixed = TRUE)
  expect_match(readme, "keep_all", fixed = TRUE)
})

test_that("generate_scripts filters by exam and flags un-inferable filenames", {
  out_dir <- tempfile("gen_skip_")
  definition <- test_generation_definition()
  config <- test_project_config()

  bad_path <- file.path(tempdir(), "no_exam_number.csv")
  readr::write_csv(test_generation_mapping(), bad_path, na = "")

  result <- generate_scripts(
    mapping_paths = bad_path, definition = definition, rules = NULL,
    config = config, out_dir = out_dir
  )
  expect_true(any(result$findings$check_id == "generation_exam_unknown"))
  expect_false(any(grepl("_extraction\\.Rmd$", result$files)))
})

test_that("build_raw_data_dictionary lists every extracted column and enriches from the catalog", {
  with_temp_catalog({
    ingest_sample_study()
    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con), add = TRUE)

    mapping <- test_generation_mapping()
    config <- test_project_config()
    plan <- extraction_plan(mapping, config, exam = 1, rules = test_generation_rules())
    dd <- build_raw_data_dictionary(mapping, plan, con = con)

    expect_setequal(
      dd$VARNAMEFINAL[dd$dataset_accession == "pht004063.v4.p3"],
      c("Subject_ID", "Sex", "Age_E1", "BMI_E1", "Fast_E1", "GLU_E1", "DIABTS03_derive_FG_E1")
    )
    bmi <- dd[dd$VARNAME == "BMI01", ]
    expect_equal(bmi$VARNAMEFINAL, "BMI_E1")
    expect_match(bmi$VARDESC, "", fixed = TRUE)
    expect_equal(bmi$TYPE, "decimal")
  })
})
