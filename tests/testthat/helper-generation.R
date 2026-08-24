# Shared fixtures for the milestone-5 generation tests.

#' Source the generated-script runtime helpers (inst/templates/functions.R)
#' into a fresh environment
functions_env <- function() {
  env <- new.env(parent = globalenv())
  source(system.file("templates", "functions.R", package = "hsgen"), local = env)
  env
}

#' A minimal project configuration for generation tests (phs000280-shaped)
test_project_config <- function(dbgap_root = "gs://test-bucket/dbgap",
                                output_root = "gs://test-bucket/harmonization",
                                attendance_mode = "keep_all",
                                attendance_variable = NULL,
                                linkage = TRUE) {
  config <- list(
    project = list(
      cohort_label = "ARIC", phase_label = "N/A",
      study_accession = "phs000280.v9.p3",
      analyst = "AMB", date_string = "AUG2026"
    ),
    consent_groups = list(
      list(suffix = "c1", tag = "HMB-IRB"),
      list(suffix = "c2", tag = "DS-CVD-IRB")
    ),
    paths = list(
      dbgap_root = dbgap_root,
      output_root = output_root,
      raw_data_subdir = "raw_data",
      transformed_data_subdir = "transformed_data",
      dbgap_file_template = DEFAULT_DBGAP_FILE_TEMPLATE
    ),
    linkage = if (linkage) list(
      dataset_accession = "pht001440.v7.p3",
      dataset_name = "ARIC_Subject",
      file_template = "{phs}.{v}.{p}.c1/{phs}.{v}.{pht}.{p}.MULTI.txt.gz",
      subject_id_column = "SUBJECT_ID",
      dbgap_id_column = "dbGaP_Subject_ID"
    ),
    attendance = list(mode = attendance_mode, variable = attendance_variable)
  )
  config
}

#' A small mapping over the two paired fixture datasets (ANTA + DERIVE13),
#' using real phs000280.v9.p3 VARNAMEs and accessions, for exam 1
test_generation_mapping <- function() {
  rbind(
    mapping_row(
      dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
      variable_accession = "phv00204812.v4.p3", variable_name = "SUBJECT_ID",
      needs_derived = "M", final_data_type = "character", source_type = "merge_key"
    ),
    mapping_row(
      dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
      variable_accession = "phv00204711.v3.p3", variable_name = "GENDER",
      final_variable_name = "Sex", final_data_type = "categorical", source_type = "dbgap_variable"
    ),
    mapping_row(
      dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
      variable_accession = "phv00204712.v3.p3", variable_name = "V1AGE01",
      final_variable_name = "Age_E1", final_data_type = "continuous", source_type = "dbgap_variable"
    ),
    mapping_row(
      dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
      variable_accession = "phv00204719.v3.p3", variable_name = "BMI01",
      final_variable_name = "BMI_E1", final_data_type = "continuous", source_type = "dbgap_variable"
    ),
    mapping_row(
      dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
      variable_accession = "phv00204732.v3.p3", variable_name = "FAST0802",
      final_variable_name = "Fast_E1", final_data_type = "categorical", source_type = "dbgap_variable"
    ),
    mapping_row(
      dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
      variable_accession = "phv00204730.v3.p3", variable_name = "GLUCOS01",
      final_variable_name = "GLU_E1", final_data_type = "continuous", source_type = "dbgap_variable"
    ),
    mapping_row(
      dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
      variable_accession = "phv00204753.v3.p3", variable_name = "DIABTS03",
      needs_derived = "Y", source_type = "helper",
      note = "Input to FG exclusion; extracted as DIABTS03_derive_FG_E1"
    ),
    mapping_row(
      dataset_accession = "pht004032.v4.p3", dataset_name = "ANTA",
      variable_accession = "phv00203163.v4.p3", variable_name = "SUBJECT_ID",
      needs_derived = "M", final_data_type = "character", source_type = "merge_key"
    ),
    mapping_row(
      dataset_accession = "pht004032.v4.p3", dataset_name = "ANTA",
      variable_accession = "phv00203159.v3.p3", variable_name = "ANTA07A",
      final_variable_name = "WC_E1", final_data_type = "continuous", source_type = "dbgap_variable"
    ),
    mapping_row(
      final_variable_name = "FG_E1", final_data_type = "continuous",
      needs_derived = "Y", source_type = "derived",
      note = "GLU_E1 where Fast_E1 = 1, else NA"
    ),
    mapping_row(
      final_variable_name = "Cohort", final_data_type = "string",
      source_type = "constant", note = 'Constant "ARIC"'
    ),
    mapping_row(
      final_variable_name = "HbA1c_E1", final_data_type = "continuous",
      source_type = "not_available", note = "Not measured at V1"
    )
  )
}

#' The matching small harmonization definition
test_generation_definition <- function() {
  list(
    harmonization = list(
      name = "Test_Mini", version = "0.1", label = "Mini",
      output_file_pattern = "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}",
      visit_placeholder = "_EX",
      missing_codes = list(categorical = "-9", continuous = NA)
    ),
    variables = list(
      list(name = "Cohort", type = "string", exam_specific = FALSE, description = "Cohort label"),
      list(name = "dbGaP_Subject_ID", type = "character", exam_specific = FALSE),
      list(name = "Subject_ID", type = "character", exam_specific = FALSE),
      list(
        name = "Sex", type = "categorical", exam_specific = FALSE,
        coding = list(`1` = "male", `2` = "female")
      ),
      list(name = "Age_EX", type = "continuous", exam_specific = TRUE, units = "years"),
      list(name = "BMI_EX", type = "continuous", exam_specific = TRUE, units = "kg/m2"),
      list(name = "WC_EX", type = "continuous", exam_specific = TRUE, units = "cm"),
      list(
        name = "Fast_EX", type = "categorical", exam_specific = TRUE,
        coding = list(`0` = "No", `1` = "Yes")
      ),
      list(name = "GLU_EX", type = "continuous", exam_specific = TRUE, units = "mg/dL"),
      list(
        name = "FG_EX", type = "continuous", exam_specific = TRUE, units = "mg/dL",
        tags = list("fasting_dependent"),
        derivation = list(
          rule = "conditional_value", value_from = "GLU_EX",
          conditions = list("Fast_EX == 1"), `else` = NA
        )
      ),
      list(name = "HbA1c_EX", type = "continuous", exam_specific = TRUE, units = "%")
    ),
    blanking_rules = list(
      list(when = "Fast_EX == 0", set_na = list(list(group = "fasting_dependent")))
    )
  )
}

#' The matching rules file (exam 1)
test_generation_rules <- function() {
  list(exams = list(`1` = list(
    Cohort = list(rule = "constant", value = "ARIC"),
    Sex = list(rule = "recode_sex", input = "Sex", mapping = list(M = "1", F = "2")),
    Fast_E1 = list(
      rule = "map_values", input = "Fast_E1",
      mapping = list(T = "-9"), na_to = "-9"
    ),
    FG_E1 = list(
      rule = "conditional_value", value_from = "GLU_E1", type = "continuous",
      conditions = list("Fast_E1 == 1")
    )
  )))
}

#' Ingest the phs000280 sample XMLs into the active temp catalog
ingest_sample_study <- function() {
  ingest_study(fixture_dir(), "phs000280.v9.p3", source = "local")
}

#' Run a generated Rmd's code (via knitr::purl) with an injected params list
#'
#' purl() emits a `params <- list(<defaults>)` assignment at the top; that
#' expression is dropped so the injected params (the test's local-mode paths)
#' take effect, exactly like `rmarkdown::render(..., params = ...)` would.
run_generated_rmd <- function(rmd_path, params, workdir) {
  script <- tempfile(fileext = ".R")
  knitr::purl(rmd_path, output = script, quiet = TRUE, documentation = 0L)
  exprs <- parse(script)
  is_params_default <- vapply(exprs, function(e) {
    is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("params"))
  }, logical(1))
  env <- new.env(parent = globalenv())
  env$params <- params
  old_wd <- setwd(workdir)
  on.exit(setwd(old_wd), add = TRUE)
  for (e in exprs[!is_params_default]) eval(e, envir = env)
  env
}
