# PIC-SURE as a second trait-data acquisition method (decision D16): config,
# concept paths, planning, script generation, runtime helpers, and an
# end-to-end run of the generated scripts against a mock `picsure` namespace.

# ---- configuration ----------------------------------------------------------

test_that("a config without a trait_source block means dbgap_files and still validates", {
  config <- test_project_config()
  expect_equal(trait_source_method(config), "dbgap_files")
  expect_true(validate_project_config(config)$valid)
})

test_that("trait_source.method must be a known method", {
  config <- test_project_config()
  config$trait_source <- list(method = "carrier_pigeon")
  result <- validate_project_config(config)
  expect_false(result$valid)
  expect_match(result$errors, "trait_source.method", all = FALSE)
})

test_that("picsure method requires a valid picsure block", {
  config <- test_project_config()
  config$trait_source <- list(method = "picsure")
  expect_match(validate_project_config(config)$errors, "missing 'picsure' block", all = FALSE)

  config <- test_picsure_config()
  expect_true(validate_project_config(config)$valid)

  bad <- config
  bad$picsure$platform <- "BDC Authorized"  # a label, not a member name
  expect_match(validate_picsure_config(bad)$errors, "platform labels", all = FALSE)

  bad <- config
  bad$picsure$platform <- NULL
  expect_match(validate_picsure_config(bad)$errors, "picsure.platform: required", all = FALSE)

  bad <- config
  bad$picsure$platform <- "https://picsure.example.org"  # a URL is fine
  expect_true(validate_picsure_config(bad)$valid)

  bad <- config
  bad$picsure$token_env <- "eyJhbGciOiJIUzI1NiJ9.token-value"  # looks like a token, not a name
  expect_match(validate_picsure_config(bad)$errors, "NAME, not the token", all = FALSE)

  bad <- config
  bad$picsure$concept_path_template <- "\\{phs}\\{nonsense}\\{VARNAME}\\"
  expect_match(validate_picsure_config(bad)$errors, "unknown placeholder", all = FALSE)

  expect_error(assert_valid_picsure_config(bad), "Invalid PIC-SURE configuration")
})

test_that("a dbgap_files config is not forced to carry a picsure block", {
  config <- test_project_config()
  config$trait_source <- list(method = "dbgap_files")
  expect_true(validate_project_config(config)$valid)
})

test_that("assemble_project_config carries trait_source/picsure and drops blank picsure fields", {
  config <- assemble_project_config(
    project = test_project_config()$project,
    consent_groups = test_project_config()$consent_groups,
    paths = test_project_config()$paths,
    trait_source = list(method = "picsure"),
    picsure = list(platform = "BDC_OPEN", token_env = "PICSURE_TOKEN", token_file = "",
                   subject_id_concept = " ")
  )
  expect_equal(config$trait_source$method, "picsure")
  expect_equal(names(config$picsure), c("platform", "token_env"))
  expect_error(
    assemble_project_config(
      project = test_project_config()$project,
      consent_groups = test_project_config()$consent_groups,
      paths = test_project_config()$paths,
      trait_source = list(method = "picsure"), picsure = NULL
    ),
    "missing 'picsure' block"
  )
})

test_that("the shipped ARIC example config round-trips with its PIC-SURE block", {
  config <- read_project_config(system.file("examples", "ARIC", "config.yaml", package = "hsgen"))
  expect_equal(trait_source_method(config), "dbgap_files")
  expect_true(validate_picsure_config(config)$valid)
  expect_equal(config$picsure$concept_path_template, DEFAULT_PICSURE_CONCEPT_TEMPLATE)
})

# ---- concept paths ----------------------------------------------------------

test_that("picsure_concept_path expands the template from base accessions", {
  config <- test_picsure_config()
  expect_equal(
    picsure_concept_path(config, "phv00204712.v3.p3", "pht004063.v4.p3", "V1AGE01"),
    "\\phs000280\\pht004063\\phv00204712\\V1AGE01\\"
  )
  expect_true(is.na(picsure_concept_path(config, "", "pht004063.v4.p3", "V1AGE01")))
  expect_true(is.na(picsure_concept_path(config, "phv00204712.v3.p3", NA, "V1AGE01")))

  config$picsure$concept_path_template <- "\\{phs}\\{DATASET}\\{VARNAME}\\"
  expect_equal(
    picsure_concept_path(config, "phv00204712.v3.p3", "pht004063.v4.p3", "V1AGE01", "DERIVE13"),
    "\\phs000280\\DERIVE13\\V1AGE01\\"
  )
})

test_that("r_string_literal escapes backslashes so concept paths are valid R source", {
  path <- "\\phs000280\\pht004063\\phv00204712\\V1AGE01\\"
  literal <- r_string_literal(path)
  expect_identical(eval(parse(text = literal)), path)
  expect_identical(eval(parse(text = r_string_literal('a"b'))), 'a"b')
})

# ---- planning ---------------------------------------------------------------

test_that("picsure_extraction_plan builds concept paths, skips merge keys, and records identifiers", {
  mapping <- test_generation_mapping()
  plan <- picsure_extraction_plan(mapping, test_picsure_config(), exam = 1, rules = test_generation_rules())

  expect_setequal(names(plan$datasets), c("pht004063.v4.p3", "pht004032.v4.p3"))
  d13 <- plan$datasets[["pht004063.v4.p3"]]
  expect_false("SUBJECT_ID" %in% names(d13$concepts))
  expect_equal(d13$concepts[["GENDER"]], "\\phs000280\\pht004063\\phv00204711\\GENDER\\")
  # helper keeps its resolved *_derive_* name
  expect_equal(unname(d13$renames["DIABTS03"]), "DIABTS03_derive_FG_E1")
  expect_true("DIABTS03" %in% names(d13$concepts))

  expect_equal(plan$id_concepts[["Subject_ID"]], "\\_subject\\")
  expect_equal(plan$id_concepts[["dbGaP_Subject_ID"]], "\\_dbgap\\")
  expect_equal(plan$dbgap_id_column, "dbGaP_Subject_ID")
  expect_equal(plan$output_columns[1:2], c("dbGaP_Subject_ID", "Subject_ID"))
  expect_true(all(c("Sex", "Age_E1", "WC_E1", "DIABTS03_derive_FG_E1") %in% plan$output_columns))
  expect_false(any(plan$findings$severity == "warning" & grepl("^picsure_", plan$findings$check_id)))
})

test_that("missing identifier concepts surface as warnings, not silent surrogates", {
  plan <- picsure_extraction_plan(
    test_generation_mapping(), test_picsure_config(ids = FALSE), exam = 1,
    rules = test_generation_rules()
  )
  expect_true(all(c("picsure_subject_id_surrogate", "picsure_dbgap_id_missing") %in% plan$findings$check_id))
  expect_length(plan$id_concepts, 0)
  expect_null(plan$dbgap_id_column)
  expect_false("dbGaP_Subject_ID" %in% plan$output_columns)
  # no linkage block -> no dbGaP-id warning (nothing expects the column)
  plan2 <- picsure_extraction_plan(
    test_generation_mapping(), test_picsure_config(ids = FALSE, linkage = FALSE), exam = 1,
    rules = test_generation_rules()
  )
  expect_false("picsure_dbgap_id_missing" %in% plan2$findings$check_id)
  expect_false("linkage_unconfigured" %in% plan2$findings$check_id)
})

test_that("a variable without an accession is an error finding, and its dataset is dropped if empty", {
  mapping <- test_generation_mapping()
  mapping$variable_accession[mapping$variable_name == "ANTA07A"] <- ""
  plan <- picsure_extraction_plan(mapping, test_picsure_config(), exam = 1, rules = test_generation_rules())
  expect_true("picsure_concept_unresolved" %in% plan$findings$check_id)
  expect_equal(plan$findings$severity[plan$findings$check_id == "picsure_concept_unresolved"], "error")
  expect_true("picsure_dataset_skipped" %in% plan$findings$check_id)
  expect_false("pht004032.v4.p3" %in% names(plan$datasets))
})

# ---- script model -----------------------------------------------------------

test_that("the PIC-SURE extraction Rmd has the expected params, chunks, and no secrets", {
  result <- build_picsure_extraction_script_model(
    test_generation_mapping(), test_picsure_config(), exam = 1, rules = test_generation_rules()
  )
  text <- render_script_model(result$model)

  expect_match(text, "picsure_platform: BDC_AUTHORIZED", fixed = TRUE)
  expect_match(text, "picsure_token_env: PICSURE_TOKEN_TEST", fixed = TRUE)
  expect_match(text, "picsure_functions_path: picsure_functions.R", fixed = TRUE)
  # no dbGaP-file machinery, no token value
  expect_no_match(text, "dbgap_root", fixed = TRUE)
  expect_no_match(text, "gsutil cp", fixed = TRUE)
  expect_no_match(text, "read_dbgap_tsv", fixed = TRUE)
  expect_no_match(text, "fake-token", fixed = TRUE)
  # concept paths appear escaped, per dataset
  expect_match(text, '"Sex" = "\\\\phs000280\\\\pht004063\\\\phv00204711\\\\GENDER\\\\"', fixed = TRUE)
  expect_match(text, "picsure_pull(picsure_session, unname(df_pht004063_v4_concepts)", fixed = TRUE)
  expect_match(text, "## Participant identifiers", fixed = TRUE)
  expect_match(text, '"Subject_ID" = "\\\\_subject\\\\"', fixed = TRUE)
  expect_match(text, "sessionInfo()", fixed = TRUE)
  # the shared tail: the same raw dataframe file name the cleaning script reads
  expect_match(text, "_raw_dataframe_", fixed = TRUE)
  expect_match(text, "relocate(`dbGaP_Subject_ID`", fixed = TRUE)
})

test_that("the generated Rmd's code parses and its params block is valid YAML", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("rmarkdown")
  config <- read_project_config(system.file("examples", "ARIC", "config.yaml", package = "hsgen"))
  config$picsure$subject_id_concept <- "\\_Parent Study Accession with Subject ID\\"
  mapping <- parse_mapping_csv(system.file(
    "examples", "ARIC", "ARIC_Exam_4_dbGaP_variables_revised_AUG2026.csv", package = "hsgen"
  ))$data
  result <- build_picsure_extraction_script_model(mapping, config, exam = 4)
  rmd <- tempfile(fileext = ".Rmd")
  writeLines(render_script_model(result$model), rmd)

  script <- tempfile(fileext = ".R")
  knitr::purl(rmd, output = script, quiet = TRUE, documentation = 0L)
  expect_no_error(parse(script))

  front <- rmarkdown::yaml_front_matter(rmd)
  expect_identical(front$params$drop_all_missing, TRUE)
  expect_equal(front$params$picsure_token_env, "PICSURE_TOKEN")
  expect_equal(front$params$picsure_token_file, "")
})

# ---- generate_scripts -------------------------------------------------------

generate_for_test <- function(config, trait_source = NULL) {
  out_dir <- tempfile("gen_picsure_")
  mapping_path <- file.path(tempdir(), "TEST_Exam_1_mapping.csv")
  readr::write_csv(test_generation_mapping(), mapping_path, na = "")
  result <- generate_scripts(
    mapping_paths = mapping_path, definition = test_generation_definition(),
    rules = test_generation_rules(), config = config, out_dir = out_dir,
    trait_source = trait_source
  )
  list(out_dir = out_dir, result = result)
}

test_that("trait_source = 'picsure' writes the PIC-SURE extraction and its helpers, not the dbGaP one", {
  g <- generate_for_test(test_picsure_config(), trait_source = "picsure")
  expect_setequal(basename(g$result$files), c(
    "functions.R", "picsure_functions.R", "README.md",
    "ARIC_Exam1_extraction_picsure.Rmd", "ARIC_Exam1_cleaning.Rmd",
    "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv",
    "ARIC_Exam1_output_datadictionary_AMB_AUG2026.csv"
  ))
  expect_false(file.exists(file.path(g$out_dir, "ARIC_Exam1_extraction.Rmd")))

  raw_dd <- readr::read_csv(file.path(g$out_dir, "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv"),
                            show_col_types = FALSE)
  expect_true("CONCEPT_PATH" %in% colnames(raw_dd))
  expect_equal(raw_dd$CONCEPT_PATH[raw_dd$VARNAME == "BMI01"], "\\phs000280\\pht004063\\phv00204719\\BMI01\\")
  expect_true(all(c("Subject_ID", "dbGaP_Subject_ID") %in% raw_dd$VARNAMEFINAL))

  readme <- paste(readLines(file.path(g$out_dir, "README.md")), collapse = "\n")
  expect_match(readme, "extraction_picsure.Rmd", fixed = TRUE)
  expect_match(readme, "PICSURE_TOKEN_TEST", fixed = TRUE)
  expect_match(readme, "D16 trait-data source", fixed = TRUE)
  expect_no_match(readme, "`dbgap_root` (extraction)", fixed = TRUE)
})

test_that("the default method comes from the config, and dbgap_files output has no PIC-SURE artifacts", {
  g <- generate_for_test(test_picsure_config(method = "dbgap_files"))
  expect_true(file.exists(file.path(g$out_dir, "ARIC_Exam1_extraction.Rmd")))
  expect_false(file.exists(file.path(g$out_dir, "picsure_functions.R")))
  readme <- paste(readLines(file.path(g$out_dir, "README.md")), collapse = "\n")
  expect_no_match(readme, "picsure", ignore.case = TRUE)
  raw_dd <- readr::read_csv(file.path(g$out_dir, "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv"),
                            show_col_types = FALSE)
  expect_false("CONCEPT_PATH" %in% colnames(raw_dd))

  # and a config whose own method is picsure uses it with no explicit argument
  g2 <- generate_for_test(test_picsure_config(method = "picsure"))
  expect_true(file.exists(file.path(g2$out_dir, "ARIC_Exam1_extraction_picsure.Rmd")))
})

test_that("an explicit trait_source overrides the config; bad values and missing settings fail clearly", {
  g <- generate_for_test(test_picsure_config(method = "dbgap_files"), trait_source = "picsure")
  expect_true(file.exists(file.path(g$out_dir, "ARIC_Exam1_extraction_picsure.Rmd")))

  expect_error(generate_for_test(test_project_config(), trait_source = "picsure"),
               "missing 'picsure' block")
  expect_error(generate_for_test(test_project_config(), trait_source = "smoke_signals"),
               "trait_source must be one of")
})

# ---- runtime helpers --------------------------------------------------------

test_that("picsure_resolve_platform maps member names and passes URLs through", {
  env <- picsure_functions_env()
  with_mock_picsure(mock_picsure_ns(), {
    expect_true(env$picsure_resolve_platform("BDC_OPEN")$name == "BDC_OPEN")
    expect_equal(env$picsure_resolve_platform("https://x.example.org"), "https://x.example.org")
    expect_error(env$picsure_resolve_platform("BDC Authorized"), "Unknown PIC-SURE platform")
    expect_error(env$picsure_resolve_platform(NA_character_), "single non-empty string")
  })
})

test_that("picsure_read_token prefers the env var, then the token file", {
  env <- picsure_functions_env()
  withr_free <- function(code) {
    old <- Sys.getenv("PICSURE_TOKEN_TEST", unset = NA)
    on.exit(if (is.na(old)) Sys.unsetenv("PICSURE_TOKEN_TEST") else Sys.setenv(PICSURE_TOKEN_TEST = old))
    force(code)
  }
  withr_free({
    Sys.unsetenv("PICSURE_TOKEN_TEST")
    expect_equal(env$picsure_read_token("PICSURE_TOKEN_TEST", ""), "")
    token_file <- tempfile()
    writeLines(c("  file-token  ", "second line ignored"), token_file)
    expect_equal(env$picsure_read_token("PICSURE_TOKEN_TEST", token_file), "file-token")
    Sys.setenv(PICSURE_TOKEN_TEST = "env-token")
    expect_equal(env$picsure_read_token("PICSURE_TOKEN_TEST", token_file), "env-token")
    expect_error(env$picsure_read_token("NOPE_UNSET_VAR", file.path(tempdir(), "no_such_token")),
                 "token file not found")
  })
})

test_that("picsure_connect needs a token for authenticated platforms and never echoes it", {
  env <- picsure_functions_env()
  calls <- new.env()
  with_mock_picsure(mock_picsure_ns(calls = calls), {
    session <- env$picsure_connect("BDC_AUTHORIZED", "PICSURE_TOKEN_TEST")
    expect_s3_class(session, "mock_picsure_session")
    expect_equal(calls$connect$token, "fake-token-for-tests")

    Sys.setenv(PICSURE_TOKEN_TEST = "")
    err <- expect_error(env$picsure_connect("BDC_AUTHORIZED", "PICSURE_TOKEN_TEST"), "needs a personal access token")
    expect_match(conditionMessage(err), "PICSURE_TOKEN_TEST", fixed = TRUE)
    # open platforms connect without one
    expect_s3_class(env$picsure_connect("BDC_OPEN", "PICSURE_TOKEN_TEST"), "mock_picsure_session")
  })
})

test_that("a missing picsure package gives an install hint", {
  env <- picsure_functions_env()
  skip_if(requireNamespace("picsure", quietly = TRUE), "picsure is installed here")
  old <- options(hsgen.picsure_ns = NULL)
  on.exit(options(old))
  expect_error(env$picsure_ns(), "remotes::install_github")
})

test_that("picsure_pull returns the key plus the requested columns, in order", {
  env <- picsure_functions_env()
  with_mock_picsure(mock_picsure_ns(n = 10), {
    session <- env$picsure_connect("BDC_AUTHORIZED", "PICSURE_TOKEN_TEST")
    paths <- c("\\a\\b\\c\\GENDER\\", "\\a\\b\\c\\V1AGE01\\")
    df <- env$picsure_pull(session, paths, dataset = "test")
    expect_equal(colnames(df), c("picsure_patient_id", paths))
    expect_type(df$picsure_patient_id, "character")
    renamed <- env$picsure_select_rename(df, c(Sex = paths[1], Age_E1 = paths[2]))
    expect_equal(colnames(renamed), c("picsure_patient_id", "Sex", "Age_E1"))
  })
})

test_that("picsure_pull fails loudly, with suggestions, for concept paths PIC-SURE did not return", {
  env <- picsure_functions_env()
  ghost <- "\\a\\b\\c\\GHOSTVAR\\"
  with_mock_picsure(mock_picsure_ns(n = 10, omit = ghost), {
    session <- env$picsure_connect("BDC_AUTHORIZED", "PICSURE_TOKEN_TEST")
    err <- expect_error(
      env$picsure_pull(session, c("\\a\\b\\c\\GENDER\\", ghost), dataset = "DERIVE13"),
      "no column for 1 concept path"
    )
    msg <- conditionMessage(err)
    expect_match(msg, "DERIVE13", fixed = TRUE)
    expect_match(msg, ghost, fixed = TRUE)
    expect_match(msg, "\\suggested\\GHOSTVAR\\", fixed = TRUE)
  })
})

test_that("picsure_id_column finds known names, else the single non-concept column, else errors", {
  env <- picsure_functions_env()
  df <- data.frame(`Patient ID` = 1:2, x = 3:4, check.names = FALSE)
  expect_equal(env$picsure_id_column(df, "x"), "Patient ID")
  df2 <- data.frame(pid = 1:2, x = 3:4)
  expect_equal(env$picsure_id_column(df2, "x"), "pid")
  df3 <- data.frame(a = 1, b = 2, c = 3)
  expect_error(env$picsure_id_column(df3, "a"), "Cannot identify the participant-id column")
})

test_that("picsure_value_report lists distinct values of non-numeric columns only", {
  env <- picsure_functions_env()
  df <- data.frame(
    picsure_patient_id = c("1", "2", "3"), Subject_ID = c("a", "b", "c"),
    Fast = c("0", "T", NA), Age = c(1.5, 2, NA), stringsAsFactors = FALSE
  )
  report <- env$picsure_value_report(df)
  expect_equal(report$column, "Fast")
  expect_equal(report$n_distinct, 2)
  expect_equal(report$values, "0 | T")
  expect_null(env$picsure_value_report(data.frame(x = 1:3)))
})

# ---- end to end -------------------------------------------------------------

run_picsure_pipeline <- function(config, n = 40) {
  skip_if_not_installed("knitr")
  g <- generate_for_test(config, trait_source = "picsure")
  expect_false(any(g$result$findings$severity == "error"))
  output_root <- tempfile("output_root_")
  workdir <- tempfile("workdir_")
  dir.create(output_root)
  dir.create(workdir)

  calls <- new.env()
  base_params <- list(
    exam = "1", cohort = "ARIC", analyst = "AMB", date_string = "AUG2026",
    data_mode = "local", workdir = workdir, output_root = output_root,
    functions_path = file.path(g$out_dir, "functions.R"),
    picsure_functions_path = file.path(g$out_dir, "picsure_functions.R"),
    raw_dd_file = file.path(g$out_dir, "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv"),
    picsure_platform = "BDC_AUTHORIZED", picsure_token_env = "PICSURE_TOKEN_TEST",
    picsure_token_file = "", drop_all_missing = TRUE
  )
  ext_env <- with_mock_picsure(mock_picsure_ns(n = n, calls = calls), {
    run_generated_rmd(file.path(g$out_dir, "ARIC_Exam1_extraction_picsure.Rmd"), base_params, workdir)
  })
  list(g = g, calls = calls, ext_env = ext_env, base_params = base_params,
       output_root = output_root, workdir = workdir, n = n)
}

test_that("the generated PIC-SURE extraction runs against a mock adapter and writes the raw dataframe", {
  p <- run_picsure_pipeline(test_picsure_config())
  # one participant query per dataset + one for the identifiers; token reached connect()
  expect_length(p$calls$queries, 3)
  expect_equal(p$calls$connect$token, "fake-token-for-tests")
  expect_equal(p$calls$connect$platform$name, "BDC_AUTHORIZED")

  raw_csv <- file.path(p$output_root, "raw_data", "ARIC_Exam1_raw_dataframe_AMB_AUG2026.csv")
  expect_true(file.exists(raw_csv))
  expect_true(file.exists(file.path(p$output_root, "raw_data",
                                    "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv")))
  raw <- readr::read_csv(raw_csv, show_col_types = FALSE)

  # same schema as the dbGaP-file extraction: IDs first, final names, helper name
  expect_equal(colnames(raw)[1:2], c("dbGaP_Subject_ID", "Subject_ID"))
  expect_true(all(c("Sex", "Age_E1", "BMI_E1", "Fast_E1", "GLU_E1", "WC_E1",
                    "DIABTS03_derive_FG_E1") %in% colnames(raw)))
  expect_false("picsure_patient_id" %in% colnames(raw))
  # the all-missing participant (n + 1) was dropped; ids came from the id concepts
  expect_lte(nrow(raw), p$n)
  expect_false(any(duplicated(raw$Subject_ID)))
  expect_false(anyNA(raw$Subject_ID))
  expect_true(all(startsWith(raw$Subject_ID, "S")))
  expect_true(all(startsWith(raw$dbGaP_Subject_ID, "D")))
  # full join: participants differ per dataset, so some columns have gaps
  expect_true(any(is.na(raw$WC_E1)) || any(is.na(raw$Age_E1)))
  expect_true("T" %in% raw$Fast_E1)
})

test_that("the shared cleaning script consumes the PIC-SURE raw dataframe unchanged", {
  p <- run_picsure_pipeline(test_picsure_config())
  clean_env <- run_generated_rmd(
    file.path(p$g$out_dir, "ARIC_Exam1_cleaning.Rmd"),
    c(p$base_params, list(
      phase = "N/A", attendance_mode = "keep_all",
      output_dd_file = file.path(p$g$out_dir, "ARIC_Exam1_output_datadictionary_AMB_AUG2026.csv")
    )),
    p$workdir
  )
  cleaned_csv <- file.path(p$output_root, "transformed_data", "ARIC_N-A_E1_AMB_AUG2026_Mini.csv")
  expect_true(file.exists(cleaned_csv))
  cleaned <- readr::read_csv(cleaned_csv, show_col_types = FALSE)
  expect_equal(colnames(cleaned), definition_names_for_exam(test_generation_definition(), 1))
  expect_true(all(cleaned$Cohort == "ARIC"))
  expect_true(all(is.na(cleaned$Sex) | cleaned$Sex %in% c(1, 2)))
  expect_true(all(is.na(cleaned$Fast_E1) | cleaned$Fast_E1 %in% c("0", "1", "-9")))
  expect_true(any(!is.na(cleaned$FG_E1)))
})

test_that("without identifier concepts Subject_ID is the PIC-SURE participant id, with a warning", {
  config <- test_picsure_config(ids = FALSE)
  g <- generate_for_test(config, trait_source = "picsure")
  expect_true(all(c("picsure_subject_id_surrogate", "picsure_dbgap_id_missing") %in%
                    g$result$findings$check_id))
  skip_if_not_installed("knitr")
  output_root <- tempfile("output_root_")
  workdir <- tempfile("workdir_")
  dir.create(output_root)
  dir.create(workdir)
  params <- list(
    exam = "1", cohort = "ARIC", analyst = "AMB", date_string = "AUG2026",
    data_mode = "local", workdir = workdir, output_root = output_root,
    functions_path = file.path(g$out_dir, "functions.R"),
    picsure_functions_path = file.path(g$out_dir, "picsure_functions.R"),
    raw_dd_file = file.path(g$out_dir, "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv"),
    picsure_platform = "BDC_AUTHORIZED", picsure_token_env = "PICSURE_TOKEN_TEST",
    picsure_token_file = "", drop_all_missing = TRUE
  )
  expect_warning(
    with_mock_picsure(mock_picsure_ns(n = 20), {
      run_generated_rmd(file.path(g$out_dir, "ARIC_Exam1_extraction_picsure.Rmd"), params, workdir)
    }),
    "PIC-SURE participant id"
  )
  raw <- readr::read_csv(file.path(output_root, "raw_data", "ARIC_Exam1_raw_dataframe_AMB_AUG2026.csv"),
                         show_col_types = FALSE)
  expect_equal(colnames(raw)[1], "Subject_ID")
  expect_false("dbGaP_Subject_ID" %in% colnames(raw))
})

test_that("participants missing the identifier concept trigger a warning in the generated script", {
  skip_if_not_installed("knitr")
  g <- generate_for_test(test_picsure_config(), trait_source = "picsure")
  workdir <- tempfile("workdir_")
  dir.create(workdir)
  params <- list(
    exam = "1", cohort = "ARIC", analyst = "AMB", date_string = "AUG2026",
    data_mode = "local", workdir = workdir, output_root = tempfile("o_"),
    functions_path = file.path(g$out_dir, "functions.R"),
    picsure_functions_path = file.path(g$out_dir, "picsure_functions.R"),
    raw_dd_file = file.path(g$out_dir, "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv"),
    picsure_platform = "BDC_AUTHORIZED", picsure_token_env = "PICSURE_TOKEN_TEST",
    picsure_token_file = "", drop_all_missing = TRUE
  )
  warnings <- character(0)
  withCallingHandlers(
    with_mock_picsure(mock_picsure_ns(n = 20, partial_ids = TRUE), {
      run_generated_rmd(file.path(g$out_dir, "ARIC_Exam1_extraction_picsure.Rmd"), params, workdir)
    }),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("have no Subject_ID value", warnings)))
})

test_that("the generated extraction stops loudly when PIC-SURE lacks a concept", {
  skip_if_not_installed("knitr")
  g <- generate_for_test(test_picsure_config(), trait_source = "picsure")
  workdir <- tempfile("workdir_")
  dir.create(workdir)
  params <- list(
    exam = "1", cohort = "ARIC", analyst = "AMB", date_string = "AUG2026",
    data_mode = "local", workdir = workdir, output_root = tempfile("o_"),
    functions_path = file.path(g$out_dir, "functions.R"),
    picsure_functions_path = file.path(g$out_dir, "picsure_functions.R"),
    raw_dd_file = file.path(g$out_dir, "ARIC_Exam1_raw_datadictionary_AMB_AUG2026.csv"),
    picsure_platform = "BDC_AUTHORIZED", picsure_token_env = "PICSURE_TOKEN_TEST",
    picsure_token_file = "", drop_all_missing = TRUE
  )
  ghost <- "\\phs000280\\pht004032\\phv00203159\\ANTA07A\\"
  expect_error(
    with_mock_picsure(mock_picsure_ns(n = 20, omit = ghost), {
      run_generated_rmd(file.path(g$out_dir, "ARIC_Exam1_extraction_picsure.Rmd"), params, workdir)
    }),
    "no column for 1 concept path"
  )
})
