# Decision registry (D17): register_decision, get_decision, validate_decision_registry.

registry_rows <- function() {
  rbind(
    mapping_row(accession = "phs000280.v9.p3", cohort_label = "ARIC",
                dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
                variable_accession = "phv00204706.v3.p3", variable_name = "PRVCHD05",
                final_variable_name = "CAD_E1", final_data_type = "categorical",
                source_type = "dbgap_variable"),
    mapping_row(accession = "phs000280.v9.p3", cohort_label = "ARIC",
                dataset_accession = "pht004063.v4.p3", dataset_name = "DERIVE13",
                variable_accession = "phv00204712.v3.p3", variable_name = "V1AGE01",
                final_variable_name = "Age_E1", final_data_type = "continuous",
                source_type = "dbgap_variable")
  )
}

local_registry <- function(env = parent.frame(), status = "approved", ...) {
  dir <- withr::local_tempdir(.local_envir = env)
  register_decision(registry_rows(), dir, harmonization = "topmed_prediabetes",
                    definition_version = "1.7", status = status, decided_by = "tester", ...)
  dir
}

test_that("decision_registry_path drops version suffixes", {
  expect_equal(decision_registry_path("phs000280.v9.p3", "pht004063.v4.p3"),
               "decisions/phs000280/pht004063.csv")
  expect_equal(decision_registry_path("phs000280", "pht004063"),
               "decisions/phs000280/pht004063.csv")
  expect_error(decision_registry_path("phs000280", "DERIVE13"), "Not a valid dataset")
  expect_error(decision_registry_path("nonsense", "pht004063"), "Not a valid phs")
})

test_that("register_decision writes one file per dataset with provenance columns", {
  dir <- local_registry()
  path <- file.path(dir, "decisions", "phs000280", "pht004063.csv")
  expect_true(file.exists(path))

  written <- read_decision_file(path)
  expect_equal(nrow(written), 2)
  expect_equal(written$decision_id[1], "phs000280:pht004063:PRVCHD05:CAD_E1")
  expect_equal(unique(written$status), "approved")
  expect_equal(unique(written$harmonization), "topmed_prediabetes")
  expect_equal(unique(written$decided_by), "tester")
})

test_that("get_decision returns an exact mapping row by variable name, phv, or final name", {
  dir <- local_registry()

  by_name <- get_decision("phs000280.v9.p3", "pht004063", variable = "PRVCHD05", registry = dir)
  expect_equal(names(by_name), MAPPING_CSV_COLUMNS)
  expect_equal(nrow(by_name), 1)
  expect_equal(by_name$final_variable_name, "CAD_E1")
  expect_equal(by_name$variable_accession, "phv00204706.v3.p3")

  # unversioned and differently-versioned phv ids still match
  by_phv <- get_decision("phs000280", "pht004063.v9.p9", variable = "phv00204706.v1.p1", registry = dir)
  expect_equal(by_phv, by_name)

  by_final <- get_decision("phs000280", "pht004063", final_variable = "CAD_E1", registry = dir)
  expect_equal(by_final, by_name)
})

test_that("a registered row round-trips into mapping_entry_insert_row's input shape", {
  dir <- local_registry()
  row <- get_decision("phs000280", "pht004063", final_variable = "Age_E1", registry = dir)
  expect_true(all(MAPPING_CSV_COLUMNS %in% names(row)))
  expect_identical(row[["useTF"]], "TRUE")
  expect_true(is.na(row$category))
})

test_that("ambiguous lookups error unless all_matches = TRUE", {
  dir <- local_registry()
  expect_error(get_decision("phs000280", "pht004063", registry = dir), "Ambiguous: 2")
  all <- get_decision("phs000280", "pht004063", registry = dir, all_matches = TRUE)
  expect_equal(nrow(all), 2)
})

test_that("only approved decisions are returned by default", {
  dir <- local_registry(status = "proposed")
  expect_error(get_decision("phs000280", "pht004063", variable = "PRVCHD05", registry = dir),
               "No matching decision")
  row <- get_decision("phs000280", "pht004063", variable = "PRVCHD05", registry = dir, status = NULL)
  expect_equal(row$final_variable_name, "CAD_E1")
})

test_that("harmonization and definition_version narrow the lookup", {
  dir <- local_registry()
  expect_error(get_decision("phs000280", "pht004063", variable = "PRVCHD05", registry = dir,
                            harmonization = "other"), "No matching decision")
  expect_equal(nrow(get_decision("phs000280", "pht004063", variable = "PRVCHD05", registry = dir,
                                 harmonization = "topmed_prediabetes", definition_version = "1.7")), 1)
})

test_that("a dataset with no registry file gives a clear error", {
  dir <- local_registry()
  expect_error(get_decision("phs000280", "pht999999", variable = "X", registry = dir),
               "no decisions for dataset pht999999")
})

test_that("registry must be configured", {
  withr::local_options(hsgen.decision_registry = NULL)
  expect_error(get_decision("phs000280", "pht004063", variable = "X"), "No decision registry set")
  withr::local_options(hsgen.decision_registry = tempfile("nonexistent"))
  expect_error(get_decision("phs000280", "pht004063", variable = "X"), "not an existing directory")
})

test_that("re-registering an id errors unless replace = TRUE", {
  dir <- local_registry()
  expect_error(register_decision(registry_rows()[1, ], dir, harmonization = "topmed_prediabetes",
                                 definition_version = "1.7"), "Already registered")
  # same id under another harmonization is a separate decision
  expect_no_error(register_decision(registry_rows()[1, ], dir, harmonization = "other",
                                    definition_version = "1.0"))
  register_decision(registry_rows()[1, ], dir, harmonization = "topmed_prediabetes",
                    definition_version = "1.7", rationale = "revised", replace = TRUE)
  rows <- read_decision_file(file.path(dir, "decisions", "phs000280", "pht004063.csv"))
  expect_equal(nrow(rows), 3)
  expect_equal(rows$rationale[rows$decision_id == "phs000280:pht004063:PRVCHD05:CAD_E1" &
                                rows$harmonization == "topmed_prediabetes"], "revised")
})

test_that("rows without a dataset cannot be registered", {
  dir <- withr::local_tempdir()
  const <- mapping_row(final_variable_name = "Cohort", source_type = "constant")
  expect_error(register_decision(const, dir), "dataset_accession")
})

test_that("the shipped ARIC exam 1 row can be registered and fetched back", {
  f <- test_path("..", "..", "inst", "examples", "ARIC",
                 "ARIC_Exam_1_dbGaP_variables_revised_AUG2026.csv")
  ex1 <- parse_mapping_csv(f, exam = 1)$data
  # a final variable can have several source rows, so pick the exact source row
  cad <- ex1[ex1$final_variable_name == "CAD_E1" & ex1$variable_name == "PRVCHD05" &
               ex1$source_type == "dbgap_variable", ]
  expect_equal(nrow(cad), 1)

  dir <- withr::local_tempdir()
  register_decision(cad, dir, status = "approved")
  back <- get_decision(cad$accession, cad$dataset_accession, variable = cad$variable_name,
                       registry = dir)
  expect_equal(back[, setdiff(MAPPING_CSV_COLUMNS, "category")],
               cad[, setdiff(MAPPING_CSV_COLUMNS, "category")], ignore_attr = TRUE)
})

test_that("get_decision reads from a URL base and caches the download", {
  withr::local_envvar(HSGEN_APP_DATA = withr::local_tempdir())
  dir <- local_registry()
  url <- paste0("file://", dir)

  row <- get_decision("phs000280", "pht004063", variable = "PRVCHD05", registry = url)
  expect_equal(row$final_variable_name, "CAD_E1")

  # a dataset absent from the remote registry reads as "no decisions"
  expect_error(get_decision("phs000280", "pht999999", variable = "X", registry = url),
               "no decisions for dataset")

  # a file deleted from the remote is gone for good: the stale cache is not served
  unlink(file.path(dir, "decisions"), recursive = TRUE)
  expect_error(get_decision("phs000280", "pht004063", variable = "PRVCHD05", registry = url),
               "no decisions for dataset")
})

test_that("an unreachable registry falls back to the cached copy with a warning", {
  withr::local_envvar(HSGEN_APP_DATA = withr::local_tempdir(), GITHUB_PAT = "")
  dir <- local_registry()
  base <- "http://127.0.0.1:9"   # nothing listens here: connection refused
  cached <- file.path(app_data_dir(), "decision_cache", location_key(base), "main",
                      "decisions", "phs000280", "pht004063.csv")
  dir.create(dirname(cached), recursive = TRUE)
  file.copy(file.path(dir, "decisions", "phs000280", "pht004063.csv"), cached)

  expect_warning(
    row <- get_decision("phs000280", "pht004063", variable = "PRVCHD05", registry = base),
    "cached copy"
  )
  expect_equal(row$final_variable_name, "CAD_E1")

  # with no cache, the failure is an error that mentions the token hint
  expect_error(get_decision("phs000280", "pht004063.v1.p1", variable = "PRVCHD05",
                            registry = "http://127.0.0.1:9/other"),
               "GITHUB_PAT")
})

test_that("owner/repo shorthand and {ref} resolve to the expected URLs", {
  loc <- decision_registry_location("someorg/some-decisions", "v1")
  expect_equal(loc$base, "https://raw.githubusercontent.com/someorg/some-decisions/v1")
  loc <- decision_registry_location("https://example.org/{ref}/reg/", "abc")
  expect_equal(loc$base, "https://example.org/abc/reg")
})

test_that("validate_decision_registry flags bad files and passes clean ones", {
  dir <- local_registry()
  expect_length(validate_decision_registry(dir), 0)

  path <- file.path(dir, "decisions", "phs000280", "pht004063.csv")
  df <- read_decision_file(path)
  df$status[1] <- "maybe"
  df$source_type[2] <- "bogus"
  readr::write_csv(df, path, na = "")
  # a misplaced file whose rows disagree with its path
  dir.create(file.path(dir, "decisions", "phs000280"), showWarnings = FALSE)
  file.copy(path, file.path(dir, "decisions", "phs000280", "pht000001.csv"))

  problems <- validate_decision_registry(dir)
  expect_true(any(grepl("invalid status 'maybe'", problems)))
  expect_true(any(grepl("unknown source_type 'bogus'", problems)))
  expect_true(any(grepl("do not match the file path", problems)))
})
