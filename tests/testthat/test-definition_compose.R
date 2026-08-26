categories_dir <- function() {
  testthat::test_path("..", "..", "inst", "harmonizations", "categories")
}

category_path <- function(category_name) {
  file.path(categories_dir(), sprintf("variable_category_%s.yaml", category_name))
}

make_category <- function(category_name, variables, version = "1",
                          visit_placeholder = "_EX",
                          missing_codes = list(categorical = "-9", continuous = NA),
                          blanking_rules = NULL, label = NULL, contacts = NULL) {
  def <- list(
    harmonization = Filter(Negate(is.null), list(
      category_name = category_name,
      version = version,
      contacts = contacts,
      label = label,
      visit_placeholder = visit_placeholder,
      missing_codes = missing_codes
    )),
    variables = variables
  )
  if (!is.null(blanking_rules)) def$blanking_rules <- blanking_rules
  def
}

demo_cat <- function() {
  make_category(
    "Demo", label = "Demo vars", contacts = "a@example.org",
    variables = list(
      list(name = "Sex", type = "categorical"),
      list(name = "Age_EX", type = "continuous")
    )
  )
}

gly_cat <- function() {
  make_category(
    "Gly", contacts = "b@example.org",
    variables = list(
      list(name = "Fast_EX", type = "categorical"),
      list(name = "FG_EX", type = "continuous", tags = c("fasting_dependent"))
    ),
    blanking_rules = list(list(when = "Fast_EX == 0", set_na = list(list(group = "fasting_dependent"))))
  )
}

test_that("is_core_category identifies the dbGAP_variables category (D15)", {
  expect_false(is_core_category(demo_cat()))
  expect_true(is_core_category(read_definition(category_path("dbGAP_variables"))))
})

test_that("composing two categories implicitly prepends the bundled core category (D15)", {
  study <- compose_definitions(list(demo_cat(), gly_cat()), name = "Test_Study", version = "1.0")

  expect_identical(definition_kind(study), "study")
  expect_identical(definition_categories(study), c("dbGAP_variables", "Demo", "Gly"))

  sources <- study$harmonization$sources
  expect_length(sources, 3)
  expect_identical(
    vapply(sources, `[[`, character(1), "category_name"),
    c("dbGAP_variables", "Demo", "Gly")
  )
  expect_identical(sources[[1]]$file, "variable_category_dbGAP_variables.yaml")

  # 5 core variables + 2 + 2, each stamped with its source category
  expect_length(study$variables, 9)
  expect_identical(study$variables[[1]]$name, "Cohort")
  expect_identical(study$variables[[1]]$category, "dbGAP_variables")
  expect_identical(study$variables[[6]]$category, "Demo")
  expect_identical(study$variables[[9]]$category, "Gly")
})

test_that("an explicitly included core category is not duplicated and keeps its position", {
  core <- read_definition(category_path("dbGAP_variables"))
  study <- compose_definitions(list(demo_cat(), core), name = "S", version = "1")
  expect_identical(definition_categories(study), c("Demo", "dbGAP_variables"))
  expect_length(study$harmonization$sources, 2)
})

test_that("three-category composition keeps input order after the core (demo of D9 stamping)", {
  extra <- make_category("Extra", variables = list(list(name = "BMI_EX", type = "continuous")))
  study <- compose_definitions(list(demo_cat(), gly_cat(), extra), name = "S", version = "1")
  expect_identical(definition_categories(study), c("dbGAP_variables", "Demo", "Gly", "Extra"))
})

test_that("a variable defined in two categories fails with both names listed (D13)", {
  clash <- make_category("Clash", variables = list(list(name = "Age_EX", type = "continuous")))
  expect_error(
    compose_definitions(list(demo_cat(), clash), name = "S", version = "1"),
    "'Age_EX' \\(in Demo and Clash\\)"
  )
})

test_that("missing_codes and visit_placeholder must agree across categories (D13)", {
  odd_codes <- demo_cat()
  odd_codes$harmonization$missing_codes <- list(categorical = "-999", continuous = NA)
  expect_error(
    compose_definitions(list(odd_codes, gly_cat()), name = "S", version = "1"),
    "'missing_codes' differs between categories"
  )

  odd_visit <- demo_cat()
  odd_visit$harmonization$visit_placeholder <- "_VISIT"
  expect_error(
    compose_definitions(list(odd_visit, gly_cat()), name = "S", version = "1"),
    "'visit_placeholder' differs between categories"
  )
})

test_that("blanking rules are concatenated and resolve against the merged tag union (D13)", {
  other <- make_category(
    "Other",
    variables = list(list(name = "INS_EX", type = "continuous", tags = c("insulin_like"))),
    blanking_rules = list(list(when = "Fast_EX == 0", set_na = list(list(group = "insulin_like"))))
  )
  study <- compose_definitions(list(gly_cat(), other), name = "S", version = "1")
  expect_length(study$blanking_rules, 2)
  expect_identical(study$blanking_rules[[1]]$set_na[[1]]$group, "fasting_dependent")
  expect_identical(study$blanking_rules[[2]]$set_na[[1]]$group, "insulin_like")
  expect_true(validate_definition(study)$valid)
})

test_that("composition supplies study-level defaults and unions contacts (D11)", {
  study <- compose_definitions(list(demo_cat(), gly_cat()), name = "My_Study", version = "2")
  expect_identical(study$harmonization$output_file_pattern, "{COHORT}_{PHASE}_{EXAM}_{ANALYST}_{DATE}_{LABEL}")
  expect_identical(study$harmonization$label, "My_Study")
  expect_true(all(c("a@example.org", "b@example.org") %in% study$harmonization$contacts))

  custom <- compose_definitions(
    list(demo_cat()), name = "My_Study", version = "2",
    label = "Custom", output_file_pattern = "{COHORT}_{EXAM}", contacts = "c@example.org"
  )
  expect_identical(custom$harmonization$label, "Custom")
  expect_identical(custom$harmonization$output_file_pattern, "{COHORT}_{EXAM}")
  expect_identical(custom$harmonization$contacts, "c@example.org")
})

test_that("a study-level input is rejected", {
  study_input <- list(
    harmonization = list(name = "Already_A_Study", version = "1"),
    variables = list(list(name = "X", type = "string"))
  )
  expect_error(
    compose_definitions(list(demo_cat(), study_input), name = "S", version = "1"),
    "'Already_A_Study' is a study-level definition"
  )
})

test_that("the same category twice is rejected", {
  expect_error(
    compose_definitions(list(demo_cat(), demo_cat()), name = "S", version = "1"),
    "Duplicate category input"
  )
})

test_that("path inputs are read and recorded by basename in sources (D10)", {
  study <- compose_definitions(
    list(category_path("Demographic_variables"), category_path("Glycemic_variables")),
    name = "S", version = "1"
  )
  files <- vapply(study$harmonization$sources, `[[`, character(1), "file")
  expect_identical(files, c(
    "variable_category_dbGAP_variables.yaml",
    "variable_category_Demographic_variables.yaml",
    "variable_category_Glycemic_variables.yaml"
  ))
  versions <- vapply(study$harmonization$sources, `[[`, character(1), "version")
  expect_identical(versions, c("1", "1", "1"))
})

test_that("composing the whole bundled library reproduces the v1.7 variable set (milestone 8 demo)", {
  paths <- list.files(categories_dir(), pattern = "\\.yaml$", full.names = TRUE)
  study <- compose_definitions(as.list(paths), name = "TOPMed_Prediabetes_composed", version = "1.7")

  v17 <- read_definition(
    testthat::test_path("..", "..", "inst", "harmonizations", "topmed_prediabetes_v1.7.yaml")
  )
  expect_setequal(
    vapply(study$variables, function(v) v$name, character(1)),
    vapply(v17$variables, function(v) v$name, character(1))
  )
  expect_length(study$blanking_rules, length(v17$blanking_rules))
  expect_length(study$harmonization$sources, 10)
})

test_that("definition_categories returns the category_name for a category-level definition", {
  expect_identical(definition_categories(demo_cat()), "Demo")
})

test_that("compose -> write -> read -> decompose round-trips each category (milestone 8)", {
  study <- compose_definitions(list(demo_cat(), gly_cat()), name = "S", version = "1")
  path <- tempfile(fileext = ".yaml")
  write_definition(study, path)
  reread <- read_definition(path)
  expect_length(reread$harmonization$sources, 3)

  parts <- decompose_definition(reread)
  expect_identical(names(parts), c("dbGAP_variables", "Demo", "Gly"))
  for (part in parts) expect_identical(definition_kind(part), "category")

  # variables come back exactly as authored (category stamp stripped)
  expect_equal(parts$Demo$variables, demo_cat()$variables)
  expect_equal(parts$Gly$variables, gly_cat()$variables)
  expect_equal(
    parts$dbGAP_variables$variables,
    read_definition(category_path("dbGAP_variables"))$variables
  )

  # the blanking rule travels back to the category holding its tagged variables
  expect_null(parts$Demo$blanking_rules)
  expect_equal(parts$Gly$blanking_rules, gly_cat()$blanking_rules)

  # version restored from the study's sources entries
  expect_identical(parts$Demo$harmonization$version, "1")
})

test_that("decompose_definition rejects a category definition and an uncategorized study", {
  expect_error(decompose_definition(demo_cat()), "study-level definition")

  v17 <- read_definition(
    testthat::test_path("..", "..", "inst", "harmonizations", "topmed_prediabetes_v1.7.yaml")
  )
  expect_error(decompose_definition(v17), "without a 'category' field: Cohort")
})
