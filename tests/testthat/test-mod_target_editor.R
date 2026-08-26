# Target editor module (mod_target_editor.R): definition CRUD forms,
# reorder, blanking rules, live validation, and the seed-from-catalog flow.

library(shiny)

set_variable_form <- function(session, name, type = "categorical", coding = "",
                              exam_specific = FALSE, derivation_rule = "",
                              derivation_yaml = "", units = "", tags = "",
                              category = "") {
  session$setInputs(
    var_name = name, var_type = type, var_exam_specific = exam_specific,
    var_units = units, var_tags = tags, var_description = "",
    var_coding = coding, var_derivation_rule = derivation_rule,
    var_derivation_yaml = derivation_yaml, var_category = category
  )
}

test_that("new definition + add/update/move/remove variables through the form", {
  with_temp_catalog({
    state <- app_state()
    testServer(mod_target_editor_server, args = list(state = state), {
      session$setInputs(new_name = "Mini_Harm", new_version = "0.1")
      session$setInputs(new_definition = 1)
      expect_equal(state$definition()$harmonization$name, "Mini_Harm")

      set_variable_form(session, "Sex", coding = "1 = male\n2 = female")
      session$setInputs(add_variable = 1)
      set_variable_form(session, "Age_EX", type = "continuous", exam_specific = TRUE, units = "years")
      session$setInputs(add_variable = 2)
      def <- state$definition()
      expect_equal(vapply(def$variables, `[[`, character(1), "name"), c("Sex", "Age_EX"))
      expect_equal(def$variables[[1]]$coding, list("1" = "male", "2" = "female"))
      expect_true(validation()$valid)

      # duplicate names are rejected (definition unchanged)
      set_variable_form(session, "Sex")
      session$setInputs(add_variable = 3)
      expect_equal(length(state$definition()$variables), 2)

      # update in place via the selected row
      session$setInputs(variables_rows_selected = 2)
      set_variable_form(session, "Age_EX", type = "continuous", exam_specific = TRUE,
                        units = "years", tags = "demog, core")
      session$setInputs(variables_rows_selected = 2) # re-select (form fill overwrote inputs)
      session$setInputs(update_variable = 1)
      expect_equal(unlist(state$definition()$variables[[2]]$tags), c("demog", "core"))

      # move down then remove
      session$setInputs(variables_rows_selected = 1)
      session$setInputs(move_down = 1)
      expect_equal(state$definition()$variables[[2]]$name, "Sex")
      session$setInputs(variables_rows_selected = 2)
      session$setInputs(remove = 1)
      expect_equal(vapply(state$definition()$variables, `[[`, character(1), "name"), "Age_EX")
    })
  })
})

test_that("derivation rules and blanking rules attach through the form and validate", {
  with_temp_catalog({
    state <- app_state()
    state$definition(definition_new("Mini_Harm", "0.1"))
    testServer(mod_target_editor_server, args = list(state = state), {
      set_variable_form(session, "Fast_EX", type = "categorical", exam_specific = TRUE,
                        coding = "0 = no\n1 = yes")
      session$setInputs(add_variable = 1)
      set_variable_form(session, "GLU_EX", type = "continuous", exam_specific = TRUE)
      session$setInputs(add_variable = 2)
      set_variable_form(session, "FG_EX", type = "continuous", exam_specific = TRUE,
                        derivation_rule = "conditional_value",
                        derivation_yaml = "value_from: GLU_EX\nconditions:\n- Fast_EX == 1")
      session$setInputs(add_variable = 3)

      def <- state$definition()
      expect_equal(def$variables[[3]]$derivation$rule, "conditional_value")
      expect_equal(def$variables[[3]]$derivation$value_from, "GLU_EX")
      expect_true(validation()$valid)

      session$setInputs(blanking_yaml = "- when: Fast_EX == 0\n  set_na:\n  - FG_EX")
      session$setInputs(apply_blanking = 1)
      expect_equal(length(state$definition()$blanking_rules), 1)
      expect_true(validation()$valid)

      # a bad derivation rule type never lands in the definition
      set_variable_form(session, "Bad_EX", type = "continuous", exam_specific = TRUE,
                        derivation_rule = "conditional_value",
                        derivation_yaml = "value_from: [unclosed")
      session$setInputs(add_variable = 4)
      expect_equal(length(state$definition()$variables), 3)
    })
  })
})

test_that("the new-definition flow creates a category definition when that kind is chosen (milestone 9)", {
  with_temp_catalog({
    state <- app_state()
    testServer(mod_target_editor_server, args = list(state = state), {
      session$setInputs(new_kind = "category", new_name = "Lipid_panel",
                        new_version = "1", new_label = "Lipids")
      session$setInputs(new_definition = 1)

      def <- state$definition()
      expect_identical(definition_kind(def), "category")
      expect_equal(def$harmonization$category_name, "Lipid_panel")
      expect_equal(def$harmonization$label, "Lipids")
      expect_null(def$harmonization$name)
      expect_null(def$harmonization$output_file_pattern)
      expect_null(state$definition_sources())

      # variables added inside a category definition carry no per-variable
      # category stamp (the header's category_name is the identity)
      set_variable_form(session, "HDL_EX", type = "continuous", exam_specific = TRUE,
                        category = "Some_other_category")
      session$setInputs(add_variable = 1)
      expect_null(state$definition()$variables[[1]]$category)
      expect_true(validation()$valid)
    })
  })
})

test_that("the variable form's category select stamps variables of a study definition", {
  with_temp_catalog({
    state <- app_state()
    state$definition(definition_new("Mini_Harm", "0.1"))
    testServer(mod_target_editor_server, args = list(state = state), {
      set_variable_form(session, "HDL_EX", type = "continuous", exam_specific = TRUE,
                        category = "Lipid_variables")
      session$setInputs(add_variable = 1)
      set_variable_form(session, "Sex", coding = "1 = male\n2 = female")
      session$setInputs(add_variable = 2)

      def <- state$definition()
      expect_equal(def$variables[[1]]$category, "Lipid_variables")
      expect_null(def$variables[[2]]$category)
      expect_identical(definition_categories(def), "Lipid_variables")
      expect_true(validation()$valid)
    })
  })
})

test_that("the catalog seed action pre-fills the variable form pipeline end to end", {
  with_temp_catalog({
    ingest_ministudy()
    state <- app_state()
    state$catalog_rev(1L)
    state$active_study(MINISTUDY_ACCESSION)
    state$definition(definition_new("Mini_Harm", "0.1"))
    testServer(mod_target_editor_server, args = list(state = state), {
      # drive the embedded search module by its namespaced inputs
      session$setInputs(`search-query` = "FAST0841", `search-dataset` = "", `search-type` = "")
      session$setInputs(`search-results_rows_selected` = 1)
      session$setInputs(`search-seed_target` = 1)
      # the form-fill uses update* messages (not visible to testServer inputs),
      # but the seed event must carry the catalog detail the fill is built from
      seeded <- seed_variable_from_detail(search$seed_target()$detail)
      expect_equal(seeded$name, "FAST0841")
      expect_equal(seeded$type, "categorical")
      expect_true(length(seeded$coding) >= 2)
    })
  })
})
