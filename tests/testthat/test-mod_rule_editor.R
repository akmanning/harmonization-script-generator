# Rule editor module (mod_rule_editor.R): live generated-code preview via
# the milestone-4 codegen, save/remove guarded by compilation, and catalog-
# driven proposals.

library(shiny)

rule_editor_state <- function() {
  state <- app_state()
  state$definition(v17_definition())
  state$mappings(list("4" = mapping_state_entry(validate = FALSE)))
  state
}

test_that("the live preview compiles valid YAML and surfaces errors for bad YAML", {
  with_temp_catalog({
    state <- rule_editor_state()
    testServer(mod_rule_editor_server, args = list(state = state), {
      session$setInputs(exam = "4", variable = "Fast_E4")
      session$setInputs(rule_yaml = "rule: map_values\ninput: Fast_E4\nmapping: {T: '-9'}\nna_to: '-9'")
      p <- preview()
      expect_null(p$error)
      expect_match(p$code, "Fast_E4")
      expect_equal(output$preview_code, p$code)

      session$setInputs(rule_yaml = "rule: no_such_rule")
      expect_true(nzchar(preview()$error))
      expect_equal(output$preview_code, "")
    })
  })
})

test_that("save stores a compiled entry; invalid entries never land; remove prunes", {
  with_temp_catalog({
    state <- rule_editor_state()
    testServer(mod_rule_editor_server, args = list(state = state), {
      session$setInputs(exam = "4", variable = "Fast_E4")
      session$setInputs(rule_yaml = "rule: map_values\ninput: Fast_E4\nmapping: {T: '-9'}\nna_to: '-9'")
      session$setInputs(save_rule = 1)
      expect_equal(rules_get_entry(state$rules(), 4, "Fast_E4")$rule, "map_values")

      session$setInputs(rule_yaml = "rule: no_such_rule")
      session$setInputs(save_rule = 2)
      expect_equal(rules_get_entry(state$rules(), 4, "Fast_E4")$rule, "map_values") # unchanged

      session$setInputs(remove_rule = 1)
      expect_null(rules_get_entry(state$rules(), 4, "Fast_E4"))
      expect_null(state$rules()$exams[["4"]])
    })
  })
})

test_that("rules file round-trips through the module (load populates state)", {
  with_temp_catalog({
    state <- rule_editor_state()
    rules_path <- system.file("examples", "ARIC", "rules.yaml", package = "hsgen")
    testServer(mod_rule_editor_server, args = list(state = state), {
      session$setInputs(rules_file = file_input_value(rules_path, names = "rules.yaml"))
      expect_gt(length(state$rules()$exams[["4"]]), 10)
      expect_equal(state$rules_path(), "rules.yaml")

      # selecting a variable that has a stored rule targets it in the editor
      session$setInputs(exam = "4", variable = "T2D_self_report_E4")
      expect_equal(rules_get_entry(state$rules(), "4", "T2D_self_report_E4")$rule, "map_values")
    })
  })
})

test_that("catalog-driven proposal produces a compilable map_values rule (integration)", {
  with_temp_catalog({
    ingest_ministudy()
    definition <- v17_definition()
    mapping <- mapping_state_entry(validate = FALSE)$parsed$data
    row <- mapping[!is.na(mapping$final_variable_name) &
                     mapping$final_variable_name == "T2D_self_report_E4" &
                     !is.na(mapping$variable_accession) & nzchar(mapping$variable_accession), ][1, ]
    observed <- enum_codes_for_base(row$variable_accession)
    expect_gt(length(observed), 0) # PHXB6C coded values from the ministudy var_report

    proposal <- propose_rule(row, 4, observed, definition)
    expect_equal(proposal$rule, "map_values")
    # residual dbGaP yes/no codes resolve to the definition coding / missing code
    expect_true(all(unlist(proposal$mapping) %in% c(names_from <- c("0", "1", "-9"))))
    # and the proposal compiles through the same preview path the UI uses
    p <- preview_rule_entry_yaml(yaml::as.yaml(proposal), output = "T2D_self_report_E4")
    expect_null(p$error)
  })
})
