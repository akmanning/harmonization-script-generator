#' @import shiny
NULL

#' Shared reactive state passed to every tab module
#'
#' A plain list of `reactiveVal`s - the single source of truth the eight tab
#' modules read and write. All business logic lives in the tested package
#' functions; this is only the wiring between them.
#'
#' - `catalog_rev`: bumped after every ingestion so study lists and search
#'   results re-query the catalog.
#' - `active_study`: accession of the study the app is working against.
#' - `config`/`config_path`: the active project configuration (SPEC 2.4).
#' - `definition`/`definition_path`: the active harmonization definition (SPEC 2.3).
#' - `definition_sources`: provenance of the active definition's bundled
#'   category loads - a list of `{file, category_name, version}` entries
#'   (D10), or `NULL` when the definition did not come from category files.
#' - `rules`/`rules_path`: the active cleaning-rule library (SPEC 5.3).
#' - `mappings`: named list keyed by exam; each entry is
#'   `list(name, path, parsed, validation, slices)` where `path` always
#'   points at a CSV holding the *current composed* rows (rows inserted in
#'   the Mapping review tab are written back to a working copy so generation
#'   re-parses the truth) and `slices` holds the per-category uploads that
#'   compose into it (milestone 10; see [compose_mapping_entry()]).
#'
#' @return the state list
#' @export
app_state <- function() {
  list(
    catalog_rev = reactiveVal(0L),
    active_study = reactiveVal(NULL),
    config = reactiveVal(NULL),
    config_path = reactiveVal(NULL),
    definition = reactiveVal(NULL),
    definition_path = reactiveVal(NULL),
    definition_sources = reactiveVal(NULL),
    rules = reactiveVal(list(exams = list())),
    rules_path = reactiveVal(NULL),
    mappings = reactiveVal(list())
  )
}

#' TRUE while any uploaded mapping has an error-severity finding
#'
#' The Generate tab's gate (SPEC 3.7: generation is disabled while any
#' validation error exists).
#'
#' @param state an [app_state()] list
#' @return a reactive logical
#' @export
state_has_validation_errors <- function(state) {
  reactive({
    mappings <- state$mappings()
    any(vapply(mappings, function(m) !isTRUE(m$validation$valid), logical(1)))
  })
}

#' Re-compose and re-validate every uploaded mapping
#'
#' Called whenever the active definition (or project configuration) changes
#' so findings - and the auto-generated core rows, which come from the
#' configuration (D15) - never go stale. Each exam's category slices are
#' composed into one study mapping before validating (milestone 10).
#'
#' @param state an [app_state()] list (used inside an observer/reactive context)
#' @return invisibly, the updated mappings list
#' @export
state_revalidate_mappings <- function(state) {
  definition <- state$definition()
  mappings <- state$mappings()
  if (is.null(definition) || length(mappings) == 0) return(invisible(mappings))
  config <- state$config()
  for (exam in names(mappings)) {
    entry <- mappings[[exam]]
    mappings[[exam]] <- compose_mapping_entry(
      entry_slices(entry), definition, config, exam,
      dir = dirname(entry$path)
    )
  }
  state$mappings(mappings)
  invisible(mappings)
}

#' The app's top-level UI: one nav panel per SPEC section 3 tab
#' @return a [bslib::page_navbar()] tag
#' @export
app_ui <- function() {
  bslib::page_navbar(
    title = "Harmonization Script Generator",
    id = "main_nav",
    theme = bslib::bs_theme(version = 5, preset = "shiny"),
    bslib::nav_panel("1. Study ingestion", mod_ingest_ui("ingest")),
    bslib::nav_panel("2. Project setup", mod_project_ui("project")),
    bslib::nav_panel("3. Target editor", mod_target_editor_ui("target")),
    bslib::nav_panel("4. Mapping upload", mod_mapping_upload_ui("mapping_upload")),
    bslib::nav_panel("5. Gap filler", mod_gap_filler_ui("gap_filler")),
    bslib::nav_panel("6. Mapping review", mod_mapping_review_ui("mapping_review")),
    bslib::nav_panel("7. Rule editor", mod_rule_editor_ui("rules")),
    bslib::nav_panel("8. Generate", mod_generate_ui("generate")),
    bslib::nav_panel("9. Coverage report", mod_coverage_ui("coverage"))
  )
}

#' The app's top-level server: instantiate shared state and the tab modules
#' @param input,output,session standard Shiny server arguments
#' @export
app_server <- function(input, output, session) {
  state <- app_state()

  ingest <- mod_ingest_server("ingest", state)
  mod_project_server("project", state)
  mod_target_editor_server("target", state)
  mod_mapping_upload_server("mapping_upload", state)
  mod_gap_filler_server("gap_filler", state)
  mod_mapping_review_server("mapping_review", state)
  mod_rule_editor_server("rules", state)
  generate <- mod_generate_server("generate", state)
  mod_coverage_server("coverage", state)

  # machine-readable state for shinytest2 (assert exported values, not pixels)
  exportTestValues(
    active_study = state$active_study(),
    definition_name = state$definition()$harmonization$name,
    definition_categories = if (is.null(state$definition())) character(0)
                            else definition_categories(state$definition()),
    definition_source_categories = vapply(
      state$definition_sources() %||% list(),
      function(s) s$category_name, character(1)
    ),
    ingest_summary = ingest$last_summary(),
    mapping_exams = names(state$mappings()),
    mapping_valid = vapply(state$mappings(), function(m) isTRUE(m$validation$valid), logical(1)),
    error_finding_count = sum(vapply(
      state$mappings(),
      function(m) sum(m$validation$findings$severity == "error"), integer(1)
    )),
    can_generate = generate$can_generate(),
    generated_files = generate$last_result()$files
  )
}

#' Launch the harmonization script generator app
#'
#' @param ... passed to [shiny::shinyApp()] (e.g. `options = list(port = ...)`)
#' @return a [shiny::shinyApp()] object
#' @export
run_app <- function(...) {
  shinyApp(ui = app_ui(), server = app_server, ...)
}

# ---- small UI helpers shared by the modules --------------------------------

#' A findings data.frame rendered as a DT table with severity coloring
#' @keywords internal
#' @noRd
findings_datatable <- function(findings) {
  DT::datatable(
    findings,
    rownames = FALSE,
    options = list(pageLength = 25, dom = "ltip"),
    selection = "none"
  ) |>
    DT::formatStyle(
      "severity",
      target = "row",
      backgroundColor = DT::styleEqual(
        c("error", "warning", "info"),
        c("#f8d7da", "#fff3cd", "#d1ecf1")
      )
    )
}

#' Standard "this tab needs X first" placeholder
#' @keywords internal
#' @noRd
gate_message <- function(text) {
  div(class = "alert alert-secondary", text)
}

#' Run `expr`, turning any error into a notification; returns NULL on error
#' @keywords internal
#' @noRd
notify_errors <- function(expr, session = getDefaultReactiveDomain()) {
  tryCatch(expr, error = function(e) {
    showNotification(conditionMessage(e), type = "error", duration = 10, session = session)
    NULL
  })
}
