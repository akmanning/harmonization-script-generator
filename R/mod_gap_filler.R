# Catalog Gap Filler tab (milestone 11): a dedicated workflow for filling a
# category's per-exam mapping gaps from the ingested catalog. Left to right:
# pick the working category + exam, see the category's definition variables
# with their mapping status, search the catalog into a multi-select basket,
# and map the basket to the selected gap - building one in-progress mapping
# CSV per (exam, category) that can be saved (D14 filename convention) or
# adopted into state$mappings as a category slice. The core dbGAP_variables
# category is excluded throughout: its rows are auto-generated (D15).

#' Gap Filler module UI
#' @param id module id
#' @return a tagList
#' @export
mod_gap_filler_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("gate")),
    fluidRow(
      column(
        3,
        bslib::card(
          bslib::card_header("1. Definition & scope"),
          selectInput(ns("category"), "Working category", choices = character(0)),
          numericInput(ns("exam"), "Exam", value = 1, min = 1, step = 1),
          fileInput(ns("load_csv"), "Load an existing category mapping CSV", accept = ".csv"),
          downloadButton(ns("save_csv"), "Save mapping CSV", class = "btn-sm"),
          actionButton(ns("adopt"), "Adopt into study", class = "btn-primary btn-sm",
                       style = "margin-top: 4px;"),
          uiOutput(ns("working_status"))
        )
      ),
      column(
        4,
        bslib::card(
          bslib::card_header("2. Gaps in this category"),
          DT::DTOutput(ns("gaps")),
          uiOutput(ns("target_status"))
        )
      ),
      column(
        5,
        bslib::card(
          bslib::card_header("3. Working mapping rows (this exam & category)"),
          DT::DTOutput(ns("working_rows")),
          actionButton(ns("remove_rows"), "Remove selected rows", class = "btn-sm btn-outline-danger")
        )
      )
    ),
    bslib::card(
      bslib::card_header("4. Catalog search - build a basket, then 'Use basket as sources'"),
      mod_variable_search_ui(ns("search"), multiple = TRUE)
    )
  )
}

#' Gap Filler module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `working_definition`, `gap_status`,
#'   `working_data`, `current_target`
#' @export
mod_gap_filler_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    search <- mod_variable_search_server("search", state, selection = "multiple")

    work_dir <- file.path(tempdir(), paste0("hsgen_gapfiller_", session$token))
    dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)

    # one in-progress mapping per (exam, category): key "exam|category" ->
    # list(path, data); the CSV on disk always holds the current rows
    working <- reactiveVal(list())
    pending_details <- reactiveVal(NULL)

    empty_mapping <- function() {
      as.data.frame(
        stats::setNames(rep(list(character(0)), length(MAPPING_CSV_COLUMNS)), MAPPING_CSV_COLUMNS),
        stringsAsFactors = FALSE
      )
    }

    output$gate <- renderUI({
      if (is.null(state$definition())) {
        gate_message(paste(
          "No harmonization definition is active - a bundled category can still be",
          "worked on below, but 'Adopt into study' needs an active definition",
          "(Project setup)."
        ))
      }
    })

    # ---- scope: category + exam --------------------------------------------------
    # categories of the active definition (minus the auto-generated core, D15),
    # plus the bundled category library loadable directly here
    observe({
      def <- state$definition()
      active_cats <- if (is.null(def)) character(0) else {
        setdiff(
          tryCatch(definition_categories(def), error = function(e) character(0)),
          CORE_CATEGORY_NAME
        )
      }
      bundled_dir <- system.file("harmonizations", "categories", package = "hsgen")
      bundled <- list.files(bundled_dir, pattern = "\\.ya?ml$", full.names = TRUE)
      bundled_names <- vapply(bundled, function(p) {
        tryCatch(read_definition(p, validate = FALSE)$harmonization$category_name %||% basename(p),
                 error = function(e) basename(p))
      }, character(1))
      keep <- bundled_names != CORE_CATEGORY_NAME
      choices <- list(
        "Active definition" = active_cats,
        "Bundled category library" = stats::setNames(bundled[keep], bundled_names[keep])
      )
      choices <- choices[vapply(choices, length, integer(1)) > 0]
      updateSelectInput(session, "category", choices = choices,
                        selected = isolate(input$category) %||% NULL)
    })

    # the working scope as a category-level definition slice
    working_definition <- reactive({
      sel <- input$category
      if (is.null(sel) || !nzchar(sel)) return(NULL)
      if (file.exists(sel)) return(notify_errors(read_definition(sel)))
      def <- state$definition()
      if (is.null(def)) return(NULL)
      if (definition_kind(def) == "category") {
        if (identical(def$harmonization$category_name, sel)) return(def)
        return(NULL)
      }
      keep <- vapply(def$variables, function(v) identical(v$category, sel), logical(1))
      if (!any(keep)) return(NULL)
      list(
        harmonization = list(
          category_name = sel,
          version = def$harmonization$version %||% "1",
          visit_placeholder = def$harmonization$visit_placeholder %||% "_EX"
        ),
        variables = lapply(def$variables[keep], function(v) {
          v$category <- NULL
          v
        })
      )
    })

    current_category <- reactive({
      wd <- working_definition()
      if (is.null(wd)) NULL else wd$harmonization$category_name
    })

    working_key <- reactive({
      req(current_category(), !is.na(input$exam %||% NA))
      sprintf("%s|%s", input$exam, current_category())
    })

    working_entry <- reactive(working()[[working_key()]])

    working_data <- reactive({
      w <- working_entry()
      if (is.null(w)) empty_mapping() else w$data
    })

    write_working <- function(data) {
      category <- current_category()
      prefix <- tolower(state$config()$project$cohort_label %||% "mapping")
      # D14 filename convention: ..._exam<N>_<category>.csv
      path <- file.path(work_dir, sprintf("%s_exam%s_%s.csv", prefix, input$exam, category))
      readr::write_csv(data, path, na = "")
      w <- working()
      w[[working_key()]] <- list(path = path, data = data)
      working(w)
    }

    # ---- pane 2: gap list ---------------------------------------------------------
    # coverage of the category slice against the study's mapping for this exam
    # PLUS the in-progress working rows, so new assignments update it live
    gap_status <- reactive({
      wd <- working_definition()
      req(wd, !is.na(input$exam %||% NA))
      study_entry <- state$mappings()[[as.character(input$exam)]]
      combined <- rbind(
        if (!is.null(study_entry)) study_entry$parsed$data[, MAPPING_CSV_COLUMNS, drop = FALSE],
        working_data()
      )
      coverage_status_for_exam(combined, wd, input$exam)
    })

    output$gaps <- DT::renderDT({
      status <- gap_status()
      DT::datatable(status, rownames = FALSE, selection = "single",
                    options = list(pageLength = 15, dom = "tip")) |>
        DT::formatStyle("status",
                        backgroundColor = DT::styleEqual(
                          COVERAGE_STATUSES,
                          c("#d4edda", "#d1ecf1", "#e2e3e5", "#fff3cd", "#f8d7da")
                        ))
    })

    # selecting a gap sets the current target for basket assignment
    current_target <- reactive({
      sel <- input$gaps_rows_selected
      status <- gap_status()
      wd <- working_definition()
      if (is.null(sel) || length(sel) == 0 || is.null(wd) || sel > nrow(status)) return(NULL)
      list(
        name = status$expanded_name[sel],
        type = wd$variables[[sel]]$type,
        status = status$status[sel]
      )
    })

    output$target_status <- renderUI({
      target <- current_target()
      if (is.null(target)) {
        return(gate_message("Select a gap above - it becomes the target for 'Use basket as sources'."))
      }
      div(class = "alert alert-info",
          sprintf("Current target: %s (%s; currently %s)", target$name, target$type, target$status))
    })

    # ---- pane 3: working rows ------------------------------------------------------
    output$working_rows <- DT::renderDT({
      data <- working_data()
      if (nrow(data) == 0) {
        return(DT::datatable(data.frame(message = "No rows yet - map a basket to a gap below."),
                             rownames = FALSE, selection = "none", options = list(dom = "t")))
      }
      show_cols <- c("variable_name", "variable_accession", "dataset_accession",
                     "needs_derived", "final_variable_name", "final_data_type",
                     "source_type", "note")
      DT::datatable(data[, show_cols, drop = FALSE], rownames = TRUE, selection = "multiple",
                    options = list(pageLength = 10, dom = "tip", scrollX = TRUE))
    })

    observeEvent(input$remove_rows, {
      sel <- input$working_rows_rows_selected
      req(length(sel) > 0)
      write_working(working_data()[-sel, , drop = FALSE])
    })

    output$working_status <- renderUI({
      w <- working_entry()
      if (is.null(w)) return(NULL)
      p(class = "text-muted", sprintf("%d row(s) in %s", nrow(w$data), basename(w$path)))
    })

    # ---- pane 4: map the basket to the current target ------------------------------
    open_assignment_modal <- function(details) {
      target <- current_target()
      if (is.null(target)) {
        showNotification("Select a gap in pane 2 first - it is the target the basket maps to.",
                         type = "warning")
        return()
      }
      pending_details(details)
      showModal(modalDialog(
        title = sprintf("Map %d source(s) to %s", length(details), target$name),
        if (length(details) == 1) {
          selectInput(ns("assign_source_type"), "source_type",
                      choices = c("dbgap_variable", "derived"))
        } else {
          p(sprintf(paste(
            "%d sources: one 'derived' row for %s plus one 'helper' row per source",
            "(the ARIC multi-source convention)."), length(details), target$name))
        },
        textInput(ns("assign_note"), "Note"),
        checkboxInput(ns("assign_merge_keys"),
                      "Auto-add SUBJECT_ID merge-key rows for new datasets", value = TRUE),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("assign_confirm"), "Insert row(s)", class = "btn-primary")
        )
      ))
    }

    observeEvent(search$use_many_as_sources(), {
      event <- search$use_many_as_sources()
      req(event)
      open_assignment_modal(event$details)
    })
    # the detail card's single-variable action works here too, as a basket of one
    observeEvent(search$use_as_source(), {
      event <- search$use_as_source()
      req(event)
      open_assignment_modal(list(event$detail))
    })

    # merge-key rows for datasets the working mapping doesn't cover yet: each
    # dataset used needs a row selecting its SUBJECT_ID column (SPEC 4.3)
    auto_merge_key_rows <- function(new_rows, existing) {
      combined <- rbind(existing, new_rows)
      used <- unique(trimws(new_rows$dataset_accession))
      used <- used[!is.na(used) & nzchar(used)]
      has_key <- unique(trimws(combined$dataset_accession[
        !is.na(combined$variable_name) & toupper(trimws(combined$variable_name)) == "SUBJECT_ID"
      ]))
      out <- NULL
      for (dataset in setdiff(used, has_key)) {
        hits <- notify_errors(search_variables(
          query = "subject_id", study_accession = state$active_study(),
          dataset_accession = dataset
        )) %||% data.frame()
        hits <- hits[toupper(trimws(hits$var_name)) == "SUBJECT_ID", , drop = FALSE]
        if (nrow(hits) == 0) {
          showNotification(sprintf(
            "No SUBJECT_ID column found in the catalog for dataset %s - add its merge-key row manually.",
            dataset
          ), type = "warning")
          next
        }
        h <- hits[1, ]
        out <- rbind(out, data.frame(
          accession = h$study_accession %||% NA_character_,
          cohort_label = state$config()$project$cohort_label %||% NA_character_,
          dataset_accession = h$dataset_accession,
          dataset_name = h$dataset_name %||% NA_character_,
          dataset_description = h$dataset_description %||% NA_character_,
          variable_accession = h$phv_id,
          variable_name = h$var_name,
          variable_description = h$description %||% NA_character_,
          useTF = "TRUE", needs_derived = "M",
          final_variable_name = NA_character_, final_data_type = NA_character_,
          source_type = "merge_key",
          note = "SUBJECT_ID merge key (auto-added by the Gap Filler)",
          category = current_category(),
          stringsAsFactors = FALSE
        )[, MAPPING_CSV_COLUMNS])
      }
      out
    }

    observeEvent(input$assign_confirm, {
      removeModal()
      details <- pending_details()
      target <- current_target()
      req(details, target)
      cohort_label <- state$config()$project$cohort_label %||% NA_character_
      note <- if (nzchar(input$assign_note %||% "")) input$assign_note else NA_character_

      new_rows <- notify_errors({
        if (length(details) == 1) {
          mapping_row_from_detail(
            details[[1]],
            final_variable_name = target$name, final_data_type = target$type,
            cohort_label = cohort_label,
            source_type = input$assign_source_type %||% "dbgap_variable",
            note = note, category = current_category()
          )
        } else {
          derived_mapping_rows(
            details,
            final_variable_name = target$name, final_data_type = target$type,
            cohort_label = cohort_label, note = note, category = current_category()
          )
        }
      })
      req(new_rows)
      if (isTRUE(input$assign_merge_keys)) {
        new_rows <- rbind(new_rows, auto_merge_key_rows(new_rows, working_data()))
      }
      write_working(rbind(working_data(), new_rows))
      pending_details(NULL)
      showNotification(sprintf("Added %d row(s) for %s.", nrow(new_rows), target$name),
                       type = "message")
    })

    # ---- working files: load / save / adopt ----------------------------------------
    observeEvent(input$load_csv, {
      staged <- file.path(work_dir, input$load_csv$name)
      file.copy(input$load_csv$datapath, staged, overwrite = TRUE)
      loaded <- notify_errors({
        parsed <- parse_mapping_csv(staged)
        if (is.na(parsed$exam)) {
          stop("Could not infer an exam number from '", input$load_csv$name,
               "' - include 'exam<N>' in the filename.", call. = FALSE)
        }
        if (is.na(parsed$category)) {
          stop("'", input$load_csv$name, "' has no category (column or ",
               "'..._exam<N>_<category>.csv' filename) - not a category mapping file.", call. = FALSE)
        }
        if (identical(parsed$category, CORE_CATEGORY_NAME)) {
          stop("The core '", CORE_CATEGORY_NAME, "' category is auto-generated (D15) ",
               "and has no gaps to fill.", call. = FALSE)
        }
        parsed
      })
      if (is.null(loaded)) return()
      w <- working()
      w[[sprintf("%s|%s", loaded$exam, loaded$category)]] <- list(path = staged, data = loaded$data)
      working(w)
      updateNumericInput(session, "exam", value = loaded$exam)
      if (!identical(current_category(), loaded$category)) {
        # works when the category is one of the active definition's; a
        # bundled-library scope keeps its file-path choice value
        updateSelectInput(session, "category", selected = loaded$category)
      }
      showNotification(sprintf("Loaded %s (exam %s, category %s, %d rows).",
                               input$load_csv$name, loaded$exam, loaded$category,
                               nrow(loaded$data)), type = "message")
    })

    output$save_csv <- downloadHandler(
      filename = function() {
        w <- working_entry()
        if (!is.null(w)) basename(w$path) else sprintf("mapping_exam%s_%s.csv", input$exam, current_category())
      },
      content = function(file) {
        w <- working_entry()
        req(w)
        file.copy(w$path, file, overwrite = TRUE)
      }
    )

    observeEvent(input$adopt, {
      def <- state$definition()
      if (is.null(def)) {
        showNotification("Load a harmonization definition first (Project setup).", type = "error")
        return()
      }
      w <- working_entry()
      if (is.null(w) || nrow(w$data) == 0) {
        showNotification("Nothing to adopt - the working mapping has no rows.", type = "warning")
        return()
      }
      exam <- as.character(input$exam)
      category <- current_category()
      entry <- notify_errors({
        existing <- state$mappings()[[exam]]
        slices <- if (is.null(existing)) list() else entry_slices(existing)
        parsed <- parse_mapping_csv(w$path, exam = input$exam, category = category)
        slices[[category]] <- list(
          name = basename(w$path), path = w$path, parsed = parsed,
          validation = validate_mapping(parsed, def)
        )
        compose_mapping_entry(slices, def, state$config(), exam, dir = work_dir)
      })
      if (is.null(entry)) return()
      mappings <- state$mappings()
      mappings[[exam]] <- entry
      state$mappings(mappings)
      showNotification(sprintf(
        "Adopted %s as exam %s's '%s' slice - see Mapping review / Generate.",
        basename(w$path), exam, category
      ), type = "message")
    })

    list(
      working_definition = working_definition,
      gap_status = gap_status,
      working_data = working_data,
      current_target = current_target
    )
  })
}
