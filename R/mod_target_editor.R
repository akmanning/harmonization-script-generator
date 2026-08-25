# Target editor tab (SPEC section 3.3): harmonization definition CRUD with
# form-based add/edit/reorder, coding tables, derivation rule picker, tags,
# blanking rules, live format validation, and versioned save - plus the
# embedded variable search whose "seed target variable" action pre-fills the
# form. All operations delegate to definition_edit.R / definition_yaml.R /
# definition_csv.R / definition_schema.R.

#' Target editor module UI
#' @param id module id
#' @return a tagList
#' @export
mod_target_editor_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        7,
        bslib::card(
          bslib::card_header("Definition"),
          fluidRow(
            column(3, textInput(ns("new_name"), "Name", placeholder = "TOPMed_Lipids")),
            column(2, textInput(ns("new_version"), "Version", placeholder = "0.1")),
            column(3, actionButton(ns("new_definition"), "New definition", class = "btn-outline-primary",
                                   style = "margin-top: 32px;")),
            column(4, div(style = "margin-top: 32px;",
                          downloadButton(ns("save_yaml"), "Save YAML", class = "btn-sm"),
                          downloadButton(ns("export_csv"), "Export CSV", class = "btn-sm")))
          ),
          uiOutput(ns("definition_header")),
          DT::DTOutput(ns("variables")),
          div(
            actionButton(ns("move_up"), "Move up", class = "btn-sm"),
            actionButton(ns("move_down"), "Move down", class = "btn-sm"),
            actionButton(ns("remove"), "Remove selected", class = "btn-sm btn-outline-danger")
          ),
          uiOutput(ns("validation"))
        ),
        bslib::card(
          bslib::card_header("Blanking rules (YAML)"),
          textAreaInput(ns("blanking_yaml"), NULL, rows = 5, width = "100%",
                        placeholder = "- when: \"T1D_EX == 1\"\n  set_na:\n  - group: t2d_glycemic"),
          actionButton(ns("apply_blanking"), "Apply blanking rules", class = "btn-sm btn-outline-primary")
        )
      ),
      column(
        5,
        bslib::card(
          bslib::card_header("Variable form"),
          fluidRow(
            column(6, textInput(ns("var_name"), "Name (use the _EX suffix for exam-specific)")),
            column(6, selectInput(ns("var_type"), "Type", choices = DEFINITION_VARIABLE_TYPES))
          ),
          checkboxInput(ns("var_exam_specific"), "Exam-specific (visit placeholder expanded per exam)"),
          fluidRow(
            column(6, textInput(ns("var_units"), "Units")),
            column(6, textInput(ns("var_tags"), "Tags / groups (comma-separated)"))
          ),
          textAreaInput(ns("var_description"), "Description", rows = 2, width = "100%"),
          textAreaInput(ns("var_coding"), "Coding (one 'code = label' per line)", rows = 4, width = "100%"),
          selectInput(ns("var_derivation_rule"), "Derivation rule (optional)",
                      choices = c("(none)" = "", DEFINITION_RULE_TYPES)),
          textAreaInput(ns("var_derivation_yaml"), "Derivation parameters (YAML)", rows = 3, width = "100%",
                        placeholder = "value_from: GLU_EX\nconditions:\n- Fast_EX == 1"),
          div(
            actionButton(ns("add_variable"), "Add as new variable", class = "btn-primary btn-sm"),
            actionButton(ns("update_variable"), "Update selected variable", class = "btn-outline-primary btn-sm")
          )
        )
      )
    ),
    bslib::card(
      bslib::card_header("Variable search (ingested catalog)"),
      mod_variable_search_ui(ns("search"))
    )
  )
}

#' Target editor module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `definition`, `validation`
#' @export
mod_target_editor_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    search <- mod_variable_search_server("search", state)

    validation <- reactive({
      def <- state$definition()
      if (is.null(def)) return(NULL)
      validate_definition(def)
    })

    # ---- variable form <-> definition variable ---------------------------------
    variable_from_form <- function() {
      derivation <- NULL
      if (nzchar(input$var_derivation_rule %||% "")) {
        params <- list()
        if (nzchar(trimws(input$var_derivation_yaml %||% ""))) {
          params <- yaml::yaml.load(input$var_derivation_yaml)
          if (!is.list(params)) stop("Derivation parameters must be a YAML map", call. = FALSE)
        }
        derivation <- c(list(rule = input$var_derivation_rule), params)
      }
      tags_list <- trimws(strsplit(input$var_tags %||% "", ",")[[1]])
      tags_list <- tags_list[nzchar(tags_list)]
      compact(list(
        name = trimws(input$var_name),
        exam_specific = isTRUE(input$var_exam_specific),
        type = input$var_type,
        units = if (nzchar(trimws(input$var_units %||% ""))) trimws(input$var_units) else NULL,
        description = if (nzchar(trimws(input$var_description %||% ""))) trimws(input$var_description) else NULL,
        coding = coding_text_to_list(input$var_coding),
        tags = if (length(tags_list) > 0) as.list(tags_list) else NULL,
        derivation = derivation
      ))
    }

    fill_form_from_variable <- function(v) {
      updateTextInput(session, "var_name", value = v$name %||% "")
      updateSelectInput(session, "var_type", selected = v$type %||% "categorical")
      updateCheckboxInput(session, "var_exam_specific", value = isTRUE(v$exam_specific))
      updateTextInput(session, "var_units", value = v$units %||% "")
      updateTextInput(session, "var_tags", value = paste(unlist(v$tags), collapse = ", "))
      updateTextAreaInput(session, "var_description", value = v$description %||% "")
      updateTextAreaInput(session, "var_coding", value = coding_list_to_text(v$coding))
      d <- v$derivation
      updateSelectInput(session, "var_derivation_rule", selected = d$rule %||% "")
      params <- d[setdiff(names(d), "rule")]
      updateTextAreaInput(session, "var_derivation_yaml",
                          value = if (length(params) > 0) yaml::as.yaml(params) else "")
    }

    # ---- definition-level actions ----------------------------------------------
    observeEvent(input$new_definition, {
      req(nzchar(trimws(input$new_name)), nzchar(trimws(input$new_version)))
      state$definition(definition_new(trimws(input$new_name), trimws(input$new_version)))
      state$definition_path(NULL)
      showNotification("Started a new (empty) definition - add variables below.", type = "message")
    })

    selected_index <- reactive(input$variables_rows_selected)

    observeEvent(input$add_variable, {
      def <- state$definition()
      if (is.null(def)) {
        showNotification("Create or load a definition first.", type = "warning")
        return()
      }
      updated <- notify_errors(definition_upsert_variable(def, variable_from_form()))
      if (!is.null(updated)) {
        state$definition(updated)
        state_revalidate_mappings(state)
      }
    })

    observeEvent(input$update_variable, {
      def <- state$definition()
      idx <- selected_index()
      req(def, idx)
      updated <- notify_errors(definition_upsert_variable(def, variable_from_form(), index = idx))
      if (!is.null(updated)) {
        state$definition(updated)
        state_revalidate_mappings(state)
      }
    })

    observeEvent(input$remove, {
      def <- state$definition()
      idx <- selected_index()
      req(def, idx)
      updated <- notify_errors(definition_remove_variable(def, idx))
      if (!is.null(updated)) {
        state$definition(updated)
        state_revalidate_mappings(state)
      }
    })

    move_selected <- function(offset) {
      def <- state$definition()
      idx <- selected_index()
      req(def, idx)
      updated <- notify_errors(definition_move_variable(def, idx, offset))
      if (!is.null(updated)) state$definition(updated)
    }
    observeEvent(input$move_up, move_selected(-1L))
    observeEvent(input$move_down, move_selected(1L))

    observeEvent(selected_index(), {
      def <- state$definition()
      idx <- selected_index()
      if (!is.null(def) && !is.null(idx) && idx >= 1 && idx <= length(def$variables)) {
        fill_form_from_variable(def$variables[[idx]])
      }
    })

    observeEvent(input$apply_blanking, {
      def <- state$definition()
      req(def)
      updated <- notify_errors({
        rules <- if (nzchar(trimws(input$blanking_yaml %||% ""))) {
          parsed <- yaml::yaml.load(input$blanking_yaml)
          if (!is.list(parsed)) stop("Blanking rules must be a YAML list", call. = FALSE)
          parsed
        } else NULL
        def$blanking_rules <- rules
        def
      })
      if (!is.null(updated)) state$definition(updated)
    })

    # ---- seed a target variable from the catalog detail panel -------------------
    observeEvent(search$seed_target(), {
      event <- search$seed_target()
      req(event)
      fill_form_from_variable(seed_variable_from_detail(event$detail))
      showNotification("Variable form seeded from the catalog - review and Add.", type = "message")
    })

    # ---- rendering ---------------------------------------------------------------
    output$definition_header <- renderUI({
      def <- state$definition()
      if (is.null(def)) return(gate_message("No definition loaded - create one above, or load one in Project setup."))
      h <- def$harmonization
      p(tags$b(h$name), " v", h$version,
        sprintf(" - %d variables; blanking rules: %d", length(def$variables), length(def$blanking_rules)))
    })

    output$variables <- DT::renderDT({
      def <- state$definition()
      if (is.null(def) || length(def$variables) == 0) {
        return(DT::datatable(data.frame(message = "No variables yet."), rownames = FALSE,
                             selection = "none", options = list(dom = "t")))
      }
      rows <- do.call(rbind, lapply(def$variables, function(v) {
        data.frame(
          name = v$name, type = v$type,
          exam_specific = isTRUE(v$exam_specific),
          units = v$units %||% "",
          tags = paste(unlist(v$tags), collapse = ", "),
          coding = if (is.null(v$coding)) "" else if (is.character(v$coding)) v$coding
                   else paste(names(v$coding), unlist(v$coding), sep = "=", collapse = "; "),
          derivation = v$derivation$rule %||% "",
          stringsAsFactors = FALSE
        )
      }))
      DT::datatable(rows, rownames = TRUE, selection = "single",
                    options = list(pageLength = 15, dom = "ltip", scrollX = TRUE))
    })

    output$validation <- renderUI({
      v <- validation()
      if (is.null(v)) return(NULL)
      if (v$valid) return(div(class = "alert alert-success", "Definition format is valid."))
      div(class = "alert alert-danger",
          tags$b("Definition validation errors:"), tags$ul(lapply(v$errors, tags$li)))
    })

    output$save_yaml <- downloadHandler(
      filename = function() {
        def <- state$definition()
        sprintf("%s_v%s.yaml", def$harmonization$name, def$harmonization$version)
      },
      content = function(file) {
        write_definition(state$definition(), file)
      }
    )
    output$export_csv <- downloadHandler(
      filename = function() {
        def <- state$definition()
        sprintf("%s_v%s.csv", def$harmonization$name, def$harmonization$version)
      },
      content = function(file) {
        export_definition_csv(state$definition(), file)
      }
    )

    list(definition = state$definition, validation = validation)
  })
}
