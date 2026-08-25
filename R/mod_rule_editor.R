# Rule editor tab (SPEC section 3.6): view/edit the cleaning rules attached
# to each mapping row - rules are YAML data, never free-form code - with a
# live preview of the generated R code (milestone-4 compile_rule_entry() via
# preview_rule_entry_yaml()) and proposals prefilled from the catalog's
# var_report coded values (propose_rule() + enum_codes_for_base()).

#' Rule editor module UI
#' @param id module id
#' @return a tagList
#' @export
mod_rule_editor_ui <- function(id) {
  ns <- NS(id)
  tagList(
    uiOutput(ns("gate")),
    fluidRow(
      column(
        6,
        bslib::card(
          bslib::card_header("Rule (YAML)"),
          fluidRow(
            column(4, selectInput(ns("exam"), "Exam", choices = character(0))),
            column(8, selectInput(ns("variable"), "Final variable", choices = character(0)))
          ),
          textAreaInput(ns("rule_yaml"), NULL, rows = 10, width = "100%",
                        placeholder = "rule: map_values\ninput: Fast_E4\nmapping: {N: '0', Y: '1'}\nna_to: '-9'"),
          div(
            actionButton(ns("propose"), "Propose from catalog coded values", class = "btn-outline-primary btn-sm"),
            actionButton(ns("save_rule"), "Save rule", class = "btn-primary btn-sm"),
            actionButton(ns("remove_rule"), "Remove rule", class = "btn-outline-danger btn-sm")
          )
        ),
        bslib::card(
          bslib::card_header("Rules file"),
          fileInput(ns("rules_file"), "Load rules YAML", accept = c(".yaml", ".yml")),
          downloadButton(ns("rules_download"), "Download rules YAML", class = "btn-sm"),
          uiOutput(ns("rules_summary"))
        )
      ),
      column(
        6,
        bslib::card(
          bslib::card_header("Live generated-code preview"),
          uiOutput(ns("preview_status")),
          verbatimTextOutput(ns("preview_code"))
        )
      )
    )
  )
}

#' Rule editor module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `preview`, `rules`
#' @export
mod_rule_editor_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    output$gate <- renderUI({
      if (length(state$mappings()) == 0 && length(state$rules()$exams %||% list()) == 0) {
        gate_message("Upload a mapping (or load a rules file) to edit rules against.")
      }
    })

    observe({
      exams <- union(names(state$mappings()), names(state$rules()$exams %||% list()))
      exams <- exams[order(suppressWarnings(as.numeric(exams)))]
      updateSelectInput(session, "exam", choices = exams,
                        selected = if (isTRUE(isolate(input$exam) %in% exams)) isolate(input$exam) else
                          (if (length(exams)) exams[1] else NULL))
    })

    observeEvent(input$exam, {
      req(nzchar(input$exam %||% ""))
      m <- state$mappings()[[input$exam]]
      from_mapping <- if (!is.null(m)) {
        fn <- trimws(m$parsed$data$final_variable_name)
        fn[!is.na(fn) & nzchar(fn)]
      } else character(0)
      from_rules <- names(state$rules()$exams[[input$exam]] %||% list())
      choices <- unique(c(from_mapping, from_rules))
      updateSelectInput(session, "variable", choices = choices)
    })

    # prefill the editor with the stored entry when the variable changes
    observeEvent(input$variable, {
      req(nzchar(input$variable %||% ""), nzchar(input$exam %||% ""))
      entry <- rules_get_entry(state$rules(), input$exam, input$variable)
      updateTextAreaInput(session, "rule_yaml",
                          value = if (is.null(entry)) "" else yaml::as.yaml(entry))
    })

    preview <- reactive({
      req(nzchar(input$variable %||% ""))
      preview_rule_entry_yaml(input$rule_yaml, output = input$variable)
    })

    output$preview_status <- renderUI({
      p <- preview()
      if (is.null(p$error)) {
        div(class = "alert alert-success", "Rule compiles.")
      } else {
        div(class = "alert alert-danger", p$error)
      }
    })
    output$preview_code <- renderText(preview()$code %||% "")

    # ---- proposal from the catalog ----------------------------------------------
    observeEvent(input$propose, {
      req(nzchar(input$exam %||% ""), nzchar(input$variable %||% ""))
      m <- state$mappings()[[input$exam]]
      definition <- state$definition()
      if (is.null(m) || is.null(definition)) {
        showNotification("Proposals need an uploaded mapping and an active definition.", type = "warning")
        return()
      }
      proposal <- notify_errors({
        data <- m$parsed$data
        hit <- which(trimws(data$final_variable_name) == input$variable &
                       !is.na(data$variable_accession) & nzchar(trimws(data$variable_accession)))
        if (length(hit) == 0) {
          stop("No mapping row with a dbGaP accession found for '", input$variable, "'", call. = FALSE)
        }
        row <- data[hit[1], , drop = FALSE]
        observed <- enum_codes_for_base(row$variable_accession)
        propose_rule(row, m$parsed$exam, observed, definition)
      })
      if (is.null(proposal)) {
        showNotification("No proposal applies (uncoded target, or codes already match the definition).",
                         type = "message")
      } else {
        updateTextAreaInput(session, "rule_yaml", value = yaml::as.yaml(proposal))
      }
    })

    # ---- save / remove ------------------------------------------------------------
    observeEvent(input$save_rule, {
      req(nzchar(input$exam %||% ""), nzchar(input$variable %||% ""))
      p <- preview()
      if (!is.null(p$error)) {
        showNotification(paste("Cannot save an invalid rule:", p$error), type = "error")
        return()
      }
      updated <- notify_errors(rules_set_entry(state$rules(), input$exam, input$variable, p$entry))
      if (!is.null(updated)) {
        state$rules(updated)
        showNotification(paste0("Rule saved for ", input$variable, " (exam ", input$exam, ")."),
                         type = "message")
      }
    })

    observeEvent(input$remove_rule, {
      req(nzchar(input$exam %||% ""), nzchar(input$variable %||% ""))
      state$rules(rules_remove_entry(state$rules(), input$exam, input$variable))
      updateTextAreaInput(session, "rule_yaml", value = "")
    })

    # ---- rules file IO --------------------------------------------------------------
    observeEvent(input$rules_file, {
      rules <- notify_errors(read_rules(input$rules_file$datapath))
      if (is.null(rules)) return()
      state$rules(rules)
      state$rules_path(input$rules_file$name)
      showNotification(paste("Loaded rules:", input$rules_file$name), type = "message")
    })

    output$rules_download <- downloadHandler(
      filename = function() "rules.yaml",
      content = function(file) write_rules(state$rules(), file)
    )

    output$rules_summary <- renderUI({
      rules <- state$rules()
      exams <- rules$exams %||% list()
      if (length(exams) == 0) return(gate_message("No rules defined yet."))
      tags$ul(lapply(names(exams), function(exam) {
        tags$li(sprintf("Exam %s: %d rules", exam, length(exams[[exam]])))
      }))
    })

    list(preview = preview, rules = state$rules)
  })
}
