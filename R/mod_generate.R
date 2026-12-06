# Generate scripts tab (SPEC section 3.7): select exams; emit per exam the
# extraction Rmd, cleaning Rmd, data dictionaries, plus the shared
# functions.R and a run-order README. Download as zip and/or write directly
# to a chosen directory. Generation is DISABLED while any validation error
# exists. All generation delegates to generate_scripts().

#' Generate module UI
#' @param id module id
#' @return a tagList
#' @export
mod_generate_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        6,
        bslib::card(
          bslib::card_header("Generate scripts"),
          uiOutput(ns("gate")),
          radioButtons(ns("trait_source"), "Trait data source (decision D16)",
                       choices = c("dbGaP phenotype files" = "dbgap_files",
                                   "PIC-SURE API (picsure R adapter)" = "picsure"),
                       selected = "dbgap_files"),
          checkboxGroupInput(ns("exams"), "Exams to generate", choices = character(0)),
          textInput(ns("out_dir"), "Write to directory", width = "100%",
                    placeholder = "e.g. ~/harmonization_scripts/ARIC"),
          actionButton(ns("generate"), "Generate into directory", class = "btn-primary", disabled = TRUE),
          uiOutput(ns("zip_ui"))
        )
      ),
      column(
        6,
        bslib::card(
          bslib::card_header("Last generation result"),
          uiOutput(ns("result")),
          DT::DTOutput(ns("gen_findings"))
        )
      )
    )
  )
}

#' Generate module server
#' @param id module id
#' @param state an [app_state()] list
#' @return a list of reactives for tests: `can_generate`, `blockers`, `last_result`
#' @export
mod_generate_server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    has_errors <- state_has_validation_errors(state)
    last_result <- reactiveVal(NULL)

    # the radio defaults to (and follows) the configuration's own method; the
    # user can override it per generation run
    trait_source <- reactive({
      input$trait_source %||% (if (!is.null(state$config())) trait_source_method(state$config()) else "dbgap_files")
    })
    observeEvent(state$config(), {
      updateRadioButtons(session, "trait_source", selected = trait_source_method(state$config()))
    })

    blockers <- reactive({
      reasons <- character(0)
      if (is.null(state$config())) reasons <- c(reasons, "no project configuration applied (Project setup)")
      if (!is.null(state$config()) && identical(trait_source(), "picsure")) {
        ps_errors <- validate_picsure_config(state$config())$errors
        if (length(ps_errors) > 0) {
          reasons <- c(reasons, paste("PIC-SURE settings incomplete (Project setup):", ps_errors))
        }
      }
      if (is.null(state$definition())) reasons <- c(reasons, "no harmonization definition loaded")
      if (length(state$mappings()) == 0) reasons <- c(reasons, "no mapping CSVs uploaded")
      if (has_errors()) reasons <- c(reasons, "validation errors exist - fix the mappings (Mapping upload tab)")
      reasons
    })

    can_generate <- reactive(length(blockers()) == 0)

    observe({
      updateActionButton(session, "generate", disabled = !can_generate())
    })

    observeEvent(state$mappings(), {
      exams <- names(state$mappings())
      exams <- exams[order(suppressWarnings(as.numeric(exams)))]
      updateCheckboxGroupInput(session, "exams", choices = exams, selected = exams)
    })

    output$gate <- renderUI({
      reasons <- blockers()
      if (length(reasons) == 0) {
        div(class = "alert alert-success", "Ready to generate.")
      } else {
        div(class = "alert alert-warning",
            tags$b("Generation disabled:"), tags$ul(lapply(reasons, tags$li)))
      }
    })

    run_generation <- function(out_dir) {
      mappings <- state$mappings()
      selected <- input$exams %||% names(mappings)
      paths <- vapply(mappings[selected], function(m) m$path, character(1))
      rules <- state$rules()
      if (length(rules$exams %||% list()) == 0) rules <- NULL
      con <- notify_errors(open_catalog_db())
      on.exit(if (!is.null(con)) DBI::dbDisconnect(con), add = TRUE)
      generate_scripts(
        mapping_paths = unname(paths),
        definition = state$definition(),
        rules = rules,
        config = state$config(),
        out_dir = out_dir,
        exams = selected,
        con = con,
        trait_source = trait_source()
      )
    }

    observeEvent(input$generate, {
      req(can_generate(), nzchar(trimws(input$out_dir %||% "")))
      out_dir <- path.expand(trimws(input$out_dir))
      result <- notify_errors(withProgress(
        message = "Generating scripts", value = 0.4,
        run_generation(out_dir)
      ))
      if (!is.null(result)) {
        last_result(result)
        showNotification(sprintf("Wrote %d files to %s", length(result$files), out_dir),
                         type = "message")
      }
    })

    output$zip_ui <- renderUI({
      req(can_generate())
      downloadButton(session$ns("zip"), "Download as zip", class = "btn-sm")
    })

    output$zip <- downloadHandler(
      filename = function() {
        sprintf("%s_harmonization_scripts.zip",
                state$config()$project$cohort_label %||% "harmonization")
      },
      content = function(file) {
        tmp <- file.path(tempdir(), paste0("hsgen_zip_", as.integer(stats::runif(1, 1, 1e9))))
        dir.create(tmp, recursive = TRUE)
        on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
        result <- run_generation(tmp)
        if (is.null(result)) return()
        last_result(result)
        zip::zip(zipfile = file, files = basename(result$files), root = tmp)
      }
    )

    output$result <- renderUI({
      result <- last_result()
      if (is.null(result)) return(gate_message("Nothing generated yet."))
      tagList(
        p(tags$b(sprintf("%d files written:", length(result$files)))),
        tags$ul(lapply(result$files, function(f) tags$li(tags$code(f))))
      )
    })

    output$gen_findings <- DT::renderDT({
      result <- last_result()
      req(result)
      if (nrow(result$findings) == 0) {
        return(DT::datatable(data.frame(message = "No generation findings."),
                             rownames = FALSE, selection = "none", options = list(dom = "t")))
      }
      findings_datatable(result$findings)
    })

    list(can_generate = can_generate, blockers = blockers, last_result = last_result)
  })
}
