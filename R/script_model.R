#' Script model: an ordered chunk list rendered to R Markdown (SPEC sections 4-5)
#'
#' A script model is the intermediate representation between the generator
#' inputs (mapping + definition + rules + config) and the emitted `.Rmd`
#' text: a plain list with the document `title`, the YAML `params` block
#' (name -> default value), and an ordered `chunks` list of markdown and R
#' chunks. Builders ([build_extraction_script_model()],
#' [build_cleaning_script_model()]) produce it; [render_script_model()]
#' serializes it. Keeping the model a data structure (rather than pasting
#' text as we go) lets tests assert on structure and lets the Shiny Generate
#' tab preview individual chunks.
#'
#' @param kind script kind, e.g. `"extraction"` or `"cleaning"`
#' @param title document title for the Rmd YAML header
#' @param params named list of param defaults for the Rmd `params:` block
#' @param chunks list of chunks from [chunk_r()] / [chunk_md()]
#' @return a `hsgen_script_model` list
#' @export
script_model <- function(kind, title, params, chunks) {
  stopifnot(is.character(kind), is.character(title), is.list(params), is.list(chunks))
  structure(
    list(kind = kind, title = title, params = params, chunks = chunks),
    class = "hsgen_script_model"
  )
}

#' One R code chunk of a script model
#' @param label chunk label (sanitized to a valid, unique label at render time)
#' @param code character scalar (may be multi-line) of chunk code
#' @param options extra chunk options string, e.g. `"message=FALSE"` (optional)
#' @return a chunk list
#' @export
chunk_r <- function(label, code, options = NULL) {
  list(type = "r", label = label, code = code, options = options)
}

#' One markdown chunk of a script model
#' @param text markdown text
#' @return a chunk list
#' @export
chunk_md <- function(text) {
  list(type = "md", text = text)
}

#' Render a script model to R Markdown text
#'
#' @param model a model from [script_model()]
#' @return a character scalar of `.Rmd` source
#' @export
render_script_model <- function(model) {
  stopifnot(inherits(model, "hsgen_script_model"))

  params_yaml <- yaml::as.yaml(model$params)
  params_yaml <- paste0("  ", strsplit(params_yaml, "\n", fixed = TRUE)[[1]], collapse = "\n")

  labels <- character(0)
  body_parts <- vapply(model$chunks, function(ch) {
    if (identical(ch$type, "md")) return(ch$text)
    label <- sanitize_chunk_label(ch$label)
    if (label %in% labels) label <- make.unique(c(labels, label), sep = "-")[length(labels) + 1]
    labels <<- c(labels, label)
    header <- if (is.null(ch$options)) label else paste0(label, ", ", ch$options)
    sprintf("```{r %s}\n%s\n```", header, ch$code)
  }, character(1))

  render_template("rmd_shell.Rmd.tmpl", list(
    title = model$title,
    params_yaml = params_yaml,
    body = paste(body_parts, collapse = "\n\n")
  ))
}

#' @keywords internal
#' @noRd
sanitize_chunk_label <- function(label) {
  label <- gsub("[^A-Za-z0-9_-]+", "-", label)
  label <- gsub("^-+|-+$", "", label)
  if (!nzchar(label)) label <- "chunk"
  label
}

#' Locate one of the package's `inst/templates/` files
#' @keywords internal
#' @noRd
template_path <- function(name) {
  path <- system.file("templates", name, package = "hsgen")
  if (!nzchar(path)) stop(sprintf("template not found: %s", name), call. = FALSE)
  path
}

#' Render an `inst/templates/` whisker template
#'
#' All code templates use triple-mustache (`{{{...}}}`) placeholders so
#' whisker does not HTML-escape generated R code.
#' @param name template file name, e.g. `"dataset_acquisition.R.tmpl"`
#' @param data named list of template values
#' @return the rendered character scalar
#' @export
render_template <- function(name, data = list()) {
  template <- paste(readLines(template_path(name), warn = FALSE), collapse = "\n")
  whisker::whisker.render(template, data)
}

#' Quote a character vector as R source, e.g. `"a", "b"` (for `c(...)` literals)
#' @keywords internal
#' @noRd
chr_literal <- function(x, collapse = ", ") {
  paste(sprintf('"%s"', gsub('"', '\\"', x, fixed = TRUE)), collapse = collapse)
}
