#' Parse a dbGaP study accession into its components
#'
#' Accepts forms like `phs000280`, `phs000280.v9`, or `phs000280.v9.p3` and
#' returns the phs id, version, and participant set separately (`NA` for any
#' component not present in the input).
#'
#' @param accession character scalar
#' @return a list with `phs`, `v`, `p`, and `accession` (the input, unchanged)
#' @export
parse_phs_accession <- function(accession) {
  m <- regmatches(
    accession,
    regexec("^(phs\\d+)(?:\\.(v\\d+))?(?:\\.(p\\d+))?$", accession)
  )[[1]]
  if (length(m) == 0) {
    stop("Not a valid phs accession: ", accession, call. = FALSE)
  }
  list(
    phs = m[2],
    v = if (nzchar(m[3])) m[3] else NA_character_,
    p = if (nzchar(m[4])) m[4] else NA_character_,
    accession = accession
  )
}

#' Expand a `{placeholder}` path/URL template
#'
#' Generic `glue`-style expansion used for the NCBI URL template and (in later
#' milestones) the per-cohort dbGaP file path template. Contains no
#' cohort-specific or study-specific defaults.
#'
#' @param template character scalar containing `{name}` placeholders
#' @param values named list or character vector of replacement values
#' @return the expanded character scalar
#' @export
expand_path_template <- function(template, values) {
  missing <- setdiff(regmatches(template, gregexpr("\\{(\\w+)\\}", template))[[1]], "")
  placeholders <- gsub("[{}]", "", missing)
  unresolved <- setdiff(placeholders, names(values))
  if (length(unresolved) > 0) {
    stop(
      "Template is missing values for: ", paste(unresolved, collapse = ", "),
      call. = FALSE
    )
  }
  glue::glue(template, .envir = list2env(as.list(values)))
}

#' Default local application data directory
#'
#' Ingested study bundles are staged and cached under
#' `{app_data}/studies/{phs}.{v}.{p}/` so re-ingestion does not require
#' re-downloading. Honors the `HSGEN_APP_DATA` environment variable so tests
#' and Terra deployments can redirect it.
#'
#' @return a directory path (created if it does not already exist)
#' @export
app_data_dir <- function() {
  dir <- Sys.getenv("HSGEN_APP_DATA", unset = "")
  if (!nzchar(dir)) {
    dir <- tools::R_user_dir("hsgen", which = "data")
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

#' Staging directory for one ingested study bundle
#'
#' @param accession full study accession, e.g. `phs000280.v9.p3`
#' @return the directory path (created if it does not already exist)
#' @export
study_staging_dir <- function(accession) {
  dir <- file.path(app_data_dir(), "studies", accession)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

#' Path to the local SQLite catalog database
#' @return file path (parent directory created if needed)
#' @export
catalog_db_path <- function() {
  file.path(app_data_dir(), "catalog.sqlite")
}

#' Build the lowercase search field for a variable
#'
#' Concatenates name, description, dataset name, and coded-value labels so a
#' single `LIKE`/`grepl` pass over this column can match any of them.
#'
#' @param var_name,description,dataset_name character scalars
#' @param enum_labels character vector of coded-value labels (may be empty)
#' @return a single lowercase character scalar
#' @export
build_search_text <- function(var_name, description, dataset_name, enum_labels = character(0)) {
  parts <- c(var_name, description, dataset_name, enum_labels)
  parts <- parts[!is.na(parts) & nzchar(parts)]
  tolower(paste(parts, collapse = " "))
}
