# picsure_functions.R - runtime helpers for PIC-SURE-based extraction scripts.
#
# Copied verbatim next to the generated `*_extraction_picsure.Rmd` scripts and
# sourced after functions.R (it relies on `%||%` from there). All PIC-SURE
# access goes through the `picsure` R adapter
# (https://github.com/hms-dbmi/pic-sure-r-adapter-hpds), which wraps the
# Python `picsure` package via reticulate. Install once per workspace with:
#
#   remotes::install_github("hms-dbmi/pic-sure-r-adapter-hpds@v2.0.0")
#
# The personal access token is read from an environment variable (or a token
# file) at run time. It is never a script parameter, so it cannot leak into
# `str(params)` output, knitted HTML, or saved configs.

# Column name the extraction scripts give the PIC-SURE participant identifier
PICSURE_KEY <- "picsure_patient_id"

#' The picsure namespace (test hook: options(hsgen.picsure_ns = <environment>))
picsure_ns <- function() {
  mock <- getOption("hsgen.picsure_ns")
  if (!is.null(mock)) return(mock)
  if (!requireNamespace("picsure", quietly = TRUE)) {
    stop(paste0(
      "The 'picsure' R package is not installed. Install it with:\n",
      '  remotes::install_github("hms-dbmi/pic-sure-r-adapter-hpds@v2.0.0")\n',
      "(it needs R >= 4.1 and provisions its own Python environment on first use)."
    ), call. = FALSE)
  }
  asNamespace("picsure")
}

#' Resolve the `platform` param: a picsure::Platform member name or a URL
picsure_resolve_platform <- function(platform) {
  if (!is.character(platform) || length(platform) != 1 || is.na(platform) || !nzchar(platform)) {
    stop("picsure platform must be a single non-empty string", call. = FALSE)
  }
  if (grepl("^https?://", platform, ignore.case = TRUE)) return(platform)
  members <- get("Platform", envir = picsure_ns())
  if (is.null(members[[platform]])) {
    stop(sprintf(
      "Unknown PIC-SURE platform '%s'. Known members: %s (or pass a full https:// URL).",
      platform, paste(names(members), collapse = ", ")
    ), call. = FALSE)
  }
  members[[platform]]
}

#' Read the personal access token from an env var, then a token file
#'
#' Returns "" when neither is set (valid only for open-access platforms).
picsure_read_token <- function(token_env = "PICSURE_TOKEN", token_file = "") {
  token <- if (nzchar(token_env %||% "")) Sys.getenv(token_env, unset = "") else ""
  if (!nzchar(token) && nzchar(token_file %||% "")) {
    if (!file.exists(token_file)) {
      stop(sprintf("PIC-SURE token file not found: %s", token_file), call. = FALSE)
    }
    token <- trimws(readLines(token_file, n = 1, warn = FALSE))
  }
  token
}

#' Open a PIC-SURE session (the token never appears in messages)
picsure_connect <- function(platform, token_env = "PICSURE_TOKEN", token_file = "") {
  ns <- picsure_ns()
  token <- picsure_read_token(token_env, token_file)
  target <- picsure_resolve_platform(platform)
  needs_auth <- is.list(target) && isTRUE(target$requires_auth)
  if (needs_auth && !nzchar(token)) {
    stop(sprintf(
      paste0("Platform '%s' needs a personal access token, but environment variable '%s' is empty",
             "%s.\n  Get a token from the 'User Profile' tab of the PIC-SURE web UI, then e.g.\n",
             "  Sys.setenv(%s = \"<token>\") before knitting."),
      platform, token_env,
      if (nzchar(token_file %||% "")) sprintf(" and token file '%s' is empty", token_file) else "",
      token_env
    ), call. = FALSE)
  }
  ns$connect(platform = target, token = token)
}

#' Locate the participant-identifier column of a PIC-SURE participant frame
#'
#' The adapter returns one column per requested concept path plus one
#' participant-id column. Known id names are tried first; otherwise the single
#' column that is not a requested concept is taken to be the id.
picsure_id_column <- function(df, concept_paths) {
  known <- c("Patient ID", "patient_id", "PATIENT_NUM", "patient_num", "Patient_ID")
  hit <- intersect(known, colnames(df))
  if (length(hit) >= 1) return(hit[1])
  extra <- setdiff(colnames(df), concept_paths)
  if (length(extra) == 1) return(extra)
  stop(sprintf(
    "Cannot identify the participant-id column in the PIC-SURE result.\n  Columns: %s",
    paste(utils::head(colnames(df), 20), collapse = " | ")
  ), call. = FALSE)
}

#' Suggest dictionary matches for concept paths that did not come back
picsure_suggest_concepts <- function(session, missing_paths, max_suggestions = 3) {
  ns <- picsure_ns()
  lines <- vapply(utils::head(missing_paths, 10), function(path) {
    varname <- basename(gsub("\\\\", "/", sub("\\\\$", "", path)))
    hits <- tryCatch(ns$searchDictionary(session, varname, include_values = FALSE),
                     error = function(e) NULL)
    if (is.null(hits) || nrow(hits) == 0) return(sprintf("  %s -> (no dictionary match for '%s')", path, varname))
    hits <- utils::head(hits[order(hits$name != varname), , drop = FALSE], max_suggestions)
    sprintf("  %s ->\n      %s", path, paste(hits$conceptPath, collapse = "\n      "))
  }, character(1))
  paste(lines, collapse = "\n")
}

#' Pull participant-level values for a set of concept paths
#'
#' Runs one include-only PIC-SURE query (no participant filter), asks for the
#' participant-level result, and returns a data frame with the participant id
#' as `picsure_patient_id` (character) followed by one column per concept
#' path, in the order requested. Fails loudly - listing the paths PIC-SURE did
#' not return and, best effort, dictionary suggestions - if any requested
#' concept path is absent.
picsure_pull <- function(session, concept_paths, dataset = "<dataset>") {
  ns <- picsure_ns()
  concept_paths <- unique(concept_paths)
  query <- ns$buildQuery(includeConcepts = concept_paths)
  df <- as.data.frame(ns$runQuery(session, query, type = "participant"),
                      stringsAsFactors = FALSE, check.names = FALSE)
  id_col <- picsure_id_column(df, concept_paths)
  missing <- setdiff(concept_paths, colnames(df))
  if (length(missing) > 0) {
    stop(sprintf(
      "PIC-SURE returned no column for %d concept path(s) of dataset %s:\n%s\n\nDictionary suggestions:\n%s",
      length(missing), dataset, paste0("  ", missing, collapse = "\n"),
      picsure_suggest_concepts(session, missing)
    ), call. = FALSE)
  }
  out <- df[, c(id_col, concept_paths), drop = FALSE]
  colnames(out)[1] <- PICSURE_KEY
  out[[PICSURE_KEY]] <- as.character(out[[PICSURE_KEY]])
  rownames(out) <- NULL
  out
}

#' Keep the participant key and rename concept-path columns to final names
#'
#' @param concepts named character vector: names = output column names,
#'   values = concept paths
picsure_select_rename <- function(df, concepts) {
  out <- df[, c(PICSURE_KEY, unname(concepts)), drop = FALSE]
  colnames(out) <- c(PICSURE_KEY, names(concepts))
  out
}

#' Distinct-value report for non-numeric columns (are codes or labels arriving?)
#'
#' PIC-SURE can serve a categorical dbGaP variable's decoded labels rather
#' than its raw codes; the cleaning rules are written against raw dbGaP codes.
#' This prints each non-numeric column's distinct values (up to `max_levels`)
#' so a mismatch is visible before cleaning.
picsure_value_report <- function(df, max_levels = 12) {
  cols <- setdiff(colnames(df)[!vapply(df, is.numeric, logical(1))], c(PICSURE_KEY, "Subject_ID"))
  if (length(cols) == 0) return(invisible(NULL))
  report <- do.call(rbind, lapply(cols, function(col) {
    vals <- sort(unique(as.character(df[[col]][!is.na(df[[col]])])))
    data.frame(
      column = col, n_distinct = length(vals),
      values = paste0(utils::head(vals, max_levels), collapse = " | "),
      stringsAsFactors = FALSE
    )
  }))
  report
}
