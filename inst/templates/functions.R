# functions.R - shared runtime helpers for generated harmonization scripts.
#
# This file is copied verbatim next to every generated extraction/cleaning
# R Markdown script and sourced by both. It is deliberately dependency-light:
# base R plus dplyr/purrr/readr (which the generated scripts load anyway).
# The generator ships one tested copy of these helpers instead of pasting
# them into every script (the legacy notebook pasted bind_rows_with_coercion
# nine times and two of the pastes were truncated mid-expression).

`%||%` <- function(x, y) if (is.null(x)) y else x

#' Row-bind data frames whose shared columns may disagree on type
#'
#' dbGaP consent-group files for the same dataset can parse with different
#' column types (e.g. a code column that is all-numeric in one consent group
#' but contains "T" in another). Columns are aligned by name (columns missing
#' from a frame are filled with NA), and any column whose type differs across
#' frames is coerced to character before binding.
bind_rows_with_coercion <- function(data_list) {
  if (length(data_list) == 0) stop("bind_rows_with_coercion: 'data_list' is empty", call. = FALSE)

  col_types <- purrr::map(data_list, ~ purrr::map_chr(.x, typeof))
  all_cols <- unique(unlist(purrr::map(col_types, names)))
  # consensus type per column, over the frames that actually have it
  col_type_consensus <- purrr::map_chr(all_cols, function(col) {
    types <- unique(unlist(purrr::map(col_types, function(ct) {
      if (col %in% names(ct)) ct[[col]] else NULL
    })))
    if (length(types) == 1) types else "character"
  })
  names(col_type_consensus) <- all_cols

  cast_column <- function(column, target_type) {
    if (typeof(column) == target_type) return(column)
    if (all(is.na(column))) {
      # an all-NA filler column can adopt the target type directly
      switch(target_type,
        character = as.character(column),
        double = as.double(column),
        integer = as.integer(column),
        logical = as.logical(column),
        as.character(column)
      )
    } else {
      as.character(column)
    }
  }

  harmonized <- purrr::map(data_list, function(df) {
    for (col in setdiff(all_cols, names(df))) df[[col]] <- NA
    df <- df[all_cols]
    purrr::map2_dfc(df, col_type_consensus[all_cols], cast_column)
  })
  dplyr::bind_rows(harmonized)
}

#' Resolve (and if necessary download) one input file
#'
#' The generated scripts' data_mode switch. In "gsutil" mode, copies
#' {root}/{relpath} to the working directory with gsutil and fails loudly if
#' the copy did not produce the file. In "local" mode, resolves the file
#' under a local root directory (no copy) and fails loudly if it is absent.
#' Returns the local path to read.
acquire_file <- function(relpath, data_mode, root, workdir = ".") {
  if (!data_mode %in% c("gsutil", "local")) {
    stop(sprintf("acquire_file: data_mode must be 'gsutil' or 'local' (got '%s')", data_mode), call. = FALSE)
  }
  if (identical(data_mode, "local")) {
    path <- file.path(root, relpath)
    if (!file.exists(path)) {
      stop(sprintf("Input file not found (data_mode = 'local'): %s", path), call. = FALSE)
    }
    return(path)
  }
  src <- paste0(sub("/+$", "", root), "/", relpath)
  dest <- file.path(workdir, basename(relpath))
  status <- system2("gsutil", c("cp", shQuote(src), shQuote(dest)))
  if (!identical(as.integer(status), 0L) || !file.exists(dest)) {
    stop(sprintf("gsutil cp failed (exit status %s) for: %s", status, src), call. = FALSE)
  }
  dest
}

#' Deliver an output file to {dest_root}/{subdir}/ (gsutil bucket or local dir)
deliver_output <- function(local_path, dest_root, subdir, data_mode) {
  if (!file.exists(local_path)) {
    stop(sprintf("deliver_output: local file does not exist: %s", local_path), call. = FALSE)
  }
  if (identical(data_mode, "local")) {
    dest_dir <- file.path(dest_root, subdir)
    dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
    dest <- file.path(dest_dir, basename(local_path))
    if (!file.copy(local_path, dest, overwrite = TRUE)) {
      stop(sprintf("deliver_output: file.copy to %s failed", dest), call. = FALSE)
    }
    return(invisible(dest))
  }
  dest <- paste0(sub("/+$", "", dest_root), "/", subdir, "/", basename(local_path))
  status <- system2("gsutil", c("cp", shQuote(local_path), shQuote(dest)))
  if (!identical(as.integer(status), 0L)) {
    stop(sprintf("gsutil cp failed (exit status %s) delivering: %s", status, dest), call. = FALSE)
  }
  invisible(dest)
}

#' Read a dbGaP consent-group phenotype file (tab-separated, '#' comment header)
read_dbgap_tsv <- function(path) {
  readr::read_tsv(path, comment = "#", show_col_types = FALSE, progress = FALSE, guess_max = 100000)
}

#' Fail loudly if any expected VARNAME is missing from a data frame's columns
assert_varnames_present <- function(df, varnames, dataset = "<dataset>") {
  missing <- setdiff(varnames, colnames(df))
  if (length(missing) > 0) {
    stop(sprintf(
      "Dataset %s is missing expected VARNAME column(s): %s\n  Columns present: %s",
      dataset, paste(missing, collapse = ", "), paste(colnames(df), collapse = ", ")
    ), call. = FALSE)
  }
  invisible(TRUE)
}

#' Per-column missingness table (count and percent of NA values)
missingness_table <- function(df) {
  n_missing <- vapply(df, function(x) sum(is.na(x)), integer(1))
  data.frame(
    column = colnames(df),
    n_missing = unname(n_missing),
    pct_missing = if (nrow(df) > 0) round(100 * unname(n_missing) / nrow(df), 2) else NA_real_,
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' Report duplicated ID values; returns them invisibly
check_duplicate_ids <- function(df, id_col) {
  ids <- df[[id_col]]
  dups <- unique(ids[duplicated(ids)])
  if (length(dups) > 0) {
    warning(sprintf(
      "%d duplicated %s value(s): %s", length(dups), id_col,
      paste(utils::head(dups, 20), collapse = ", ")
    ), call. = FALSE)
  } else {
    message(sprintf("No duplicated %s values.", id_col))
  }
  invisible(dups)
}

#' Expand a harmonization definition's output_file_pattern
#'
#' Replaces each {NAME} placeholder with the matching value, sanitized so it
#' is filename-safe (any character outside [A-Za-z0-9._-] becomes '-'; e.g. a
#' phase label of "N/A" cannot introduce a path separator). Fails if any
#' placeholder is left unresolved. Appends `extension` when the pattern has
#' no file extension of its own.
expand_file_pattern <- function(pattern, values, extension = ".csv") {
  out <- pattern
  for (nm in names(values)) {
    safe <- gsub("[^A-Za-z0-9._-]+", "-", as.character(values[[nm]]))
    out <- gsub(paste0("{", nm, "}"), safe, out, fixed = TRUE)
  }
  leftover <- regmatches(out, gregexpr("\\{[A-Za-z0-9_]+\\}", out))[[1]]
  if (length(leftover) > 0) {
    stop(sprintf(
      "expand_file_pattern: no value supplied for placeholder(s): %s",
      paste(leftover, collapse = ", ")
    ), call. = FALSE)
  }
  if (!grepl("\\.[A-Za-z0-9]+$", out)) out <- paste0(out, extension)
  out
}
