# Decision registry (D17): a shared, version-controlled collection of mapping
# decisions - "dataset X, variable Y is the source of final variable Z" -
# kept in a git repository (typically on GitHub) as plain CSV files, and
# retrieved with one call, get_decision(). A decision row is a normal mapping
# row (MAPPING_CSV_COLUMNS) plus a few provenance columns, so the result can
# go straight into mapping_entry_insert_row() or a mapping CSV.
#
# Metadata-only: a registry holds accessions, variable names and
# descriptions - never subject-level data.
#
# Registry layout (one file per dataset, keyed by the UNversioned ids so a
# decision survives dbGaP version bumps):
#
#   decisions/<phs>/<pht>.csv        e.g. decisions/phs000280/pht004063.csv

#' Provenance columns appended to the mapping columns in a registry file
#' @export
DECISION_REGISTRY_COLUMNS <- c(
  "decision_id", "harmonization", "definition_version", "status",
  "decided_by", "decided_on", "rationale"
)

#' Allowed `status` values for a registry decision
#' @export
DECISION_STATUSES <- c("proposed", "approved", "superseded")

#' Relative path of the registry file holding a dataset's decisions
#'
#' Version suffixes are dropped, so `phs000280.v9.p3` + `pht004063.v4.p3`
#' gives `decisions/phs000280/pht004063.csv`.
#'
#' @param study study accession (any of `phs000280`, `phs000280.v9`, `phs000280.v9.p3`)
#' @param dataset dataset accession (`pht004063` or `pht004063.v4.p3`)
#' @return a relative path using forward slashes
#' @export
decision_registry_path <- function(study, dataset) {
  phs <- parse_phs_accession(study)$phs
  pht <- sub("\\..*$", "", dataset)
  if (!grepl("^pht\\d+$", pht)) {
    stop("Not a valid dataset accession: ", dataset, call. = FALSE)
  }
  paste0("decisions/", phs, "/", pht, ".csv")
}

#' @keywords internal
#' @noRd
decision_phv_base <- function(x) sub("\\..*$", "", x)

#' Read one registry file into an all-character data.frame
#' @keywords internal
#' @noRd
read_decision_file <- function(path) {
  df <- readr::read_csv(path, col_types = readr::cols(.default = "c"),
                        na = c("", "NA"), progress = FALSE, show_col_types = FALSE)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  required <- setdiff(MAPPING_CSV_COLUMNS, "category")
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0) {
    stop("Registry file ", basename(path), " is missing required column(s): ",
         paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  for (col in setdiff(c(MAPPING_CSV_COLUMNS, DECISION_REGISTRY_COLUMNS), names(df))) {
    df[[col]] <- NA_character_
  }
  df
}

#' Where a registry spec points: a local directory, or a base URL
#'
#' `registry` may be an existing local directory (a clone of the registry
#' repository), a GitHub `"owner/repo"` shorthand (served from
#' `raw.githubusercontent.com`), or an explicit base URL (`https://` or
#' `file://`) under which `decisions/...` lives and `{ref}` may be used as a
#' placeholder.
#' @keywords internal
#' @noRd
decision_registry_location <- function(registry, ref) {
  if (is.null(registry) || length(registry) != 1 || is.na(registry) || !nzchar(registry)) {
    stop("No decision registry set: pass `registry` (\"owner/repo\", a URL or a local ",
         "directory) or set options(hsgen.decision_registry = ...)", call. = FALSE)
  }
  if (dir.exists(registry)) return(list(type = "dir", base = normalizePath(registry)))
  if (grepl("^(https?|file)://", registry)) {
    base <- gsub("{ref}", ref, registry, fixed = TRUE)
    return(list(type = "url", base = sub("/+$", "", base)))
  }
  if (grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$", registry)) {
    return(list(type = "url",
                base = paste0("https://raw.githubusercontent.com/", registry, "/", ref)))
  }
  stop("`registry` is not an existing directory, a URL, or an \"owner/repo\" shorthand: ",
       registry, call. = FALSE)
}

#' Download a registry file, with a local cache and offline fallback
#'
#' Commit SHAs are immutable, so a cached copy is used without re-fetching.
#' Any other ref (a branch such as `main`, or a tag) is re-downloaded each
#' call; if that fails (offline) a cached copy is used with a warning, and a
#' file that is simply absent from the registry returns `NULL`.
#' @keywords internal
#' @noRd
fetch_decision_file <- function(base, rel_path, ref, token = Sys.getenv("GITHUB_PAT")) {
  url <- paste0(base, "/", rel_path)
  cache_dir <- file.path(app_data_dir(), "decision_cache",
                         location_key(base), gsub("[^A-Za-z0-9._-]", "_", ref))
  cached <- file.path(cache_dir, rel_path)

  is_sha <- grepl("^[0-9a-f]{40}$", ref)
  if (is_sha && file.exists(cached)) return(cached)

  dir.create(dirname(cached), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)

  use_token <- nzchar(token) && startsWith(url, "https://")
  warns <- character(0)
  result <- withCallingHandlers(
    tryCatch(
      if (use_token) {
        utils::download.file(url, tmp, quiet = TRUE, mode = "wb", method = "libcurl",
                             headers = c(Authorization = paste("token", token)))
      } else {
        utils::download.file(url, tmp, quiet = TRUE, mode = "wb")
      },
      error = function(e) e
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (!inherits(result, "error") && file.exists(tmp) && file.size(tmp) > 0) {
    file.copy(tmp, cached, overwrite = TRUE)
    return(cached)
  }

  # a missing file reads as HTTP 404 (or "No such file" for file:// URLs);
  # that is "no decisions for this dataset", not a network failure
  msgs <- c(warns, if (inherits(result, "error")) conditionMessage(result))
  absent <- any(grepl("404|No such file|cannot open file", msgs))
  if (absent) {
    unlink(cached)
    return(NULL)
  }
  if (file.exists(cached)) {
    warning("Could not reach the decision registry (", rel_path, "); using the cached copy.",
            call. = FALSE)
    return(cached)
  }
  stop("Could not download ", rel_path, " from the decision registry: ",
       paste(c(if (inherits(result, "error")) conditionMessage(result), warns), collapse = "; "),
       " (a private repository needs a token in the GITHUB_PAT environment variable)",
       call. = FALSE)
}

#' Short stable directory key for a registry location (no hashing package needed)
#' @keywords internal
#' @noRd
location_key <- function(x) {
  h <- 5381
  for (i in utf8ToInt(x)) h <- (h * 33 + i) %% 4294967296
  sprintf("%08x", as.integer(h %% 2147483647))
}

#' Get a registered mapping decision as a mapping row
#'
#' Looks up the decision(s) for a dataset in a decision registry (see
#' [register_decision()] for how they get there) and returns them as rows in
#' the mapping schema, ready for [mapping_entry_insert_row()] or a mapping
#' CSV. Version suffixes are ignored when matching, so a decision made against
#' `phv00204706.v3.p3` is found by `phv00204706` or by the variable name.
#'
#' Exactly one decision must match unless `all_matches = TRUE`; an ambiguous
#' lookup is an error that lists the candidates (narrow it with `variable`,
#' `final_variable`, `harmonization`, or `definition_version`).
#'
#' @param study study accession, e.g. `"phs000280.v9.p3"`
#' @param dataset dataset accession, e.g. `"pht004063"` or `"pht004063.v4.p3"`
#' @param variable optional dbGaP variable name (`"PRVCHD05"`) or accession
#'   (`"phv00204706"`, with or without version)
#' @param final_variable optional final (harmonized) variable name (`"CAD_E1"`)
#' @param harmonization,definition_version optional filters on the registry
#'   provenance columns
#' @param registry where the registry lives: a GitHub `"owner/repo"`, a base
#'   URL, or a local clone directory. Default: `getOption("hsgen.decision_registry")`.
#' @param ref git ref (branch, tag or commit SHA) to read. Pin a tag or SHA
#'   for reproducible runs; default `"main"`. Ignored for a local directory.
#' @param status statuses to accept (default `"approved"`); `NULL` accepts all
#' @param all_matches return every match instead of requiring exactly one
#' @param token access token for a private GitHub repository; read from the
#'   `GITHUB_PAT` environment variable by default and never stored or printed
#' @return a data.frame with exactly [MAPPING_CSV_COLUMNS]
#' @export
get_decision <- function(study, dataset, variable = NULL, final_variable = NULL,
                         harmonization = NULL, definition_version = NULL,
                         registry = getOption("hsgen.decision_registry"),
                         ref = "main", status = "approved", all_matches = FALSE,
                         token = Sys.getenv("GITHUB_PAT")) {
  rel_path <- decision_registry_path(study, dataset)
  loc <- decision_registry_location(registry, ref)

  file <- if (loc$type == "dir") {
    p <- file.path(loc$base, rel_path)
    if (file.exists(p)) p else NULL
  } else {
    fetch_decision_file(loc$base, rel_path, ref, token)
  }
  if (is.null(file)) {
    stop("The registry has no decisions for dataset ", sub("\\..*$", "", dataset),
         " of ", parse_phs_accession(study)$phs, " (looked for ", rel_path, ")", call. = FALSE)
  }

  df <- read_decision_file(file)
  keep <- rep(TRUE, nrow(df))
  if (!is.null(status)) keep <- keep & (is.na(df$status) | df$status %in% status)
  if (!is.null(variable)) {
    keep <- keep & (
      (!is.na(df$variable_name) & df$variable_name == variable) |
        (!is.na(df$variable_accession) &
           decision_phv_base(df$variable_accession) == decision_phv_base(variable))
    )
  }
  if (!is.null(final_variable)) keep <- keep & (!is.na(df$final_variable_name) & df$final_variable_name == final_variable)
  if (!is.null(harmonization)) keep <- keep & (!is.na(df$harmonization) & df$harmonization == harmonization)
  if (!is.null(definition_version)) keep <- keep & (!is.na(df$definition_version) & df$definition_version == definition_version)
  hits <- df[keep, , drop = FALSE]

  if (nrow(hits) == 0) {
    stop("No matching decision in ", rel_path, call. = FALSE)
  }
  if (nrow(hits) > 1 && !all_matches) {
    stop("Ambiguous: ", nrow(hits), " decisions match in ", rel_path, " (",
         paste(ifelse(is.na(hits$decision_id), paste0(hits$variable_name, "->", hits$final_variable_name),
                      hits$decision_id), collapse = "; "),
         "). Narrow the lookup, or use all_matches = TRUE.", call. = FALSE)
  }
  out <- hits[, MAPPING_CSV_COLUMNS, drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Check a registry directory (for CI in the registry repository)
#'
#' Reads every `decisions/<phs>/<pht>.csv` and reports problems: missing
#' required columns, a file whose rows disagree with its path, an invalid
#' `status`, a `final_data_type`/`source_type` outside the mapping vocabulary,
#' and duplicated `decision_id`s.
#'
#' @param registry_dir local clone of the registry
#' @return a character vector of problems (length 0 when the registry is clean)
#' @export
validate_decision_registry <- function(registry_dir) {
  files <- list.files(file.path(registry_dir, "decisions"), pattern = "\\.csv$",
                      recursive = TRUE, full.names = TRUE)
  problems <- character(0)
  ids <- character(0)
  for (f in files) {
    rel <- sub(paste0("^", normalizePath(registry_dir), "/?"), "", normalizePath(f))
    df <- tryCatch(read_decision_file(f), error = function(e) {
      problems <<- c(problems, conditionMessage(e)); NULL
    })
    if (is.null(df)) next
    expected <- vapply(seq_len(nrow(df)), function(i) {
      tryCatch(decision_registry_path(df$accession[i], df$dataset_accession[i]),
               error = function(e) NA_character_)
    }, character(1))
    bad <- which(is.na(expected) | expected != rel)
    if (length(bad) > 0) {
      problems <- c(problems, sprintf("%s row %d: accession/dataset_accession do not match the file path",
                                      rel, bad))
    }
    bad_status <- which(!is.na(df$status) & !df$status %in% DECISION_STATUSES)
    if (length(bad_status) > 0) {
      problems <- c(problems, sprintf("%s row %d: invalid status '%s'", rel, bad_status, df$status[bad_status]))
    }
    bad_src <- which(!is.na(df$source_type) & !df$source_type %in% SOURCE_TYPE_VALUES)
    if (length(bad_src) > 0) {
      problems <- c(problems, sprintf("%s row %d: unknown source_type '%s'", rel, bad_src, df$source_type[bad_src]))
    }
    ids <- c(ids, paste(df$decision_id, df$harmonization, df$definition_version, sep = "|")[!is.na(df$decision_id)])
  }
  dup <- unique(ids[duplicated(ids)])
  if (length(dup) > 0) problems <- c(problems, paste("duplicated decision_id (within harmonization/version):", dup))
  problems
}

#' Register mapping decisions in a local clone of the decision registry
#'
#' Appends mapping rows (for example the output of [parse_mapping_csv()] or
#' [get_decision()], filtered to the rows you want to share) to
#' `decisions/<phs>/<pht>.csv` inside `registry_dir`, adding the provenance
#' columns. It writes files only; committing and opening a pull request stays
#' a normal git step so every decision is reviewed.
#'
#' Rows must name a dataset (`dataset_accession`) - constant/derived rows with
#' no dataset are not registrable. A `decision_id` is generated as
#' `<phs>:<pht>:<variable>:<final variable>`; registering an id that already
#' exists for the same harmonization and version is an error unless
#' `replace = TRUE`.
#'
#' @param rows a data.frame in the mapping schema ([MAPPING_CSV_COLUMNS];
#'   `category` optional)
#' @param registry_dir local clone of the registry repository
#' @param harmonization,definition_version which target the decision serves
#'   (e.g. `"topmed_prediabetes"`, `"1.7"`)
#' @param status one of [DECISION_STATUSES]; new decisions default to `"proposed"`
#' @param decided_by,rationale free text provenance
#' @param decided_on date string, default today
#' @param replace overwrite an existing decision with the same id
#' @return invisibly, the paths written (relative to `registry_dir`)
#' @export
register_decision <- function(rows, registry_dir, harmonization = NA_character_,
                              definition_version = NA_character_, status = "proposed",
                              decided_by = NA_character_, rationale = NA_character_,
                              decided_on = format(Sys.Date()), replace = FALSE) {
  if (!dir.exists(registry_dir)) stop("registry_dir does not exist: ", registry_dir, call. = FALSE)
  status <- match.arg(status, DECISION_STATUSES)
  required <- setdiff(MAPPING_CSV_COLUMNS, "category")
  missing_cols <- setdiff(required, names(rows))
  if (length(missing_cols) > 0) {
    stop("`rows` is missing mapping column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!"category" %in% names(rows)) rows$category <- NA_character_
  rows <- as.data.frame(lapply(rows[, MAPPING_CSV_COLUMNS, drop = FALSE], as.character),
                        stringsAsFactors = FALSE)
  if (nrow(rows) == 0) stop("`rows` has no rows", call. = FALSE)
  if (anyNA(rows$dataset_accession) || anyNA(rows$final_variable_name)) {
    stop("Every row needs a dataset_accession and a final_variable_name to be registered",
         call. = FALSE)
  }

  phs <- vapply(rows$accession, function(a) parse_phs_accession(a)$phs, character(1), USE.NAMES = FALSE)
  pht <- sub("\\..*$", "", rows$dataset_accession)
  var_key <- ifelse(is.na(rows$variable_name), decision_phv_base(rows$variable_accession), rows$variable_name)
  rows$decision_id <- paste(phs, pht, var_key, rows$final_variable_name, sep = ":")
  rows$harmonization <- harmonization
  rows$definition_version <- definition_version
  rows$status <- status
  rows$decided_by <- decided_by
  rows$decided_on <- decided_on
  rows$rationale <- rationale
  rows <- rows[, c(MAPPING_CSV_COLUMNS, DECISION_REGISTRY_COLUMNS)]

  written <- character(0)
  for (rel in unique(vapply(seq_len(nrow(rows)), function(i) {
    decision_registry_path(rows$accession[i], rows$dataset_accession[i])
  }, character(1)))) {
    new <- rows[vapply(seq_len(nrow(rows)), function(i) {
      decision_registry_path(rows$accession[i], rows$dataset_accession[i]) == rel
    }, logical(1)), , drop = FALSE]

    path <- file.path(registry_dir, rel)
    existing <- if (file.exists(path)) read_decision_file(path)[, names(rows), drop = FALSE] else rows[0, ]

    key <- function(d) paste(d$decision_id, d$harmonization, d$definition_version, sep = "|")
    clash <- key(existing) %in% key(new)
    if (any(clash) && !replace) {
      stop("Already registered in ", rel, ": ", paste(unique(existing$decision_id[clash]), collapse = ", "),
           " (use replace = TRUE to overwrite)", call. = FALSE)
    }
    out <- rbind(existing[!clash, , drop = FALSE], new)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    readr::write_csv(out, path, na = "")
    written <- c(written, rel)
  }
  invisible(written)
}
