#' URL template for the NCBI public `pheno_variable_summaries` directory
#' @export
NCBI_URL_TEMPLATE <- "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/{phs}/{phs}.{v}.{p}/pheno_variable_summaries/"

#' Pre-fill the NCBI fetch URL for a study accession
#'
#' The field stays editable in the UI; this only supplies a sensible default.
#'
#' @param accession full study accession, e.g. `"phs000280.v9.p3"`
#' @return the expanded URL
#' @export
ncbi_url_for_accession <- function(accession) {
  parsed <- parse_phs_accession(accession)
  if (is.na(parsed$v) || is.na(parsed$p)) {
    stop("ncbi_url_for_accession() needs a full phs.vN.pN accession, got: ", accession, call. = FALSE)
  }
  expand_path_template(NCBI_URL_TEMPLATE, list(phs = parsed$phs, v = parsed$v, p = parsed$p))
}

#' List the data_dict/var_report files at an NCBI `pheno_variable_summaries` URL
#'
#' Retrieves the directory listing over HTTPS and filters to
#' `*.data_dict.xml` / `*.var_report.xml` whose filename starts with the given
#' phs accession (the shared ARIC-family directory also lists files
#' belonging to other phs accessions, e.g. GENEVA/CHARGE/CCDG companion
#' studies, which must be excluded).
#'
#' @param url the directory URL (e.g. from [ncbi_url_for_accession()])
#' @param accession full study accession used as the filename filter prefix
#' @return character vector of matched filenames (not full URLs)
#' @export
ncbi_list_files <- function(url, accession) {
  doc <- tryCatch(
    xml2::read_html(url),
    error = function(e) {
      stop("Could not reach NCBI URL (", conditionMessage(e), "): ", url, call. = FALSE)
    }
  )
  hrefs <- xml2::xml_attr(xml2::xml_find_all(doc, "//a"), "href")
  hrefs <- hrefs[!is.na(hrefs)]
  filenames <- basename(hrefs)
  # Both filename shapes start with "{phs}.{v}." - the participant-set tag
  # appears later (only in var_report names, after the pht token), so it is
  # not part of this prefix. Filtering on phs+version excludes files that
  # belong to other phs accessions sharing this directory (e.g. GENEVA/CHARGE
  # companion studies), which is what matters for correctness.
  parsed <- parse_phs_accession(accession)
  prefix <- paste0(parsed$phs, ".", parsed$v, ".")
  is_dict <- grepl("\\.data_dict\\.xml$", filenames) & startsWith(filenames, prefix)
  is_report <- grepl("\\.var_report\\.xml$", filenames) & startsWith(filenames, prefix)
  sort(unique(filenames[is_dict | is_report]))
}

#' Download NCBI metadata files and ingest them into the catalog
#'
#' Downloads to `{app_data}/studies/{accession}/` (skips files already
#' present with a non-zero size so a partial run can be resumed), then calls
#' [ingest_study()]. These files are public dbGaP metadata summaries (no
#' subject-level data), so no credentials are required and this works
#' off-Terra.
#'
#' @param url the `pheno_variable_summaries` directory URL
#' @param accession full study accession, e.g. `"phs000280.v9.p3"`
#' @param dest_dir local directory to download into, default [study_staging_dir()]
#' @param retries number of retry attempts per file on download failure
#' @param progress optional callback `function(done, total, filename)` called after each file
#' @return the [ingest_study()] summary, with `files_downloaded` and `files_skipped_existing` added
#' @export
ncbi_fetch_and_ingest <- function(url, accession, dest_dir = study_staging_dir(accession),
                                   retries = 3, progress = NULL) {
  files <- ncbi_list_files(url, accession)
  if (length(files) == 0) {
    stop("No *.data_dict.xml / *.var_report.xml files matched accession ", accession, " at: ", url, call. = FALSE)
  }

  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  base_url <- if (endsWith(url, "/")) url else paste0(url, "/")

  downloaded <- 0L
  skipped <- 0L
  for (i in seq_along(files)) {
    f <- files[i]
    dest <- file.path(dest_dir, f)
    if (file.exists(dest) && file.size(dest) > 0) {
      skipped <- skipped + 1L
    } else {
      ok <- FALSE
      last_error <- NULL
      for (attempt in seq_len(retries)) {
        result <- tryCatch({
          utils::download.file(paste0(base_url, f), dest, quiet = TRUE, mode = "wb")
          TRUE
        }, error = function(e) {
          last_error <<- conditionMessage(e)
          FALSE
        })
        if (isTRUE(result) && file.exists(dest) && file.size(dest) > 0) {
          ok <- TRUE
          break
        }
      }
      if (!ok) {
        stop("Failed to download ", f, " after ", retries, " attempts: ", last_error, call. = FALSE)
      }
      downloaded <- downloaded + 1L
    }
    if (!is.null(progress)) progress(i, length(files), f)
  }

  summary_ <- ingest_study(dest_dir, accession, source = "ncbi", staging_dir = dest_dir)
  summary_$files_downloaded <- downloaded
  summary_$files_skipped_existing <- skipped
  summary_
}
