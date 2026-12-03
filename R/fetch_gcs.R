#' Check whether `gsutil` is available on PATH
#' @return logical
#' @export
gsutil_available <- function() {
  nzchar(Sys.which("gsutil"))
}

#' Run a `gsutil` subcommand, returning stdout lines and surfacing errors verbatim
#'
#' @param args character vector of arguments (e.g. `c("ls", "gs://bucket/*")`)
#' @return character vector of stdout lines
#' @keywords internal
#' @noRd
run_gsutil <- function(args) {
  if (!gsutil_available()) {
    stop(
      "gsutil is not on PATH. The GCS fetch requires running on Terra/AnVIL ",
      "(or another environment with the Google Cloud SDK installed and authenticated).",
      call. = FALSE
    )
  }
  result <- suppressWarnings(system2("gsutil", args, stdout = TRUE, stderr = TRUE))
  status <- attr(result, "status")
  if (!is.null(status) && status != 0) {
    stop("gsutil ", paste(args, collapse = " "), " failed:\n", paste(result, collapse = "\n"), call. = FALSE)
  }
  result
}

#' List data_dict/var_report files for a study under a GCS bucket prefix
#'
#' Searches consent-group subfolders (e.g. `phs000280.v9.p3.c1/`) under
#' `bucket_prefix` for `*{phs}*data_dict.xml` and for `var_report.xml`
#' objects. Because a substudy dataset's `var_report` carries the substudy's
#' phs (not `phs`), all `var_report` objects are listed and then reduced to
#' those that start with `phs` or whose dataset id (`pht.vN`) matches one of
#' this study's data dictionaries; see `select_study_metadata_files()`.
#'
#' @param bucket_prefix e.g. `"gs://fc-secure-.../dbgap/"`
#' @param phs bare phs id, e.g. `"phs000280"` (no version/participant-set)
#' @return character vector of matched `gs://` object paths
#' @export
gcs_list_files <- function(bucket_prefix, phs) {
  prefix <- sub("/+$", "", bucket_prefix)
  patterns <- c(
    paste0(prefix, "/**/*", phs, "*data_dict.xml"),
    paste0(prefix, "/**/*var_report.xml")
  )
  paths <- unlist(lapply(patterns, function(p) {
    tryCatch(
      run_gsutil(c("ls", p)),
      error = function(e) {
        # "no matches" is an expected outcome for one of the two patterns
        # (e.g. a dataset with no var_report yet) and is swallowed to an
        # empty result; anything else (auth failure, gsutil missing, network)
        # is a real problem and must propagate verbatim per spec.
        if (grepl("matched no objects", conditionMessage(e), fixed = TRUE)) {
          character(0)
        } else {
          stop(e)
        }
      }
    )
  }))
  paths <- paths[grepl("^gs://", paths)]
  select_study_metadata_files(paths, phs)
}

#' Download study metadata files from a GCS bucket and ingest them
#'
#' @param bucket_prefix e.g. `"gs://fc-secure-.../dbgap/"`
#' @param accession full study accession, e.g. `"phs000280.v9.p3"` (used for
#'   ingestion; the bucket search itself filters on the bare phs id)
#' @param dest_dir local directory to copy into, default [study_staging_dir()]
#' @return the [ingest_study()] summary, with `files_downloaded` added
#' @export
gcs_fetch_and_ingest <- function(bucket_prefix, accession, dest_dir = study_staging_dir(accession)) {
  phs <- parse_phs_accession(accession)$phs
  gs_paths <- gcs_list_files(bucket_prefix, phs)
  if (length(gs_paths) == 0) {
    stop("No *.data_dict.xml / *.var_report.xml objects matched ", phs, " under: ", bucket_prefix, call. = FALSE)
  }

  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  run_gsutil(c("-m", "cp", gs_paths, dest_dir))

  summary_ <- ingest_study(dest_dir, accession, source = "gcs", staging_dir = dest_dir)
  summary_$files_downloaded <- length(gs_paths)
  summary_
}
