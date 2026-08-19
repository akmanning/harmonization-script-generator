#' Ingest a study from a local folder already containing the XMLs
#'
#' The original workflow, and also the shared landing spot for
#' [ncbi_fetch_and_ingest()] and [gcs_fetch_and_ingest()] - all three fetch
#' paths call the same [ingest_study()] core.
#'
#' @param dir directory containing `*.data_dict.xml` / `*.var_report.xml` files
#' @param accession full study accession, e.g. `"phs000280.v9.p3"`
#' @return the [ingest_study()] summary
#' @export
local_fetch_and_ingest <- function(dir, accession) {
  if (!dir.exists(dir)) {
    stop("No such directory: ", dir, call. = FALSE)
  }
  ingest_study(dir, accession, source = "local", staging_dir = dir)
}
