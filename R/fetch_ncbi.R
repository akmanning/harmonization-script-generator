#' URL template for the NCBI public `pheno_variable_summaries` directory
#' @export
NCBI_URL_TEMPLATE <- "https://ftp.ncbi.nlm.nih.gov/dbgap/studies/{phs}/{phs}.{v}.{p}/pheno_variable_summaries/"

#' URL for dbGaP's public dataset-description listing
#' @export
NCBI_DATASET_LIST_URL_TEMPLATE <- "https://www.ncbi.nlm.nih.gov/projects/gap/cgi-bin/GetListOfAllObjects.cgi?study_id={accession}&object_type=dataset"

#' Build the public dbGaP dataset-description listing URL
#' @param accession full study accession, e.g. `"phs000280.v9.p3"`
#' @return the listing URL
#' @export
ncbi_dataset_list_url <- function(accession) {
  expand_path_template(NCBI_DATASET_LIST_URL_TEMPLATE, list(accession = accession))
}

#' Parse dataset descriptions from dbGaP's public object-list HTML
#'
#' The listing is a variable-column HTML table. This parser recognizes common
#' PHT, name, and description header names and falls back to table-row text
#' for listings that omit a header row.
#'
#' @param html an xml2 HTML document, HTML text, or file path
#' @return data.frame with `accession`, `name`, `description`
#' @keywords internal
#' @noRd
parse_ncbi_dataset_descriptions <- function(html) {
  doc <- if (inherits(html, "xml_document")) {
    html
  } else if (is.character(html) && length(html) == 1 && grepl("^https?://", html)) {
    xml2::read_html(html)
  } else if (is.character(html) && length(html) == 1 && file.exists(html)) {
    xml2::read_html(html)
  } else {
    xml2::read_html(paste(html, collapse = "\n"))
  }

  normalize_accession <- function(x) {
    sub("(?i)^.*?(pht[0-9]+\\.v[0-9]+).*$", "\\1", x, perl = TRUE)
  }
  clean_text <- function(x) {
    x <- xml2::xml_text(x)
    trimws(gsub("[[:space:]]+", " ", paste(x, collapse = " ")))
  }

  rows <- xml2::xml_find_all(doc, "//tr")
  records <- list()
  headers <- NULL
  for (row in rows) {
    cells <- xml2::xml_find_all(row, "./th | ./td")
    if (length(cells) == 0) next
    text <- vapply(cells, clean_text, character(1))
    if (is.null(headers) && length(xml2::xml_find_all(row, "./th")) > 0) {
      normalized <- gsub("[^a-z]+", "_", tolower(text))
      headers <- normalized
      next
    }

    accession_text <- paste(text, collapse = " ")
    accession <- if (grepl("(?i)pht[0-9]+\\.v[0-9]+", accession_text)) {
      normalize_accession(regmatches(accession_text, regexpr("(?i)pht[0-9]+\\.v[0-9]+", accession_text, perl = TRUE)))
    } else {
      NA_character_
    }
    if (is.na(accession)) next

    if (!is.null(headers)) {
      accession_idx <- which(grepl("(?i)(accession|dataset.*id|pht)", headers))[1]
      name_idx <- which(grepl("(?i)(^name$|dataset_name|dataset.*name)", headers))[1]
      description_idx <- which(grepl("(?i)description", headers))[1]
      name <- if (!is.na(name_idx) && name_idx <= length(text)) text[name_idx] else NA_character_
      description <- if (!is.na(description_idx) && description_idx <= length(text)) text[description_idx] else NA_character_
    } else {
      accession_idx <- which(grepl("(?i)pht[0-9]+\\.v[0-9]+", text))[1]
      before <- if (accession_idx > 1) text[seq_len(accession_idx - 1)] else character(0)
      after <- if (accession_idx < length(text)) text[(accession_idx + 1):length(text)] else character(0)
      name <- if (length(before) > 0) before[which(nzchar(before))[1]] else NA_character_
      if (is.na(name) && length(after) > 0) name <- after[1]
      candidates <- after[nzchar(after)]
      candidates <- candidates[candidates != name]
      description <- if (length(candidates) > 0) candidates[which.max(nchar(candidates))] else NA_character_
    }

    if (!is.na(description) && nzchar(description)) {
      records[[length(records) + 1]] <- data.frame(
        accession = tolower(accession), name = name, description = description,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(records) == 0) {
    return(data.frame(accession = character(0), name = character(0),
                      description = character(0), stringsAsFactors = FALSE))
  }
  do.call(rbind, records)
}

#' Fetch dbGaP dataset descriptions and update the study catalog
#'
#' This public NCBI listing is supplemental metadata. Failure or an empty
#' listing leaves existing catalog descriptions unchanged.
#'
#' @param accession full study accession
#' @param con optional open catalog connection
#' @return data.frame of descriptions found and applied
#' @export
populate_ncbi_dataset_descriptions <- function(accession, con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)

  url <- ncbi_dataset_list_url(accession)
  doc <- tryCatch(xml2::read_html(url), error = function(e) NULL)
  if (is.null(doc)) return(data.frame(accession = character(0), name = character(0),
                                      description = character(0), stringsAsFactors = FALSE))
  descriptions <- parse_ncbi_dataset_descriptions(doc)
  if (nrow(descriptions) == 0) return(descriptions)

  applied <- list()
  for (i in seq_len(nrow(descriptions))) {
    desc <- descriptions[i, , drop = FALSE]
    DBI::dbExecute(
      con,
      "UPDATE datasets SET description = ? WHERE study_accession = ? AND accession = ?;",
      params = list(desc$description, accession, desc$accession)
    )
    rows <- DBI::dbGetQuery(
      con,
      "SELECT accession, name, description FROM datasets
       WHERE study_accession = ? AND accession = ?;",
      params = list(accession, desc$accession)
    )
    if (nrow(rows) == 1) applied[[length(applied) + 1]] <- rows
  }
  if (length(applied) == 0) descriptions[0, , drop = FALSE] else do.call(rbind, applied)
}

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

#' Select a study's data_dict/var_report files from a list of file names
#'
#' dbGaP file names are
#' `{phs}.{v}.{pht}.{ptv}.{dataset}.data_dict.xml` and
#' `{phs}.{v}.{pht}.{ptv}.{p}.{dataset}.var_report.xml`. For datasets that
#' belong to a substudy of a larger consortium (e.g. the GENEVA, PAGE/CALiCo
#' and ESP companions of ARIC), the `data_dict` carries the parent study's phs
#' accession but the `var_report` carries the **substudy's** (e.g.
#' `phs000090.v8.pht000114.v4.p2.GENEVA_ARIC_Subject_Phenotypes.var_report.xml`
#' pairs with `phs000280.v8.pht000114.v4.GENEVA_ARIC_Subject_Phenotypes.data_dict.xml`),
#' so a phs prefix alone cannot find the report.
#'
#' Selection rule, applied to base names:
#' 1. every `data_dict` whose name starts with the study's `phs[.version].`;
#' 2. every `var_report` whose name starts with the same prefix;
#' 3. every other `var_report` whose dataset key (`pht.vN`) equals that of a
#'    selected `data_dict`, regardless of its phs prefix.
#'
#' Files for datasets that have no `data_dict` under this study (genuinely
#' foreign companion studies sharing the directory) are still excluded.
#'
#' @param files character vector of file names or paths (matched on
#'   `basename()`, returned as given)
#' @param phs bare phs id, e.g. `"phs000280"`
#' @param version optional version token, e.g. `"v8"`; when `NA` any version
#'   of `phs` matches (used by the GCS path, which only knows the bare phs)
#' @return sorted unique subset of `files`
#' @keywords internal
#' @noRd
select_study_metadata_files <- function(files, phs, version = NA_character_) {
  base <- basename(files)
  prefix <- if (is.na(version)) paste0(phs, ".") else paste0(phs, ".", version, ".")
  own <- startsWith(base, prefix)
  is_dict <- grepl("\\.data_dict\\.xml$", base) & own
  is_report <- grepl("\\.var_report\\.xml$", base)
  key_re <- "pht[0-9]+\\.v[0-9]+"
  dataset_key <- ifelse(grepl(key_re, base), sub(paste0(".*?(", key_re, ").*"), "\\1", base, perl = TRUE), NA_character_)
  substudy_report <- is_report & !is.na(dataset_key) & dataset_key %in% dataset_key[is_dict]
  sort(unique(files[is_dict | (is_report & own) | substudy_report]))
}

#' List the data_dict/var_report files at an NCBI `pheno_variable_summaries` URL
#'
#' Retrieves the directory listing over HTTPS and filters to
#' `*.data_dict.xml` / `*.var_report.xml` belonging to the given phs
#' accession. The shared ARIC-family directory also lists files for other phs
#' accessions (GENEVA/PAGE/ESP/CHARGE/CCDG companion studies). Companion
#' `var_report` files that pair with one of this study's data dictionaries
#' (same `pht.vN` dataset id, different phs prefix) are kept; files for
#' datasets this study does not define are excluded. See
#' `select_study_metadata_files()`.
#'
#' @param url the directory URL (e.g. from [ncbi_url_for_accession()])
#' @param accession full study accession used to identify the study's files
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
  parsed <- parse_phs_accession(accession)
  select_study_metadata_files(filenames, parsed$phs, parsed$v)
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
  descriptions <- tryCatch(
    populate_ncbi_dataset_descriptions(accession),
    error = function(e) data.frame(
      accession = character(0), name = character(0), description = character(0),
      stringsAsFactors = FALSE
    )
  )
  summary_$dataset_descriptions_found <- nrow(descriptions)
  summary_
}
