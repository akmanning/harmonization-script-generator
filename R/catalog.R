#' Open (creating if necessary) the local study variable catalog
#'
#' @param path SQLite file path, default [catalog_db_path()]
#' @return a `DBIConnection`; caller is responsible for `DBI::dbDisconnect()`
#' @export
open_catalog_db <- function(path = catalog_db_path()) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(con, "PRAGMA foreign_keys = ON;")
  create_catalog_schema(con)
  con
}

#' @keywords internal
#' @noRd
create_catalog_schema <- function(con) {
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS studies (
      accession TEXT PRIMARY KEY,
      phs_id TEXT NOT NULL,
      version TEXT,
      participant_set TEXT,
      source TEXT,
      staging_dir TEXT,
      ingested_at TEXT NOT NULL
    );")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS datasets (
      accession TEXT PRIMARY KEY,
      study_accession TEXT NOT NULL,
      name TEXT,
      description TEXT,
      participant_set TEXT,
      date_created TEXT,
      dict_file TEXT,
      report_file TEXT,
      has_dict INTEGER NOT NULL,
      has_report INTEGER NOT NULL
    );")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS variables (
      phv_id TEXT PRIMARY KEY,
      phv_base TEXT NOT NULL,
      dataset_accession TEXT NOT NULL,
      study_accession TEXT NOT NULL,
      var_name TEXT NOT NULL,
      description TEXT,
      type TEXT,
      reported_type TEXT,
      units TEXT,
      n INTEGER, nulls INTEGER, mean REAL, sd REAL, median REAL, min REAL, max REAL,
      male_count INTEGER, female_count INTEGER,
      has_dict INTEGER NOT NULL,
      has_report INTEGER NOT NULL,
      search_text TEXT NOT NULL
    );")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_variables_dataset ON variables(dataset_accession);")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_variables_study ON variables(study_accession);")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_variables_varname ON variables(var_name);")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS variable_dict_values (
      phv_id TEXT NOT NULL, code TEXT, label TEXT
    );")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS variable_enums (
      phv_id TEXT NOT NULL, consent_group TEXT NOT NULL, code TEXT, label TEXT, count INTEGER
    );")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS variable_examples (
      phv_id TEXT NOT NULL, consent_group TEXT NOT NULL, value TEXT, count INTEGER
    );")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS variable_consent_stats (
      phv_id TEXT NOT NULL, consent_group TEXT NOT NULL,
      n INTEGER, nulls INTEGER, mean REAL, sd REAL, median REAL, min REAL, max REAL,
      male_count INTEGER, female_count INTEGER
    );")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_enums_phv ON variable_enums(phv_id);")
  invisible(con)
}

strip_participant_suffix <- function(phv_id) {
  sub("\\.p\\d+$", "", phv_id)
}

#' Ingest one study's dbGaP metadata bundle into the catalog
#'
#' Pairs `*.data_dict.xml` and `*.var_report.xml` files in `dir` by dataset
#' (pht) id, parses both, and replaces that study's rows in the catalog
#' idempotently (a prior ingestion of the same accession is fully removed
#' first). A dataset present in only one of the two file types is still
#' ingested (with reduced detail) and reported back as a warning, matching
#' the mixed-consortium reality of a real dbGaP metadata bundle (e.g. shared
#' GENEVA/CHARGE/CCDG datasets whose var_report lives under a different phs).
#'
#' @param dir directory containing the XML files (already staged locally)
#' @param accession full study accession, e.g. `"phs000280.v9.p3"`
#' @param source one of `"local"`, `"ncbi"`, `"gcs"`
#' @param staging_dir directory recorded as this study's staging location
#'   (defaults to `dir`)
#' @param con optional open catalog connection; defaults to [open_catalog_db()]
#'   and closes it on exit
#' @return an ingestion summary list: `datasets_found`, `variables_indexed`,
#'   `paired`, `dict_only`, `report_only`, `warnings` (character vector)
#' @export
ingest_study <- function(dir, accession, source = c("local", "ncbi", "gcs"),
                          staging_dir = dir, con = NULL) {
  source <- match.arg(source)
  parsed_accession <- parse_phs_accession(accession)

  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)

  dict_files <- list.files(dir, pattern = "\\.data_dict\\.xml$", full.names = TRUE)
  report_files <- list.files(dir, pattern = "\\.var_report\\.xml$", full.names = TRUE)

  warnings_out <- character(0)
  if (length(dict_files) == 0 && length(report_files) == 0) {
    stop("No *.data_dict.xml or *.var_report.xml files found in: ", dir, call. = FALSE)
  }

  dicts <- purrr::map(dict_files, function(f) tryCatch(parse_data_dict(f), error = function(e) NULL))
  dict_pht <- vapply(dicts, function(d) if (is.null(d)) NA_character_ else d$dataset$pht_id, character(1))
  bad_dicts <- dict_files[is.na(dict_pht)]
  if (length(bad_dicts) > 0) {
    warnings_out <- c(warnings_out, paste0("Failed to parse data_dict file: ", basename(bad_dicts)))
  }
  dicts <- dicts[!is.na(dict_pht)]
  names(dicts) <- dict_pht[!is.na(dict_pht)]
  dict_file_by_pht <- setNames(dict_files[!is.na(dict_pht)], dict_pht[!is.na(dict_pht)])

  reports <- purrr::map(report_files, function(f) tryCatch(parse_var_report(f), error = function(e) NULL))
  report_pht <- vapply(reports, function(r) if (is.null(r)) NA_character_ else r$dataset$dataset_id, character(1))
  bad_reports <- report_files[is.na(report_pht)]
  if (length(bad_reports) > 0) {
    warnings_out <- c(warnings_out, paste0("Failed to parse var_report file: ", basename(bad_reports)))
  }
  reports <- reports[!is.na(report_pht)]
  names(reports) <- report_pht[!is.na(report_pht)]
  report_file_by_pht <- setNames(report_files[!is.na(report_pht)], report_pht[!is.na(report_pht)])

  all_pht <- union(names(dicts), names(reports))
  dict_only <- setdiff(names(dicts), names(reports))
  report_only <- setdiff(names(reports), names(dicts))
  if (length(dict_only) > 0) {
    warnings_out <- c(warnings_out, paste0(
      "No var_report matched for dataset ", dict_only,
      " (", basename(dict_file_by_pht[dict_only]), ") - ingested definitions only, no statistics."
    ))
  }
  if (length(report_only) > 0) {
    warnings_out <- c(warnings_out, paste0(
      "No data_dict matched for dataset ", report_only,
      " (", basename(report_file_by_pht[report_only]), ") - ingested statistics only, no coded-value definitions."
    ))
  }

  dataset_rows <- list()
  variable_rows <- list()
  dict_value_rows <- list()
  enum_rows <- list()
  example_rows <- list()
  consent_stat_rows <- list()

  for (pht in all_pht) {
    dict <- dicts[[pht]]
    report <- reports[[pht]]
    has_dict <- !is.null(dict)
    has_report <- !is.null(report)

    dataset_name <- if (has_report) report$dataset$dataset_name else derive_dataset_name_from_filename(dict_file_by_pht[[pht]])
    description <- NA_character_
    date_created <- if (has_report) report$dataset$date_created else dict$dataset$date_created
    participant_set <- if (has_report) report$dataset$participant_set else dict$dataset$participant_set

    dataset_rows[[pht]] <- data.frame(
      accession = pht,
      study_accession = accession,
      name = dataset_name,
      description = description,
      participant_set = participant_set,
      date_created = date_created,
      dict_file = if (has_dict) basename(dict_file_by_pht[[pht]]) else NA_character_,
      report_file = if (has_report) basename(report_file_by_pht[[pht]]) else NA_character_,
      has_dict = as.integer(has_dict),
      has_report = as.integer(has_report),
      stringsAsFactors = FALSE
    )

    if (has_dict && !has_report) {
      dict_value_rows[[length(dict_value_rows) + 1]] <- dict$values
    }

    if (has_report) {
      rv <- report$variables
      dict_join_key <- strip_participant_suffix(rv$phv_id)
      dict_lookup <- if (has_dict) setNames(dict$variables$type, dict$variables$phv_id) else c()
      dict_unit_lookup <- if (has_dict) setNames(dict$variables$unit, dict$variables$phv_id) else c()

      rv$type <- rv$calculated_type
      rv$type[is.na(rv$type)] <- unname(dict_lookup[dict_join_key[is.na(rv$type)]])
      rv$units_resolved <- rv$units
      missing_units <- is.na(rv$units_resolved)
      rv$units_resolved[missing_units] <- unname(dict_unit_lookup[dict_join_key[missing_units]])

      total_rows <- rv[rv$consent_group == "total", , drop = FALSE]
      total_rows$phv_base <- vapply(strsplit(total_rows$phv_id, "\\."), `[`, character(1), 1)
      total_rows$dataset_accession <- pht
      total_rows$study_accession <- accession
      total_rows$has_dict <- as.integer(has_dict)
      total_rows$has_report <- 1L

      if (has_dict) {
        # Re-key dict-defined coded values from the dict's own id (e.g.
        # "phv00203163.v4") to the report's total-entry id (e.g.
        # "phv00203163.v4.p3") so variable_dict_values.phv_id matches
        # variables.phv_id, the same key used everywhere else.
        id_map <- setNames(total_rows$phv_id, strip_participant_suffix(total_rows$phv_id))
        dv <- dict$values
        dv$phv_id <- unname(id_map[dv$phv_id])
        dv <- dv[!is.na(dv$phv_id), , drop = FALSE]
        if (nrow(dv) > 0) dict_value_rows[[length(dict_value_rows) + 1]] <- dv
      }

      enums_total <- report$enums[report$enums$consent_group == "total", , drop = FALSE]
      search_texts <- vapply(seq_len(nrow(total_rows)), function(i) {
        labels <- enums_total$label[enums_total$phv_id == total_rows$phv_id[i]]
        build_search_text(total_rows$var_name[i], total_rows$description[i], dataset_name, labels)
      }, character(1))

      variable_rows[[length(variable_rows) + 1]] <- data.frame(
        phv_id = total_rows$phv_id,
        phv_base = total_rows$phv_base,
        dataset_accession = pht,
        study_accession = accession,
        var_name = total_rows$var_name,
        description = total_rows$description,
        type = total_rows$type,
        reported_type = total_rows$reported_type,
        units = total_rows$units_resolved,
        n = total_rows$n, nulls = total_rows$nulls, mean = total_rows$mean, sd = total_rows$sd,
        median = total_rows$median, min = total_rows$min, max = total_rows$max,
        male_count = total_rows$male_count, female_count = total_rows$female_count,
        has_dict = total_rows$has_dict, has_report = total_rows$has_report,
        search_text = search_texts,
        stringsAsFactors = FALSE
      )

      enum_rows[[length(enum_rows) + 1]] <- report$enums
      example_rows[[length(example_rows) + 1]] <- report$examples
      consent_stat_rows[[length(consent_stat_rows) + 1]] <- rv[, c(
        "phv_id", "consent_group", "n", "nulls", "mean", "sd", "median", "min", "max",
        "male_count", "female_count"
      )]
    } else {
      dv <- dict$variables
      search_texts <- vapply(seq_len(nrow(dv)), function(i) {
        build_search_text(dv$var_name[i], dv$description[i], dataset_name, character(0))
      }, character(1))
      variable_rows[[length(variable_rows) + 1]] <- data.frame(
        phv_id = dv$phv_id,
        phv_base = vapply(strsplit(dv$phv_id, "\\."), `[`, character(1), 1),
        dataset_accession = pht,
        study_accession = accession,
        var_name = dv$var_name,
        description = dv$description,
        type = dv$type,
        reported_type = NA_character_,
        units = dv$unit,
        n = NA_integer_, nulls = NA_integer_, mean = NA_real_, sd = NA_real_,
        median = NA_real_, min = NA_real_, max = NA_real_,
        male_count = NA_integer_, female_count = NA_integer_,
        has_dict = 1L, has_report = 0L,
        search_text = search_texts,
        stringsAsFactors = FALSE
      )
    }
  }

  datasets_df <- do.call(rbind, dataset_rows)
  variables_df <- do.call(rbind, variable_rows)
  dict_values_df <- if (length(dict_value_rows) > 0) do.call(rbind, dict_value_rows) else NULL
  enums_df <- if (length(enum_rows) > 0) do.call(rbind, enum_rows) else NULL
  examples_df <- if (length(example_rows) > 0) do.call(rbind, example_rows) else NULL
  consent_stats_df <- if (length(consent_stat_rows) > 0) do.call(rbind, consent_stat_rows) else NULL

  DBI::dbWithTransaction(con, {
    remove_study(con, accession)

    DBI::dbExecute(
      con,
      "INSERT INTO studies (accession, phs_id, version, participant_set, source, staging_dir, ingested_at)
       VALUES (?, ?, ?, ?, ?, ?, ?);",
      params = list(
        accession, parsed_accession$phs, parsed_accession$v, parsed_accession$p,
        source, staging_dir, format(Sys.time(), "%Y-%m-%dT%H:%M:%OS0", tz = "UTC")
      )
    )
    DBI::dbWriteTable(con, "datasets", datasets_df, append = TRUE, row.names = FALSE)
    DBI::dbWriteTable(con, "variables", variables_df, append = TRUE, row.names = FALSE)
    if (!is.null(dict_values_df) && nrow(dict_values_df) > 0) {
      DBI::dbWriteTable(con, "variable_dict_values", dict_values_df, append = TRUE, row.names = FALSE)
    }
    if (!is.null(enums_df) && nrow(enums_df) > 0) {
      DBI::dbWriteTable(con, "variable_enums", enums_df, append = TRUE, row.names = FALSE)
    }
    if (!is.null(examples_df) && nrow(examples_df) > 0) {
      DBI::dbWriteTable(con, "variable_examples", examples_df, append = TRUE, row.names = FALSE)
    }
    if (!is.null(consent_stats_df) && nrow(consent_stats_df) > 0) {
      DBI::dbWriteTable(con, "variable_consent_stats", consent_stats_df, append = TRUE, row.names = FALSE)
    }
  })

  list(
    datasets_found = length(all_pht),
    variables_indexed = nrow(variables_df),
    paired = length(intersect(names(dicts), names(reports))),
    dict_only = length(dict_only),
    report_only = length(report_only),
    warnings = warnings_out
  )
}

#' Remove a study's rows from the catalog (used before re-ingestion)
#' @param con catalog connection
#' @param accession study accession to remove
#' @export
remove_study <- function(con, accession) {
  dataset_accessions <- DBI::dbGetQuery(
    con, "SELECT accession FROM datasets WHERE study_accession = ?;", params = list(accession)
  )$accession
  if (length(dataset_accessions) > 0) {
    phv_ids <- DBI::dbGetQuery(
      con, "SELECT phv_id FROM variables WHERE study_accession = ?;", params = list(accession)
    )$phv_id
    if (length(phv_ids) > 0) {
      placeholders <- paste(rep("?", length(phv_ids)), collapse = ",")
      for (tbl in c("variable_dict_values", "variable_enums", "variable_examples", "variable_consent_stats")) {
        DBI::dbExecute(con, sprintf("DELETE FROM %s WHERE phv_id IN (%s);", tbl, placeholders), params = as.list(phv_ids))
      }
    }
    DBI::dbExecute(con, "DELETE FROM variables WHERE study_accession = ?;", params = list(accession))
    DBI::dbExecute(con, "DELETE FROM datasets WHERE study_accession = ?;", params = list(accession))
  }
  DBI::dbExecute(con, "DELETE FROM studies WHERE accession = ?;", params = list(accession))
  invisible(NULL)
}

derive_dataset_name_from_filename <- function(path) {
  fn <- basename(path)
  fn <- sub("\\.data_dict\\.xml$", "", fn)
  parts <- strsplit(fn, "\\.")[[1]]
  # drop leading phs.v# and pht.v# tokens, keep the remaining dataset-name token(s)
  parts <- parts[-(1:4)]
  paste(parts, collapse = ".")
}

#' List studies currently in the catalog
#' @param con optional open connection; defaults to a fresh [open_catalog_db()]
#' @return data.frame of the `studies` table
#' @export
list_studies <- function(con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbGetQuery(con, "SELECT * FROM studies ORDER BY ingested_at DESC;")
}
