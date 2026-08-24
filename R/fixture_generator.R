#' Generate synthetic dbGaP consent-group fixture files from the catalog
#'
#' Builds a small, credential-free stand-in for a study's subject-level dbGaP
#' download so generated extraction/cleaning scripts can be executed
#' end-to-end (with `data_mode = "local"`) in tests and CI. For every dataset
#' the mapping extracts from, one `.txt.gz` file per consent group is written
#' under `out_dir` at the exact relative path the project's dbGaP file
#' template produces, with:
#'
#' * dbGaP-style `#` comment header lines before the column header,
#' * real VARNAMEs (the mapped ones, from the catalog),
#' * categorical values sampled from the var_report's observed enum codes
#'   (weighted by their observed counts), continuous values drawn from the
#'   var_report's mean/sd and clamped to its observed min/max, and
#'   missingness matching the reported null fraction,
#' * an overlapping subject pool across datasets within each consent group
#'   (so `full_join` produces realistic partial overlap), and
#' * a deliberate cross-consent-group type wobble: for enum variables with a
#'   mix of numeric and non-numeric codes (e.g. `{0, 1, T}`), the first
#'   consent group receives only numeric codes while later groups always
#'   include a non-numeric one - reproducing the real-world condition
#'   `bind_rows_with_coercion()` exists for.
#'
#' The project's Subject-ID linkage file (config `linkage` block) is also
#' synthesized, covering every subject in the pool.
#'
#' Values are synthetic: no subject-level dbGaP data is read or reproduced.
#'
#' @param mapping a mapping data.frame (the `data` element of [parse_mapping_csv()])
#' @param config a project configuration list (see [read_project_config()])
#' @param out_dir root directory for the fixture tree (the future
#'   `dbgap_root` param value); created if needed
#' @param exam exam identifier (used only for extraction planning)
#' @param n subjects per consent group (default 60)
#' @param seed RNG seed for reproducibility (RNG state is restored on exit)
#' @param con optional open catalog connection; defaults to [open_catalog_db()]
#' @return a manifest data.frame: `dataset_accession`, `dataset_name`,
#'   `consent_group`, `path`, `n_rows`
#' @export
generate_synthetic_fixtures <- function(mapping, config, out_dir, exam,
                                        n = 60, seed = 20260824, con = NULL) {
  own_con <- is.null(con)
  if (own_con) con <- open_catalog_db()
  if (own_con) on.exit(DBI::dbDisconnect(con), add = TRUE)

  old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit({
    if (is.null(old_seed)) {
      if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    }
  }, add = TRUE)
  set.seed(seed)

  plan <- extraction_plan(mapping, config, exam, rules = NULL)
  if (length(plan$datasets) == 0) {
    stop("generate_synthetic_fixtures: the mapping has no extractable dataset rows", call. = FALSE)
  }

  study <- config$project$study_accession
  suffixes <- vapply(config$consent_groups, `[[`, character(1), "suffix")
  pools <- lapply(seq_along(suffixes), function(g) as.character(seq(g * 100000 + 1, g * 100000 + n)))
  names(pools) <- suffixes

  manifest <- list()
  for (d in plan$datasets) {
    catalog_vars <- fixture_catalog_variables(con, d$accession, d$varnames)
    for (g in seq_along(config$consent_groups)) {
      cg <- config$consent_groups[[g]]
      pool <- pools[[cg$suffix]]
      n_rows <- max(2L, floor(length(pool) * 0.9))
      subjects <- sort(sample(pool, n_rows))

      df <- fixture_dataset_frame(d$varnames, subjects, catalog_vars, numeric_codes_only = (g == 1))
      relpath <- d$relpaths[[cg$suffix]]
      path <- file.path(out_dir, relpath)
      write_fixture_file(df, path, study = study, dataset = d, consent_tag = cg$tag)

      manifest[[length(manifest) + 1]] <- data.frame(
        dataset_accession = d$accession, dataset_name = d$name,
        consent_group = cg$suffix, path = path, n_rows = n_rows,
        stringsAsFactors = FALSE
      )
    }
  }

  if (!is.null(config$linkage)) {
    all_subjects <- sort(unique(unlist(pools)))
    consent_of <- vapply(all_subjects, function(s) {
      which(vapply(pools, function(p) s %in% p, logical(1)))[1]
    }, integer(1))
    linkage_df <- data.frame(
      dbgap = as.character(seq(3000001, length.out = length(all_subjects))),
      subject = all_subjects,
      consent = consent_of,
      stringsAsFactors = FALSE
    )
    names(linkage_df) <- c(config$linkage$dbgap_id_column, config$linkage$subject_id_column, "consent")
    relpath <- linkage_file_relpath(config)
    path <- file.path(out_dir, relpath)
    write_fixture_file(
      linkage_df, path, study = study,
      dataset = list(accession = config$linkage$dataset_accession, name = config$linkage$dataset_name),
      consent_tag = "MULTI"
    )
    manifest[[length(manifest) + 1]] <- data.frame(
      dataset_accession = config$linkage$dataset_accession, dataset_name = config$linkage$dataset_name,
      consent_group = "MULTI", path = path, n_rows = nrow(linkage_df),
      stringsAsFactors = FALSE
    )
  }

  do.call(rbind, manifest)
}

#' Catalog rows + enum tables for one dataset's mapped VARNAMEs
#' @keywords internal
#' @noRd
fixture_catalog_variables <- function(con, dataset_accession, varnames) {
  # the catalog keys datasets by the var_report's dataset_id (pht + version,
  # no participant suffix); mapping CSVs usually carry the suffixed form
  vars <- DBI::dbGetQuery(
    con,
    "SELECT phv_id, var_name, type, reported_type, n, nulls, mean, sd, median, min, max
     FROM variables WHERE dataset_accession IN (?, ?)",
    params = list(dataset_accession, pht_template_token(dataset_accession))
  )
  vars <- vars[vars$var_name %in% varnames, , drop = FALSE]

  enums <- if (nrow(vars) > 0) {
    placeholders <- paste(rep("?", nrow(vars)), collapse = ",")
    DBI::dbGetQuery(
      con,
      sprintf(
        "SELECT phv_id, code, label, count FROM variable_enums
         WHERE consent_group = 'total' AND phv_id IN (%s)",
        placeholders
      ),
      params = as.list(vars$phv_id)
    )
  } else {
    data.frame(phv_id = character(0), code = character(0), label = character(0), count = integer(0))
  }
  list(vars = vars, enums = enums)
}

#' Assemble one consent group's synthetic data frame
#' @keywords internal
#' @noRd
fixture_dataset_frame <- function(varnames, subjects, catalog_vars, numeric_codes_only = FALSE) {
  n_rows <- length(subjects)
  columns <- list()
  for (varname in varnames) {
    if (toupper(varname) == "SUBJECT_ID") {
      columns[[varname]] <- subjects
      next
    }
    idx <- match(varname, catalog_vars$vars$var_name)
    var <- if (!is.na(idx)) catalog_vars$vars[idx, , drop = FALSE] else NULL
    enums <- if (!is.null(var)) {
      catalog_vars$enums[catalog_vars$enums$phv_id == var$phv_id, , drop = FALSE]
    } else {
      NULL
    }
    columns[[varname]] <- synthesize_values(varname, var, enums, n_rows, numeric_codes_only)
  }
  as.data.frame(columns, check.names = FALSE, stringsAsFactors = FALSE)
}

#' Synthesize one column of values from catalog enum codes / summary stats
#' @keywords internal
#' @noRd
synthesize_values <- function(varname, var, enums, n_rows, numeric_codes_only = FALSE) {
  p_missing <- if (!is.null(var) && !is.na(var$nulls) && !is.na(var$n) && (var$n + var$nulls) > 0) {
    var$nulls / (var$n + var$nulls)
  } else {
    0.05
  }

  values <- if (!is.null(enums) && nrow(enums) > 0) {
    codes <- ifelse(is.na(enums$code) | !nzchar(enums$code), enums$label, enums$code)
    weights <- ifelse(is.na(enums$count), 1, pmax(enums$count, 1))
    is_numeric_code <- suppressWarnings(!is.na(as.numeric(codes)))
    if (numeric_codes_only && any(is_numeric_code)) {
      # first consent group gets only numeric codes so read_tsv types the
      # column numeric there while other groups (which force a non-numeric
      # code in) type it character - exercising bind_rows_with_coercion
      keep <- is_numeric_code
      sampled <- sample(codes[keep], n_rows, replace = TRUE, prob = weights[keep])
    } else {
      sampled <- sample(codes, n_rows, replace = TRUE, prob = weights)
      if (any(!is_numeric_code) && !any(sampled %in% codes[!is_numeric_code]) && n_rows > 0) {
        sampled[sample.int(n_rows, 1)] <- codes[!is_numeric_code][1]
      }
    }
    sampled
  } else if (!is.null(var) && (!is.na(var$mean) || !is.na(var$min))) {
    center <- if (!is.na(var$mean)) var$mean else mean(c(var$min, var$max))
    spread <- if (!is.na(var$sd)) {
      var$sd
    } else if (!is.na(var$min) && !is.na(var$max)) {
      (var$max - var$min) / 6
    } else {
      abs(center) / 4 + 1
    }
    x <- stats::rnorm(n_rows, center, spread)
    if (!is.na(var$min)) x <- pmax(x, var$min)
    if (!is.na(var$max)) x <- pmin(x, var$max)
    if (identical(var$reported_type, "integer")) round(x) else round(x, 3)
  } else {
    sprintf("%s_%03d", varname, seq_len(n_rows))
  }

  missing_idx <- stats::runif(n_rows) < p_missing
  values[missing_idx] <- NA
  values
}

#' Write one fixture file: '#' header lines + tab-separated table, gzipped
#' @keywords internal
#' @noRd
write_fixture_file <- function(df, path, study, dataset, consent_tag) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- gzfile(path, open = "wb")
  on.exit(close(con), add = TRUE)

  header <- c(
    sprintf("# Study accession: %s", study),
    sprintf("# Table accession: %s", dataset$accession),
    sprintf("# Consent group: %s", consent_tag),
    "# Citation instructions: synthetic fixture generated by hsgen for testing; contains no subject-level dbGaP data",
    "#"
  )
  body <- vapply(seq_len(nrow(df)), function(i) {
    cells <- vapply(df[i, , drop = FALSE], function(x) {
      x <- x[[1]]
      if (is.na(x)) "" else as.character(x)
    }, character(1))
    paste(cells, collapse = "\t")
  }, character(1))

  writeLines(c(header, paste(colnames(df), collapse = "\t"), body), con)
  invisible(path)
}
