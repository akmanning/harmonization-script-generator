#' Parse a dbGaP `*.var_report.xml` file
#'
#' Standard dbGaP variable report format: one `<data_table>` per dataset,
#' with per-`<variable>` observed statistics (n, nulls, sex counts, and
#' either continuous summary stats + examples, or coded-value frequency
#' counts). Entries repeat per consent group (`id` suffixed `.c1`, `.c2`, ...)
#' in addition to the `total` entry; all groups are returned, tagged by
#' `consent_group` (`"total"` for the study-wide entry).
#'
#' @param path path to a `*.var_report.xml` file
#' @return a list with:
#'   * `dataset` - one-row data.frame: `dataset_name`, `dataset_id`, `study_name`,
#'     `study_id`, `participant_set`, `date_created`
#'   * `variables` - one row per (variable, consent_group): `phv_id` (versioned +
#'     participant set, unqualified by consent group), `consent_group`, `var_name`,
#'     `calculated_type`, `reported_type`, `units`, `description`, `n`, `nulls`,
#'     `mean`, `sd`, `median`, `min`, `max`, `male_count`, `female_count`
#'   * `enums` - one row per coded-value observed: `phv_id`, `consent_group`,
#'     `code`, `label`, `count`
#'   * `examples` - one row per example value (continuous variables): `phv_id`,
#'     `consent_group`, `value`, `count`
#' @export
parse_var_report <- function(path) {
  doc <- xml2::read_xml(path)
  root <- xml2::xml_find_first(doc, "/data_table")
  if (is.na(root) || is.na(xml2::xml_attr(root, "dataset_id"))) {
    stop("Not a dbGaP var_report file (no <data_table dataset_id=...> root): ", path, call. = FALSE)
  }

  dataset <- data.frame(
    dataset_name = xml2::xml_attr(root, "name"),
    dataset_id = xml2::xml_attr(root, "dataset_id"),
    study_name = xml2::xml_attr(root, "study_name"),
    study_id = xml2::xml_attr(root, "study_id"),
    participant_set = xml2::xml_attr(root, "participant_set"),
    date_created = xml2::xml_attr(root, "date_created"),
    stringsAsFactors = FALSE
  )

  var_nodes <- xml2::xml_find_all(root, "variable")
  raw_ids <- xml2::xml_attr(var_nodes, "id")
  split_id <- split_consent_id(raw_ids)

  stat_nodes <- purrr::map(var_nodes, ~ xml2::xml_find_first(.x, "total/stats/stat"))

  variables <- data.frame(
    phv_id = split_id$base_id,
    consent_group = split_id$consent_group,
    var_name = xml2::xml_attr(var_nodes, "var_name"),
    calculated_type = xml2::xml_attr(var_nodes, "calculated_type"),
    reported_type = xml2::xml_attr(var_nodes, "reported_type"),
    units = xml2::xml_attr(var_nodes, "units"),
    description = purrr::map_chr(var_nodes, ~ na_if_missing(xml2::xml_find_first(.x, "description"))),
    n = num_attr(stat_nodes, "n"),
    nulls = num_attr(stat_nodes, "nulls"),
    mean = num_attr(stat_nodes, "mean"),
    sd = num_attr(stat_nodes, "sd"),
    median = num_attr(stat_nodes, "median"),
    min = num_attr(stat_nodes, "min"),
    max = num_attr(stat_nodes, "max"),
    male_count = purrr::map_int(var_nodes, ~ int_or_na(xml2::xml_find_first(.x, "total/subject_profile/sex/male"))),
    female_count = purrr::map_int(var_nodes, ~ int_or_na(xml2::xml_find_first(.x, "total/subject_profile/sex/female"))),
    stringsAsFactors = FALSE
  )

  enums <- purrr::pmap_dfr(
    list(var_nodes, split_id$base_id, split_id$consent_group),
    function(node, phv_id, consent_group) {
      enum_nodes <- xml2::xml_find_all(node, "total/stats/enum")
      if (length(enum_nodes) == 0) {
        return(data.frame(
          phv_id = character(0), consent_group = character(0),
          code = character(0), label = character(0), count = integer(0)
        ))
      }
      data.frame(
        phv_id = phv_id,
        consent_group = consent_group,
        code = xml2::xml_attr(enum_nodes, "code"),
        label = xml2::xml_text(enum_nodes),
        count = as.integer(xml2::xml_attr(enum_nodes, "count")),
        stringsAsFactors = FALSE
      )
    }
  )

  examples <- purrr::pmap_dfr(
    list(var_nodes, split_id$base_id, split_id$consent_group),
    function(node, phv_id, consent_group) {
      example_nodes <- xml2::xml_find_all(node, "total/stats/example")
      if (length(example_nodes) == 0) {
        return(data.frame(
          phv_id = character(0), consent_group = character(0),
          value = character(0), count = integer(0)
        ))
      }
      data.frame(
        phv_id = phv_id,
        consent_group = consent_group,
        value = xml2::xml_text(example_nodes),
        count = as.integer(xml2::xml_attr(example_nodes, "count")),
        stringsAsFactors = FALSE
      )
    }
  )

  list(dataset = dataset, variables = variables, enums = enums, examples = examples)
}

#' Split var_report `id` attributes into base id + consent group
#'
#' `id` is `{phv}.{v}.{p}` for the study-wide total, or `{phv}.{v}.{p}.{cN}`
#' for a per-consent-group entry.
#' @keywords internal
#' @noRd
split_consent_id <- function(ids) {
  m <- regmatches(ids, regexec("^(.*)\\.(c\\d+)$", ids))
  base_id <- ids
  consent_group <- rep("total", length(ids))
  for (i in seq_along(ids)) {
    if (length(m[[i]]) == 3) {
      base_id[i] <- m[[i]][2]
      consent_group[i] <- m[[i]][3]
    }
  }
  list(base_id = base_id, consent_group = consent_group)
}

# dbGaP top-codes some summary statistics for de-identification, reporting a
# bound such as ">89" or ">300" in place of a number. The true value is not
# known, so these are stored as NA (deliberately, and without the "NAs
# introduced by coercion" warning). Anything else non-numeric still warns.
num_attr <- function(stat_nodes, name) {
  purrr::map_dbl(stat_nodes, function(n) {
    if (length(n) == 0 || is.na(n)) return(NA_real_)
    v <- xml2::xml_attr(n, name)
    if (is.na(v) || grepl("^\\s*[<>]=?\\s*-?[0-9.]+\\s*$", v)) return(NA_real_)
    as.numeric(v)
  })
}

int_or_na <- function(node) {
  if (length(node) == 0 || is.na(node)) return(NA_integer_)
  txt <- xml2::xml_text(node)
  if (!nzchar(txt)) NA_integer_ else as.integer(txt)
}
