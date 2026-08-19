#' Parse a dbGaP `*.data_dict.xml` file
#'
#' Standard dbGaP data dictionary format: one `<data_table>` per dataset,
#' with per-`<variable>` name/description/type/unit and any coded `<value>`
#' definitions. This is the definitional coding table; `parse_var_report()`
#' supplies the observed frequency counts for the same codes.
#'
#' @param path path to a `*.data_dict.xml` file
#' @return a list with:
#'   * `dataset` - one-row data.frame: `pht_id`, `study_id`, `participant_set`, `date_created`
#'   * `variables` - one row per variable: `phv_id` (versioned, unqualified by
#'     participant set), `var_name`, `description`, `type`, `unit`
#'   * `values` - one row per declared coded value: `phv_id`, `code`, `label`
#' @export
parse_data_dict <- function(path) {
  doc <- xml2::read_xml(path)
  root <- xml2::xml_find_first(doc, "/data_table")
  if (is.na(root) || is.na(xml2::xml_attr(root, "id"))) {
    stop("Not a dbGaP data_dict file (no <data_table id=...> root): ", path, call. = FALSE)
  }

  dataset <- data.frame(
    pht_id = xml2::xml_attr(root, "id"),
    study_id = xml2::xml_attr(root, "study_id"),
    participant_set = xml2::xml_attr(root, "participant_set"),
    date_created = xml2::xml_attr(root, "date_created"),
    stringsAsFactors = FALSE
  )

  var_nodes <- xml2::xml_find_all(root, "variable")
  phv_ids <- xml2::xml_attr(var_nodes, "id")

  variables <- data.frame(
    phv_id = phv_ids,
    var_name = purrr::map_chr(var_nodes, ~ xml2::xml_text(xml2::xml_find_first(.x, "name"))),
    description = purrr::map_chr(var_nodes, ~ na_if_missing(xml2::xml_find_first(.x, "description"))),
    type = purrr::map_chr(var_nodes, ~ na_if_missing(xml2::xml_find_first(.x, "type"))),
    unit = purrr::map_chr(var_nodes, ~ na_if_missing(xml2::xml_find_first(.x, "unit"))),
    stringsAsFactors = FALSE
  )

  values <- purrr::map2_dfr(var_nodes, phv_ids, function(node, phv_id) {
    value_nodes <- xml2::xml_find_all(node, "value")
    if (length(value_nodes) == 0) {
      return(data.frame(phv_id = character(0), code = character(0), label = character(0)))
    }
    data.frame(
      phv_id = phv_id,
      code = xml2::xml_attr(value_nodes, "code"),
      label = xml2::xml_text(value_nodes),
      stringsAsFactors = FALSE
    )
  })

  list(dataset = dataset, variables = variables, values = values)
}

na_if_missing <- function(node) {
  if (length(node) == 0 || is.na(node)) return(NA_character_)
  txt <- xml2::xml_text(node)
  if (!nzchar(txt)) NA_character_ else txt
}
