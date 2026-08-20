#' Read a harmonization definition from YAML
#'
#' @param path path to a `.yaml` definition file (SPEC section 2.3)
#' @param validate if `TRUE` (default), calls [assert_valid_definition()] before returning
#' @return the definition as a nested list
#' @export
read_definition <- function(path, validate = TRUE) {
  def <- yaml::read_yaml(path)
  if (validate) assert_valid_definition(def)
  def
}

#' Write a harmonization definition to YAML
#'
#' Variable and blanking-rule order is preserved exactly as given in `def`
#' (list order in R == key/item order in the emitted YAML), since variable
#' order is the output column order (SPEC section 2.3).
#'
#' @param def a harmonization definition list
#' @param path destination `.yaml` file path
#' @param validate if `TRUE` (default), calls [assert_valid_definition()] before writing
#' @return `path`, invisibly
#' @export
write_definition <- function(def, path, validate = TRUE) {
  if (validate) assert_valid_definition(def)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(def, path)
  invisible(path)
}
