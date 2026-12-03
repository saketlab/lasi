#' lasi: Query LASI Wave 1 microdata with DuckDB and Parquet
#'
#' @description
#' Gives a fast, memory-safe interface to LASI (Longitudinal Ageing Study in
#' India) Wave 1 (2017-18) unit-level microdata. Downloads approved microdata
#' archives and public IIPS fact sheets/questionnaires, builds Parquet and
#' DuckDB backends, discovers variables, decodes labels, configures complex
#' survey designs, and reproduces LASI Wave 1 India Fact Sheet indicators.
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  "table_name", "variable", "variable_label", "topic",
  "indicator", "name", "label", "group", "value", "n",
  "stateid_label", "dm005", "residence", "wt"
))
