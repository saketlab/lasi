.lasi_partition_tbls <- function(con) {
  .lasi_check_con(con)
  all_tbls <- DBI::dbListTables(con)
  raw <- all_tbls[!grepl("^meta_|^labels\\.", all_tbls)]
  list(
    raw   = raw[!raw %in% LASI_VIEW_NAMES],
    views = intersect(all_tbls, LASI_VIEW_NAMES)
  )
}


.lasi_tbl <- function(con, table) {
  dplyr::tbl(con, dbplyr::sql(sprintf(
    "SELECT * FROM %s",
    DBI::dbQuoteIdentifier(con, table)
  )))
}


.lasi_fields <- function(con, table) {
  tryCatch(
    DBI::dbGetQuery(con, sprintf(
      "DESCRIBE %s",
      DBI::dbQuoteIdentifier(con, table)
    ))$column_name,
    error = function(e) colnames(.lasi_tbl(con, table))
  )
}


#' Get a lazy tbl for a table or pre-joined view
#'
#' Accepts raw data tables (`"individual"`, `"biomarker"`, ...) and pre-joined
#' views (`"individual_biomarker"`, `"individual_household"`, ...).
#'
#' @param con Connection from [lasi_connect()].
#' @param table Table or view name.
#'
#' @return Lazy `tbl_dbi`.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- lasi_connect("~/data/lasi")
#' ind <- lasi_table(con, "individual")
#' ib <- lasi_table(con, "individual_biomarker")
#' ib |>
#'   dplyr::select(hhid, dm005, bm067, bm071) |>
#'   dplyr::collect()
#' }
lasi_table <- function(con, table) {
  if (!is.character(table) || length(table) != 1L || is.na(table) || !nzchar(table)) {
    cli::cli_abort("{.arg table} must be a single non-empty string.")
  }
  tbls <- .lasi_partition_tbls(con)
  if (!table %in% c(tbls$raw, tbls$views)) {
    cli::cli_abort(c(
      "x" = "Table/view {.val {table}} not found.",
      "i" = "Data tables: {.val {tbls$raw}}",
      "i" = "Pre-joined views: {.val {tbls$views}}"
    ))
  }
  .lasi_tbl(con, table)
}


#' List raw data tables
#'
#' One table per Parquet file. For pre-joined views see [lasi_views()].
#'
#' @param con Connection from [lasi_connect()].
#' @return Character vector of table names.
#' @export
lasi_tables <- function(con) .lasi_partition_tbls(con)$raw


#' List pre-joined views
#'
#' SQL views registered at connect time. Each joins two LASI tables; no data
#' is copied. Returns `character(0)` if a source table was missing at connect.
#'
#' @param con Connection from [lasi_connect()].
#' @return Character vector of view names.
#' @export
#'
#' @examples
#' \dontrun{
#' lasi_views(con)
#' }
lasi_views <- function(con) .lasi_partition_tbls(con)$views
