.var_filter <- function(variable, table) {
  where <- "variable = ?"
  params <- list(tolower(variable))
  if (!is.null(table)) {
    where <- paste0(where, " AND table_name = ?")
    params <- c(params, list(table))
  }
  list(where = where, params = params)
}


.lasi_check_label_table <- function(con, table, call = rlang::caller_env()) {
  known <- DBI::dbGetQuery(con, "SELECT DISTINCT table_name FROM labels.meta_variable_labels ORDER BY 1")$table_name
  if (!table %in% known) {
    cli::cli_abort("Unknown table {.val {table}}. Choose {.or {.val {known}}}.", call = call)
  }
  invisible(table)
}


#' Look up the label for a variable
#'
#' @param con Connection from [lasi_connect()].
#' @param variable Variable name (case-insensitive), e.g. `"dm005"`.
#' @param table Optional table name to disambiguate variables that appear in
#'   multiple tables. If `NULL` returns all matches.
#'
#' @return A tibble with columns `table_name`, `variable`, `variable_label`.
#' @export
#'
#' @examples
#' \dontrun{
#' lasi_var_label(con, "dm005")
#' lasi_var_label(con, "dm005", table = "individual")
#' }
lasi_var_label <- function(con, variable, table = NULL) {
  f <- .var_filter(variable, table)
  q <- paste(
    "SELECT table_name, variable, variable_label",
    "FROM labels.meta_variable_labels WHERE", f$where
  )
  tibble::as_tibble(DBI::dbGetQuery(con, q, params = f$params))
}


#' Look up value labels for a variable
#'
#' @param con Connection from [lasi_connect()].
#' @param variable Variable name (case-insensitive).
#' @param table Optional table name filter.
#' @param as_vector If `TRUE`, returns a named character vector. Useful for
#'   quick lookups.
#'
#' @return A tibble with columns `value` and `label`, or a named character
#'   vector if `as_vector = TRUE`.
#' @export
#'
#' @examples
#' \dontrun{
#' lasi_val_labels(con, "residence") # tibble
#' lasi_val_labels(con, "residence", as_vector = TRUE) # named vector
#' }
lasi_val_labels <- function(con, variable, table = NULL, as_vector = FALSE) {
  f <- .var_filter(variable, table)
  q <- paste(
    "SELECT DISTINCT value, label FROM labels.meta_value_labels WHERE",
    f$where, "ORDER BY value"
  )
  res <- DBI::dbGetQuery(con, q, params = f$params)
  if (as_vector) {
    return(stats::setNames(res$label, as.character(res$value)))
  }
  tibble::as_tibble(res)
}


#' Decode a numeric variable to its value labels
#'
#' Adds a character column next to a coded numeric column. Works on both
#' in-memory data frames and lazy `tbl_dbi` objects. When the input is lazy
#' the decoding is performed as a DuckDB LEFT JOIN (no `collect()` needed).
#'
#' @param df A collected data frame **or** a lazy `tbl_dbi` from DuckDB.
#' @param con Connection from [lasi_connect()].
#' @param variable Unquoted column name to decode.
#' @param table Table name used to look up the correct value labels.
#' @param suffix Suffix appended to the new column name. Default `"_label"`.
#' @param overwrite If `TRUE`, replace an existing `<variable><suffix>` column.
#'   Default `FALSE`.
#'
#' @return `df` with an additional `<variable>_label` column. If `df` was lazy,
#'   the result is still lazy.
#' @export
#'
#' @examples
#' \dontrun{
#' ind_small <- lasi_table(con, "individual") |>
#'   dplyr::select(hhid, residence) |>
#'   dplyr::collect()
#' lasi_decode(ind_small, con, residence, table = "individual")
#' }
lasi_decode <- function(df, con, variable, table, suffix = "_label", overwrite = FALSE) {
  var_str <- rlang::as_name(rlang::enquo(variable))
  cols <- colnames(df)
  if (!var_str %in% cols) {
    cli::cli_abort("Column {.code {var_str}} not found in {.arg df}.")
  }
  new_col <- paste0(var_str, suffix)
  if (new_col %in% cols) {
    if (!isTRUE(overwrite)) {
      cli::cli_abort("Column {.code {new_col}} already exists. Set {.code overwrite = TRUE} to replace it.")
    }
    df <- dplyr::select(df, -dplyr::all_of(new_col))
  }

  if (inherits(df, "tbl_lazy")) {
    return(.decode_lazy(df, con, var_str, table, new_col))
  }

  lbl_vec <- lasi_val_labels(con, var_str, table = table, as_vector = TRUE)
  df[[new_col]] <- unname(lbl_vec[as.character(df[[var_str]])])
  df
}


.decode_lazy <- function(lazy_tbl, con, var_str, table, new_col) {
  labels_tbl <- dplyr::tbl(con, dbplyr::sql("SELECT * FROM labels.meta_value_labels")) |>
    dplyr::filter(.data$variable == !!var_str, .data$table_name == !!table) |>
    dplyr::select("value", "label") |>
    dplyr::distinct()

  join_key <- paste0(".decode_key_", var_str)
  labels_tbl <- dplyr::mutate(labels_tbl, !!join_key := .data$value) |>
    dplyr::select(dplyr::all_of(join_key), !!new_col := "label")

  lazy_tbl <- dplyr::mutate(
    lazy_tbl,
    !!join_key := dbplyr::sql(paste0("CAST(", DBI::dbQuoteIdentifier(con, var_str), " AS DOUBLE)"))
  )

  result <- dplyr::left_join(lazy_tbl, labels_tbl, by = join_key)
  dplyr::select(result, -dplyr::all_of(join_key))
}


#' Search variable labels by keyword
#'
#' @param con Connection from [lasi_connect()].
#' @param pattern Case-insensitive string to search in variable labels.
#' @param table Optional table name filter.
#'
#' @return A tibble of matching variables.
#' @export
#'
#' @examples
#' \dontrun{
#' lasi_search_vars(con, "diabetes")
#' lasi_search_vars(con, "weight", table = "biomarker")
#' }
lasi_search_vars <- function(con, pattern, table = NULL) {
  like_pat <- paste0("%", pattern, "%")
  where <- "(variable_label ILIKE ? OR variable ILIKE ?)"
  params <- list(like_pat, like_pat)
  order <- "table_name, variable"

  if (!is.null(table)) {
    where <- paste0("table_name = ? AND ", where)
    params <- c(list(table), params)
    order <- "variable"
  }

  q <- sprintf(
    "SELECT table_name, variable, variable_label
     FROM labels.meta_variable_labels
     WHERE %s ORDER BY %s",
    where, order
  )
  tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))
}
