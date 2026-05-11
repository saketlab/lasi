#' Connect to the LASI data directory
#'
#' Opens a DuckDB in-memory connection and registers each Parquet file as a
#' view, then attaches `labels.duckdb` as a read-only schema named `labels`.
#'
#' @param data_dir Directory containing `*.parquet` files and `labels.duckdb`.
#'   Can be set globally via `options(lasi.data_dir = "...")`.
#' @return A `DBIConnection` object. Pass to all other `lasi_*` functions.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- lasi_connect("~/data/lasi")
#' lasi_table(con, "individual")
#' lasi_disconnect(con)
#' }
lasi_connect <- function(data_dir = getOption("lasi.data_dir")) {
  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Set it with {.code options(lasi.data_dir = '/path/to/lasi')}"
    ))
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  parquet_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (length(parquet_files) == 0) {
    cli::cli_abort("No .parquet files found in {.path {data_dir}}. Run {.fn lasi_build} first.")
  }

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")

  tbl_names <- character(length(parquet_files))
  for (i in seq_along(parquet_files)) {
    tbl_names[[i]] <- tools::file_path_sans_ext(basename(parquet_files[[i]]))
    DBI::dbExecute(con, sprintf(
      "CREATE VIEW %s AS SELECT * FROM read_parquet('%s')",
      DBI::dbQuoteIdentifier(con, tbl_names[[i]]), parquet_files[[i]]
    ))
  }

  labels_db <- file.path(data_dir, "labels.duckdb")
  tryCatch(
    DBI::dbExecute(con, sprintf("ATTACH '%s' AS labels (READ_ONLY)", labels_db)),
    error = function(e) {
      cli::cli_warn(
        "Could not attach labels.duckdb. Label functions will not work. {conditionMessage(e)}"
      )
    }
  )

  .register_views(con)

  attr(con, "lasi_data_dir") <- data_dir
  cli::cli_alert_success(
    "Connected. {length(parquet_files)} table(s): {paste(tbl_names, collapse = ', ')}"
  )
  con
}


#' Disconnect from LASI
#'
#' @param con Connection returned by [lasi_connect()].
#' @return Invisibly `NULL`.
#' @export
lasi_disconnect <- function(con) {
  DBI::dbDisconnect(con, shutdown = TRUE)
  invisible(NULL)
}
