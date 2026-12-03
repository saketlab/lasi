.lasi_check_memory_limit <- function(memory_limit, arg = "memory_limit", call = rlang::caller_env()) {
  if (is.null(memory_limit)) {
    return(invisible(NULL))
  }
  if (!is.character(memory_limit) || length(memory_limit) != 1L || is.na(memory_limit) ||
    !grepl("^[0-9]+(\\.[0-9]+)?\\s*(B|KB|MB|GB|TB|KiB|MiB|GiB|TiB)$", memory_limit, ignore.case = TRUE)) {
    cli::cli_abort(
      "{.arg {arg}} must be a DuckDB size string such as {.val 1GB} or {.val 512MB}.",
      call = call
    )
  }
  invisible(memory_limit)
}


.lasi_check_threads <- function(threads, call = rlang::caller_env()) {
  if (is.null(threads)) {
    return(invisible(NULL))
  }
  if (!is.numeric(threads) || length(threads) != 1L || is.na(threads) || threads < 1 || threads != floor(threads)) {
    cli::cli_abort("{.arg threads} must be a positive whole number.", call = call)
  }
  invisible(as.integer(threads))
}


#' Connect to the LASI data directory
#'
#' Opens a DuckDB in-memory connection and registers each Parquet file as a
#' view, then attaches `labels.duckdb` as a read-only schema named `labels`.
#' Configures `memory_limit`, spill-to-disk `temp_directory`, and `threads` so
#' queries stay memory-safe on a standard laptop.
#'
#' @param data_dir Directory containing `*.parquet` files and `labels.duckdb`.
#'   Can be set globally via `options(lasi.data_dir = "...")`.
#' @param memory_limit Optional DuckDB memory cap, e.g. `"1GB"` or `"4GB"`.
#'   Default `getOption("lasi.memory_limit", "1GB")`.
#' @param temp_directory Optional directory for DuckDB temporary spill files.
#'   Default `NULL` uses a per-connection folder inside `tempdir()`.
#' @param threads Number of DuckDB worker threads. Default
#'   `getOption("lasi.threads", 4L)`.
#' @param read_only Reserved for compatibility; `labels.duckdb` is always
#'   attached read-only. Default `FALSE`.
#' @param sample Which sample subset to expose when Parquet tables contain both
#'   the national `States_and_UTs` release and the overlapping `4_Mega_Cities`
#'   supplement (Delhi, Kolkata, Mumbai, Chennai): `"states_uts"` (default,
#'   excludes duplicate `metro_cities` rows so all 73,396 unique India
#'   respondents are queried without double-counting or join fan-out),
#'   `"metro_cities"` (only the 4 mega-cities supplement), or `"all"`
#'   (unfiltered). Tables without a `source` column or with only one source are
#'   always exposed in full.
#' @return A `DBIConnection` object. Pass to all other `lasi_*` functions.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- lasi_connect("~/data/lasi")
#' lasi_table(con, "individual")
#' lasi_disconnect(con)
#' }
lasi_connect <- function(data_dir = getOption("lasi.data_dir"),
                         memory_limit = getOption("lasi.memory_limit", "1GB"),
                         temp_directory = NULL,
                         threads = getOption("lasi.threads", 4L),
                         read_only = FALSE,
                         sample = c("states_uts", "all", "metro_cities")) {
  sample <- match.arg(sample)
  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Pass {.arg data_dir} or set {.code options(lasi.data_dir = '/path/to/lasi')}."
    ))
  }
  .lasi_check_memory_limit(memory_limit)
  threads <- .lasi_check_threads(threads)
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  parquet_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (length(parquet_files) == 0) {
    cli::cli_abort("No .parquet files found in {.path {data_dir}}. Run {.fn lasi_build} first.")
  }

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  ok <- FALSE
  spill_dir <- if (is.null(temp_directory)) {
    d <- tempfile("lasi_spill_")
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    d
  } else {
    dir.create(temp_directory, recursive = TRUE, showWarnings = FALSE)
    normalizePath(temp_directory, mustWork = TRUE)
  }
  on.exit(
    {
      if (!ok) {
        if (.lasi_con_valid(con)) {
          DBI::dbDisconnect(con, shutdown = TRUE)
        }
        if (is.null(temp_directory) && dir.exists(spill_dir)) unlink(spill_dir, recursive = TRUE)
      }
    },
    add = TRUE
  )

  .lasi_duckdb_settings(con, memory_limit, spill_dir, threads)
  tryCatch(DBI::dbExecute(con, "SET parquet_metadata_cache = true"), error = function(e) NULL)
  tryCatch(DBI::dbExecute(con, "SET disabled_optimizers = 'join_order'"), error = function(e) NULL)

  tbl_names <- tools::file_path_sans_ext(basename(parquet_files))
  for (i in seq_along(parquet_files)) {
    pq_esc <- .sql_str(parquet_files[[i]])
    where_clause <- ""
    if (!identical(sample, "all")) {
      cols <- tryCatch(
        DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", pq_esc))$column_name,
        error = function(e) character()
      )
      if ("source" %in% cols) {
        srcs <- tryCatch(
          DBI::dbGetQuery(con, sprintf("SELECT DISTINCT source FROM read_parquet('%s')", pq_esc))$source,
          error = function(e) character()
        )
        has_metro <- "metro_cities" %in% srcs
        has_other <- any(is.na(srcs) | srcs != "metro_cities")
        if (identical(sample, "states_uts") && has_metro && has_other) {
          where_clause <- " WHERE source IS NULL OR source != 'metro_cities'"
        } else if (identical(sample, "metro_cities") && has_metro) {
          where_clause <- " WHERE source = 'metro_cities'"
        }
      }
    }
    DBI::dbExecute(con, sprintf(
      "CREATE VIEW %s AS SELECT * FROM read_parquet('%s')%s",
      DBI::dbQuoteIdentifier(con, tbl_names[[i]]),
      pq_esc,
      where_clause
    ))
  }

  labels_db <- file.path(data_dir, "labels.duckdb")
  labels_ok <- FALSE
  if (file.exists(labels_db)) {
    labels_ok <- tryCatch(
      {
        DBI::dbExecute(con, sprintf("ATTACH '%s' AS labels (READ_ONLY)", .sql_str(labels_db)))
        TRUE
      },
      error = function(e) {
        cli::cli_warn(
          "Could not attach labels.duckdb. Label functions will not work. {conditionMessage(e)}"
        )
        FALSE
      }
    )
  } else {
    cli::cli_warn("No {.file labels.duckdb} found in {.path {data_dir}}. Label functions will not work.")
  }

  .register_views(con)

  attr(con, "lasi_data_dir") <- data_dir
  attr(con, "lasi_labels") <- labels_ok
  attr(con, "lasi_parquet") <- stats::setNames(parquet_files, tbl_names)
  attr(con, "lasi_sample") <- sample
  attr(con, "lasi_spill_dir") <- if (is.null(temp_directory)) spill_dir else NULL
  ok <- TRUE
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
  spill <- attr(con, "lasi_spill_dir")
  if (inherits(con, "DBIConnection") && .lasi_con_valid(con)) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  }
  if (!is.null(spill) && dir.exists(spill)) unlink(spill, recursive = TRUE)
  invisible(NULL)
}
