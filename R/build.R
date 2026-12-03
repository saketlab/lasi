# peak RAM must stay under 8GB

.lasi_parse_bytes <- function(memory_limit) {
  s <- trimws(toupper(memory_limit))
  unit <- sub("^[0-9.]+\\s*", "", s)
  val <- as.numeric(sub("\\s*(B|KB|MB|GB|TB|KIB|MIB|GIB|TIB)$", "", s))
  mult <- c(
    B = 1, KB = 1e3, MB = 1e6, GB = 1e9, TB = 1e12,
    KIB = 2^10, MIB = 2^20, GIB = 2^30, TIB = 2^40
  )[[unit]]
  val * mult
}


# rows x cols x 8 bytes must fit in chunk_bytes
.lasi_rows_per_chunk <- function(n_cols, chunk_size, chunk_bytes) {
  max(1L, min(as.integer(chunk_size), as.integer(chunk_bytes / (max(as.integer(n_cols), 1L) * 8))))
}


# chunk held 3 times (R, Arrow, Parquet row group), plus DuckDB limit and 0.5GB R baseline
.lasi_build_peak_bytes <- function(chunk_bytes, memory_limit) {
  0.5e9 + 3 * chunk_bytes + .lasi_parse_bytes(memory_limit)
}


.lasi_check_build_memory <- function(chunk_bytes, memory_limit, max_memory, call = rlang::caller_env()) {
  peak <- .lasi_build_peak_bytes(chunk_bytes, memory_limit)
  if (peak > .lasi_parse_bytes(max_memory)) {
    cli::cli_abort(c(
      "x" = "The build can use up to {round(peak / 1e9, 1)}GB, exceeding {.arg max_memory} ({max_memory}).",
      "i" = "Decrease {.arg chunk_bytes} or {.arg memory_limit}, or increase {.arg max_memory}."
    ), call = call)
  }
  invisible(peak)
}


#' Build LASI Parquet files and labels database from Stata/SPSS sources
#'
#' Streams each DTA or SAV file in bounded memory chunks using `haven` and
#' writes one compressed Parquet file per table via `arrow::ParquetFileWriter`,
#' keeping peak RAM well under 8GB on a standard laptop. Stores variable and
#' value labels in `labels.duckdb`. When multiple files belong to the same table
#' (Metro Cities + States & UTs), combines them out-of-core in DuckDB using
#' `memory_limit` and `temp_directory`.
#'
#' @param dta_root Path to the LASI data root directory containing
#'   `Lasi_Wave1_Metro_Cities/` and `Lasi_Wave1_States_and_UTs/` subdirectories
#'   (or a flat directory of LASI `.dta`/`.sav` files).
#' @param output_dir Directory where Parquet files and `labels.duckdb` will be
#'   written. Created if it does not exist.
#' @param compression Parquet compression codec: `"zstd"` (default, smallest)
#'   or `"snappy"` (faster reads).
#' @param chunk_size Maximum number of rows per chunk. Automatically reduced on
#'   wide tables to stay inside `chunk_bytes`. Default `50000L`.
#' @param chunk_bytes Cell budget per chunk (`rows * cols * 8`) and Parquet row
#'   group size. Default `1e9` (1GB).
#' @param memory_limit DuckDB memory cap during multi-file Parquet combination.
#'   Default `"512MB"`.
#' @param max_memory Upper bound on estimated build peak RAM (`0.5GB +
#'   3 * chunk_bytes + memory_limit`). Default `"6GB"`, under 8GB RAM. Aborts before reading any data if exceeded.
#' @param temp_directory Spill directory for DuckDB during multi-file union.
#' @param threads Number of DuckDB worker threads during build. Default `2L`.
#' @param tables Optional character vector of table names to build (default
#'   `NULL` builds all discovered tables).
#' @param skip_errors If `TRUE`, warn and skip unreadable files/tables instead
#'   of aborting. Default `FALSE`.
#'
#' @return Invisibly returns `output_dir`.
#' @export
lasi_build <- function(dta_root,
                       output_dir,
                       compression = "zstd",
                       chunk_size = 50000L,
                       chunk_bytes = 1e9,
                       memory_limit = "512MB",
                       max_memory = "6GB",
                       temp_directory = file.path(tempdir(), "lasi-build-duckdb"),
                       threads = 2L,
                       tables = NULL,
                       skip_errors = FALSE) {
  rlang::check_installed(c("haven", "arrow", "duckdb", "DBI"))

  if (!is.numeric(chunk_size) || length(chunk_size) != 1L || is.na(chunk_size) ||
    !is.finite(chunk_size) || chunk_size < 1 || chunk_size != floor(chunk_size)) {
    cli::cli_abort("{.arg chunk_size} must be a positive whole number.")
  }
  chunk_size <- as.integer(chunk_size)
  threads <- .lasi_check_threads(threads)
  if (!is.numeric(chunk_bytes) || length(chunk_bytes) != 1L || is.na(chunk_bytes) ||
    !is.finite(chunk_bytes) || chunk_bytes < 1e6) {
    cli::cli_abort("{.arg chunk_bytes} must be a finite number at least {.val {1e6}}.")
  }
  compression <- match.arg(tolower(compression), c("zstd", "snappy"))
  .lasi_check_memory_limit(memory_limit, arg = "memory_limit")
  .lasi_check_memory_limit(max_memory, arg = "max_memory")
  .lasi_check_build_memory(chunk_bytes, memory_limit, max_memory)

  dta_root <- normalizePath(dta_root, mustWork = TRUE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(temp_directory, recursive = TRUE, showWarnings = FALSE)

  all_files <- .lasi_list_raw_files(dta_root)

  if (length(all_files) == 0) {
    cli::cli_abort("No .dta or .sav files found in {.path {dta_root}} (excluding Pilot).")
  }

  file_map <- .classify_lasi_files(all_files)
  if (!is.null(tables)) {
    unknown <- setdiff(tables, names(.LASI_FILE_PATTERNS))
    if (length(unknown) > 0) {
      cli::cli_abort(c(
        "x" = "Unknown table{?s}: {.val {unknown}}.",
        "i" = "Known LASI tables: {.val {names(.LASI_FILE_PATTERNS)}}."
      ))
    }
    file_map <- file_map[intersect(tables, names(file_map))]
    missing_req <- setdiff(tables, names(file_map))
    if (length(missing_req) > 0 && !isTRUE(skip_errors)) {
      cli::cli_abort("Requested table{?s} not found under {.path {dta_root}}: {.val {missing_req}}.")
    }
    if (length(missing_req) > 0) {
      cli::cli_warn("Skipped missing table{?s}: {.val {missing_req}}.")
    }
  }

  labels_db <- file.path(output_dir, "labels.duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = labels_db)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  .lasi_duckdb_settings(con, memory_limit, normalizePath(temp_directory), threads)

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_variable_labels (
      table_name     VARCHAR,
      variable       VARCHAR,
      variable_label VARCHAR
    )
  ")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_value_labels (
      table_name VARCHAR,
      variable   VARCHAR,
      value      DOUBLE,
      label      VARCHAR
    )
  ")
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS meta_build_manifest (
      table_name    VARCHAR,
      status        VARCHAR,
      rows          BIGINT,
      cols          INTEGER,
      parquet_mtime DOUBLE,
      built_at      VARCHAR
    )
  ")

  tmp_dir <- tempfile("lasi_build_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  for (tbl in names(file_map)) {
    files <- file_map[[tbl]]
    out_parquet <- file.path(output_dir, paste0(tbl, ".parquet"))
    cli::cli_progress_step("Building {tbl} from {length(files)} file(s)")

    tmp_parquets <- character(0)
    first_meta <- NULL

    for (idx in seq_along(files)) {
      f <- files[[idx]]
      source_tag <- .detect_source(f)
      cli::cli_progress_step("  Streaming {basename(f)} ({source_tag})")

      res <- tryCatch(
        {
          meta <- .read_haven_chunk(f, skip = 0L, n_max = 0L)
          n_cols <- length(meta)
          rows_per_chunk <- .lasi_rows_per_chunk(n_cols, chunk_size, chunk_bytes)
          tmp_pq <- file.path(tmp_dir, sprintf("%s_%02d_%s.parquet", tbl, idx, source_tag))
          .stream_haven_to_parquet(f, tmp_pq, source_tag, rows_per_chunk, compression)
          if (is.null(first_meta)) first_meta <- meta
          tmp_pq
        },
        error = function(e) {
          if (isTRUE(skip_errors)) {
            cli::cli_warn("Skipping {basename(f)}: {e$message}")
            return(NULL)
          }
          cli::cli_abort("Failed building {.val {tbl}} from {.file {basename(f)}}: {e$message}", parent = e)
        }
      )
      if (!is.null(res)) tmp_parquets <- c(tmp_parquets, res)
    }

    if (length(tmp_parquets) == 0) {
      cli::cli_warn("No data loaded for table {.val {tbl}}, skipping.")
      next
    }

    staged <- sprintf("%s.tmp.%d", out_parquet, Sys.getpid())
    if (file.exists(staged)) unlink(staged)
    if (length(tmp_parquets) == 1L) {
      if (!file.rename(tmp_parquets[[1L]], staged)) file.copy(tmp_parquets[[1L]], staged, overwrite = TRUE)
    } else {
      pq_list <- paste(sprintf("'%s'", .sql_str(tmp_parquets)), collapse = ", ")
      DBI::dbExecute(con, sprintf(
        "COPY (SELECT * FROM read_parquet([%s], union_by_name=true)) TO '%s' (FORMAT PARQUET, COMPRESSION %s)",
        pq_list, .sql_str(staged), toupper(compression)
      ))
    }

    # verify before swap; a bad build must not clobber good labels
    staged_esc <- .sql_str(staged)
    row_count <- as.numeric(DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s')", staged_esc))$n[[1L]])
    col_count <- as.integer(nrow(DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", staged_esc))))

    if (!file.rename(staged, out_parquet)) {
      file.copy(staged, out_parquet, overwrite = TRUE)
      unlink(staged)
    }

    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, "DELETE FROM meta_variable_labels WHERE table_name = ?", params = list(tbl))
      DBI::dbExecute(con, "DELETE FROM meta_value_labels WHERE table_name = ?", params = list(tbl))
      DBI::dbExecute(con, "DELETE FROM meta_build_manifest WHERE table_name = ?", params = list(tbl))
      if (!is.null(first_meta)) .extract_and_store_labels(con, first_meta, tbl)
      DBI::dbAppendTable(con, "meta_build_manifest", data.frame(
        table_name = tbl,
        status = "committed",
        rows = row_count,
        cols = col_count,
        parquet_mtime = as.numeric(file.info(out_parquet)$mtime),
        built_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        stringsAsFactors = FALSE
      ))
    })

    cli::cli_progress_step("  Written {tbl}.parquet ({row_count} rows, {col_count} cols)")
    cli::cli_progress_done()

    unlink(tmp_parquets)
    invisible(gc(verbose = FALSE))
  }

  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_var_labels ON meta_variable_labels(variable, table_name)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_val_labels ON meta_value_labels(variable, table_name)")

  cli::cli_alert_success("Done. Output in {.path {output_dir}}")
  invisible(output_dir)
}


.LASI_FILE_PATTERNS <- list(
  hh_roster = "^1_LASI_W1_HH_roster",
  household = "^2_LASI_W1_Household",
  individual = "^3_LASI_W1_Individual",
  biomarker = "^4_LASI_W1_Biomarker",
  cv_memberfile = "^5_LASI_W1_CV_memberfile",
  cv_deathmemberfile = "^6_LASI_W1_CV_deathmemberfile",
  community = "(Community_data|Metrocity_Community)",
  dbs = "LASI_Wave1_DBS",
  spirometry = "LASI_Wave1_LFT|Spirometry"
)


.classify_lasi_files <- function(files) {
  file_map <- list()
  for (tbl in names(.LASI_FILE_PATTERNS)) {
    matched <- files[grepl(.LASI_FILE_PATTERNS[[tbl]], basename(files), ignore.case = TRUE)]
    if (length(matched) > 0) {
      file_map[[tbl]] <- matched
    }
  }

  classified <- unlist(file_map, use.names = FALSE)
  unclassified <- setdiff(files, classified)
  if (length(unclassified) > 0) {
    cli::cli_warn("Unclassified files (skipped): {.path {basename(unclassified)}}")
  }

  file_map
}


.detect_source <- function(path) {
  if (grepl("metro|Metro", path)) {
    return("metro_cities")
  }
  if (grepl("States_and_UTs|states_and_uts", path, ignore.case = TRUE)) {
    return("states_uts")
  }
  if (grepl("DBS|LFT|Spirometry", path, ignore.case = TRUE)) {
    return("all_india")
  }
  "unknown"
}


.read_haven_chunk <- function(path, skip = 0L, n_max = Inf) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "dta") {
    haven::read_dta(path, skip = skip, n_max = n_max)
  } else if (ext == "sav") {
    haven::read_sav(path, skip = skip, n_max = n_max)
  } else {
    cli::cli_abort("Unsupported file format: {.val {ext}}")
  }
}


.stream_haven_to_parquet <- function(path, out_pq, source_tag, rows_per_chunk, compression) {
  writer <- NULL
  sink <- NULL
  on.exit(
    {
      if (!is.null(writer)) try(writer$Close(), silent = TRUE)
      if (!is.null(sink)) try(sink$close(), silent = TRUE)
    },
    add = TRUE
  )

  offset <- 0L
  repeat {
    chunk <- .read_haven_chunk(path, skip = offset, n_max = rows_per_chunk)
    n <- nrow(chunk)
    names(chunk) <- tolower(names(chunk))
    chunk <- haven::zap_label(haven::zap_labels(chunk))
    chunk$source <- rep(source_tag, n)

    tab <- arrow::as_arrow_table(chunk)
    rm(chunk)
    if (is.null(writer)) {
      sink <- arrow::FileOutputStream$create(out_pq)
      writer <- arrow::ParquetFileWriter$create(
        tab$schema,
        sink,
        properties = arrow::ParquetWriterProperties$create(
          names(tab),
          compression = compression
        )
      )
    }
    if (n > 0L) {
      writer$WriteTable(tab, chunk_size = rows_per_chunk)
    }
    rm(tab)
    invisible(gc(verbose = FALSE))
    offset <- offset + n
    if (n < rows_per_chunk) break
  }

  writer$Close()
  writer <- NULL
  sink$close()
  sink <- NULL
  invisible(offset)
}


.extract_and_store_labels <- function(con, df, tbl) {
  lower_names <- tolower(names(df))

  var_labels <- tibble::tibble(
    table_name = tbl,
    variable = lower_names,
    variable_label = vapply(df, function(col) {
      lbl <- attr(col, "label", exact = TRUE)
      if (is.null(lbl)) "" else as.character(lbl)
    }, character(1))
  )
  DBI::dbAppendTable(con, "meta_variable_labels", var_labels)

  val_rows <- dplyr::bind_rows(lapply(seq_along(df), function(i) {
    lbls <- attr(df[[i]], "labels")
    if (is.null(lbls) || length(lbls) == 0) {
      return(NULL)
    }
    tibble::tibble(
      table_name = tbl,
      variable   = lower_names[[i]],
      value      = as.double(lbls),
      label      = names(lbls)
    )
  }))
  if (nrow(val_rows) > 0) {
    DBI::dbAppendTable(con, "meta_value_labels", val_rows)
  }
}
