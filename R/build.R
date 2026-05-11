#' Build LASI Parquet files and labels database from Stata/SPSS sources
#'
#' Reads each DTA or SAV file with `haven`, writes one Parquet file per table
#' via `arrow::write_parquet()`, and stores variable/value labels in
#' `labels.duckdb`. Multiple source files for the same table (Metro Cities +
#' States & UTs) are written to temporary Parquets and combined via DuckDB.
#'
#' @param dta_root Path to the LASI data root directory containing
#'   `Lasi_Wave1_Metro_Cities/` and `Lasi_Wave1_States_and_UTs/` subdirectories.
#' @param output_dir Directory where Parquet files and `labels.duckdb` will be
#'   written. Created if it does not exist.
#' @param compression Parquet compression codec. `"zstd"` gives the best ratio;
#'   `"snappy"` is faster to read. Default `"zstd"`.
#'
#' @return Invisibly returns `output_dir`.
#' @export
lasi_build <- function(dta_root, output_dir, compression = "zstd") {
  rlang::check_installed(c("haven", "arrow", "duckdb", "DBI"))

  dta_root <- normalizePath(dta_root, mustWork = TRUE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  all_files <- list.files(
    dta_root,
    pattern = "\\.(dta|DTA|sav|SAV)$",
    recursive = TRUE, full.names = TRUE
  )
  all_files <- all_files[!grepl("pilot", all_files, ignore.case = TRUE)]

  if (length(all_files) == 0) {
    cli::cli_abort("No .dta or .sav files found in {.path {dta_root}} (excluding Pilot).")
  }

  file_map <- .classify_lasi_files(all_files)

  labels_db <- file.path(output_dir, "labels.duckdb")
  if (file.exists(labels_db)) file.remove(labels_db)

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = labels_db)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)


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

  tmp_dir <- tempfile("lasi_build_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  for (tbl in names(file_map)) {
    files <- file_map[[tbl]]
    out_parquet <- file.path(output_dir, paste0(tbl, ".parquet"))
    cli::cli_progress_step("Building {tbl} from {length(files)} file(s)")

    tmp_parquets <- character(0)
    labels_extracted <- FALSE

    for (f in files) {
      source_tag <- .detect_source(f)
      cli::cli_progress_step("  Reading {basename(f)} ({source_tag})")

      df <- tryCatch(
        .read_haven_file(f),
        error = function(e) {
          cli::cli_warn("Skipping {basename(f)}: {e$message}")
          NULL
        }
      )
      if (is.null(df)) next

      if (!labels_extracted) {
        .extract_and_store_labels(con, df, tbl)
        labels_extracted <- TRUE
      }

      names(df) <- tolower(names(df))
      df <- haven::zap_label(haven::zap_labels(df))
      df$source <- source_tag

      tmp_pq <- file.path(tmp_dir, paste0(tbl, "_", source_tag, ".parquet"))
      arrow::write_parquet(df, tmp_pq, compression = compression)
      tmp_parquets <- c(tmp_parquets, tmp_pq)

      rm(df)
    }

    if (length(tmp_parquets) == 0) {
      cli::cli_warn("No data loaded for table {.val {tbl}}, skipping.")
      next
    }

    if (length(tmp_parquets) == 1) {
      file.copy(tmp_parquets, out_parquet, overwrite = TRUE)
    } else {
      glob_pattern <- file.path(tmp_dir, paste0(tbl, "_*.parquet"))
      DBI::dbExecute(con, sprintf(
        "COPY (SELECT * FROM read_parquet('%s', union_by_name=true)) TO '%s' (FORMAT PARQUET, COMPRESSION %s)",
        glob_pattern, out_parquet, toupper(compression)
      ))
    }

    row_count <- DBI::dbGetQuery(con, sprintf(
      "SELECT COUNT(*) AS n FROM read_parquet('%s')", out_parquet
    ))$n
    col_count <- nrow(DBI::dbGetQuery(con, sprintf(
      "DESCRIBE SELECT * FROM read_parquet('%s')", out_parquet
    )))
    cli::cli_progress_step("  Written {tbl}.parquet ({row_count} rows, {col_count} cols)")
    cli::cli_progress_done()

    file.remove(tmp_parquets)
  }

  cli::cli_alert_success("Done. Output in {.path {output_dir}}")
  invisible(output_dir)
}


.classify_lasi_files <- function(files) {
  patterns <- list(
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

  file_map <- list()
  for (tbl in names(patterns)) {
    matched <- files[grepl(patterns[[tbl]], basename(files), ignore.case = TRUE)]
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
  if (grepl("DBS", path, ignore.case = TRUE)) {
    return("all_india")
  }
  if (grepl("LFT|Spirometry", path, ignore.case = TRUE)) {
    return("all_india")
  }
  "unknown"
}


.read_haven_file <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "dta") {
    haven::read_dta(path)
  } else if (ext == "sav") {
    haven::read_sav(path)
  } else {
    cli::cli_abort("Unsupported file format: {.val {ext}}")
  }
}


.extract_and_store_labels <- function(con, df, tbl) {
  lower_names <- tolower(names(df))

  var_labels <- tibble::tibble(
    table_name = tbl,
    variable = lower_names,
    variable_label = vapply(df, function(col) {
      lbl <- attr(col, "label")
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
