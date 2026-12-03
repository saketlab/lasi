.LASI_DOCUMENT_URLS <- tibble::tibble(
  doc = c(
    "factsheet_india",
    "factsheet_states",
    "executive_summary",
    "report",
    "biomarker_report",
    "household_questionnaire",
    "individual_questionnaire",
    "community_questionnaire"
  ),
  category = c(
    "factsheet", "factsheet", "reference", "reference", "reference",
    "questionnaire", "questionnaire", "questionnaire"
  ),
  filename = c(
    "LASI_W1_Factsheet_INDIA.pdf",
    "LASI_W1_Factsheet_States_UTs.pdf",
    "LASI_W1_Executive_Summary.pdf",
    "LASI_W1_India_Report_2020.pdf",
    "LASI_W1_DBS_Biomarker_Report.pdf",
    "LASI_W1_HH_Questionnaire.pdf",
    "LASI_W1_Individual_Questionnaire.pdf",
    "LASI_W1_Community_Questionnaire.pdf"
  ),
  description = c(
    "LASI Wave 1 (2017-18) India National Fact Sheet (192 key indicators)",
    "LASI Wave 1 (2017-18) States and Union Territories Fact Sheets",
    "LASI Wave 1 India Executive Summary",
    "LASI Wave 1 India Report (2020, full national report)",
    "LASI Wave 1 Report on Biomarkers Based on Dried Blood Spot (DBS) Assays",
    "LASI Wave 1 Household Questionnaire",
    "LASI Wave 1 Individual Questionnaire",
    "LASI Wave 1 Community Questionnaire"
  ),
  url = c(
    "https://www.iipsindia.ac.in/sites/default/files/other_files/LASI_W1_Factsheet_INDIA.pdf",
    "https://www.iipsindia.ac.in/sites/default/files/other_files/LASI_W1_Factsheet-1_1.pdf",
    "https://www.iipsindia.ac.in/sites/default/files/LASI_India_Executive_Summary.pdf",
    "https://www.iipsindia.ac.in/sites/default/files/LASI_India_Report_2020_compressed.pdf",
    "https://www.iipsindia.ac.in/sites/default/files/LASI_Wave_1_Report_on_Biomarkers_Based_on_DBS_Assays_IIPS.pdf",
    "https://www.iipsindia.ac.in/sites/default/files/LASI_W1_HH_Questionnaire.pdf",
    "https://www.iipsindia.ac.in/sites/default/files/LASI_W1_Individual_Questionnaire.pdf",
    "https://www.iipsindia.ac.in/sites/default/files/LASI_W1_Community_Questionnaire.pdf"
  ),
  source = rep("IIPS", 8L)
)


#' Official public URLs for LASI Wave 1 fact sheets, questionnaires, and reports
#'
#' Lists verified open-access PDF documents published by the International
#' Institute for Population Sciences (IIPS) for LASI Wave 1 (2017-18). No
#' registration or login is required to download these documents with
#' [lasi_download_factsheet()] or [lasi_download_documents()].
#'
#' @return Tibble with columns `doc`, `category`, `filename`, `description`,
#'   `url`, `source`.
#' @seealso [lasi_download_factsheet()], [lasi_download_documents()],
#'   [lasi_download()]
#' @examples
#' lasi_document_urls()
#' @export
lasi_document_urls <- function() {
  .LASI_DOCUMENT_URLS
}


#' Download official public LASI Wave 1 PDF documents from IIPS
#'
#' Downloads LASI Wave 1 (2017-18) questionnaires, fact sheets, and reports from
#' IIPS into `dest` without leaving R. No login is required.
#'
#' @param dest Directory where PDF files are saved. Created if needed.
#' @param docs Character vector of `doc` names from [lasi_document_urls()],
#'   `"all"` for every document, or `NULL` (default) to download the India Fact
#'   Sheet and all three survey questionnaires.
#' @param overwrite If `TRUE`, re-download files that already exist. Default
#'   `FALSE`.
#' @return Tibble with columns `doc`, `path`, `downloaded`, `size_mb`, invisibly.
#' @seealso [lasi_document_urls()], [lasi_download_factsheet()]
#' @examples
#' \dontrun{
#' lasi_download_documents("~/docs/lasi")
#' lasi_download_documents("~/docs/lasi", docs = "all")
#' }
#' @export
lasi_download_documents <- function(dest, docs = NULL, overwrite = FALSE) {
  catalog <- lasi_document_urls()
  if (is.null(docs)) {
    selected <- catalog[catalog$doc %in% c(
      "factsheet_india", "household_questionnaire",
      "individual_questionnaire", "community_questionnaire"
    ), , drop = FALSE]
  } else if (identical(docs, "all")) {
    selected <- catalog
  } else {
    docs <- rlang::arg_match(docs, catalog$doc, multiple = TRUE)
    selected <- catalog[match(docs, catalog$doc), , drop = FALSE]
  }

  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  dest <- normalizePath(dest)
  rlang::local_options(timeout = max(600, getOption("timeout")))

  paths <- file.path(dest, selected$filename)
  downloaded <- logical(nrow(selected))
  for (i in seq_len(nrow(selected))) {
    if (file.exists(paths[i]) && !overwrite) {
      cli::cli_inform("Skipping {.val {selected$doc[i]}} (already at {.path {paths[i]}}).")
      next
    }
    cli::cli_inform("Downloading {.val {selected$doc[i]}} from {.url {selected$url[i]}}...")
    tmp <- paste0(paths[i], ".tmp")
    status <- tryCatch(
      utils::download.file(selected$url[i], tmp, mode = "wb", quiet = TRUE),
      error = function(e) {
        unlink(tmp)
        cli::cli_abort("Download failed for {.val {selected$doc[i]}}: {conditionMessage(e)}")
      }
    )
    if (!identical(as.integer(status), 0L) || !file.exists(tmp) || file.size(tmp) == 0) {
      unlink(tmp)
      cli::cli_abort("Download failed for {.val {selected$doc[i]}} from {.url {selected$url[i]}}.")
    }
    file.rename(tmp, paths[i])
    downloaded[i] <- TRUE
  }
  out <- tibble::tibble(
    doc = selected$doc,
    path = normalizePath(paths, mustWork = FALSE),
    downloaded = downloaded,
    size_mb = round(as.numeric(file.size(paths)) / 2^20, 2)
  )
  cli::cli_inform("{sum(file.exists(paths))} of {nrow(selected)} document{?s} ready in {.path {dest}}.")
  invisible(out)
}


#' Download the official LASI Wave 1 India Fact Sheet PDF
#'
#' Downloads the official LASI Wave 1 (2017-18) India Fact Sheet PDF (and
#' optionally the States and Union Territories Fact Sheets PDF) from IIPS into
#' `dest`. No login is required. Use [lasi_factsheet()] to reproduce the
#' indicators from LASI microdata.
#'
#' @param dest Directory where the PDF file(s) are saved. Created if needed.
#' @param include_states If `TRUE`, also download the States and UTs Fact Sheets
#'   PDF. Default `FALSE`.
#' @param overwrite If `TRUE`, re-download existing PDFs. Default `FALSE`.
#' @return Tibble with columns `doc`, `path`, `downloaded`, `size_mb`, invisibly.
#' @seealso [lasi_download_documents()], [lasi_factsheet()],
#'   [lasi_factsheet_indicators()]
#' @examples
#' \dontrun{
#' lasi_download_factsheet("~/docs/lasi")
#' }
#' @export
lasi_download_factsheet <- function(dest, include_states = FALSE, overwrite = FALSE) {
  docs <- if (isTRUE(include_states)) c("factsheet_india", "factsheet_states") else "factsheet_india"
  lasi_download_documents(dest, docs = docs, overwrite = overwrite)
}


.lasi_split_urls <- function(x) {
  if (is.null(x)) {
    return(character())
  }
  parts <- unlist(strsplit(as.character(x), "[,;\n]+"))
  parts <- trimws(parts)
  parts[nzchar(parts)]
}


.lasi_resolve_urls <- function(urls) {
  src <- .lasi_split_urls(urls)
  if (!length(src)) src <- .lasi_split_urls(Sys.getenv("LASI_DATA_URL", ""))

  if (!length(src)) {
    if (.lasi_can_prompt()) {
      cli::cli_inform(c(
        "i" = "LASI Wave 1 microdata requires free researcher registration with IIPS ({.url https://www.iipsindia.ac.in/content/LASI-data}) or Gateway to Global Aging Data ({.url https://g2aging.org}).",
        "i" = "After approval, paste your approved download URL(s) or local .zip path(s) (comma-separated)."
      ))
      ans <- if (interactive()) {
        readline("LASI data URL(s) or .zip path(s): ")
      } else {
        cat("LASI data URL(s) or .zip path(s): ", file = stderr())
        con <- file("stdin")
        on.exit(close(con), add = TRUE)
        readLines(con, n = 1)
      }
      src <- .lasi_split_urls(ans)
    } else {
      cli::cli_abort(c(
        "x" = "Give your approved LASI microdata download URL(s) or local {.file .zip} archive path(s).",
        "i" = "Request free microdata access at {.url https://www.iipsindia.ac.in/content/LASI-data} or {.url https://g2aging.org}.",
        "i" = "Then pass {.arg urls} or set {.envvar LASI_DATA_URL}."
      ), class = "lasi_url_missing")
    }
  }
  if (!length(src)) {
    cli::cli_abort("No LASI download URL or archive path was provided.", class = "lasi_url_missing")
  }
  src
}


#' Download and unpack LASI Wave 1 microdata archives inside R
#'
#' Downloads LASI Wave 1 Stata/SPSS zip archive(s) from your approved IIPS or
#' Gateway to Global Aging Data download URL(s) (or unpacks local `.zip`
#' archives), extracts the `.dta`/`.sav` files into `dest`, and verifies which
#' LASI tables are present so you can immediately pass `dest` to [lasi_build()].
#'
#' IIPS distributes LASI microdata only to registered researchers (free
#' application at <https://www.iipsindia.ac.in/content/LASI-data> or
#' <https://g2aging.org>). Upon approval, IIPS provides direct archive download
#' link(s) or `.zip` archives. Supply them via `urls`, the `LASI_DATA_URL`
#' environment variable, or the interactive prompt.
#'
#' @param dest Directory where extracted LASI `.dta`/`.sav` files are placed.
#' @param urls Optional character vector of approved download URL(s) (`https://`
#'   / `http://`) or local `.zip` / `.dta` / `.sav` file paths.
#' @param overwrite If `TRUE`, re-download and extract even if LASI data files
#'   are already present in `dest`. Default `FALSE`.
#' @return The normalized path `dest`, invisibly.
#' @seealso [lasi_setup()], [lasi_build()], [lasi_status()],
#'   [lasi_download_factsheet()]
#' @examples
#' \dontrun{
#' lasi_download("~/data/lasi_dta", urls = "https://.../LASI_Wave1_Stata.zip")
#' lasi_build("~/data/lasi_dta", "~/data/lasi")
#' }
#' @export
lasi_download <- function(dest, urls = NULL, overwrite = FALSE) {
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  dest <- normalizePath(dest)

  existing <- .lasi_list_raw_files(dest)
  if (length(existing) > 0 && !overwrite) {
    found_tbls <- names(.classify_lasi_files(existing))
    cli::cli_inform(
      "Found {length(existing)} LASI data file{?s} already in {.path {dest}} (tables: {.val {found_tbls}}). Pass {.code overwrite = TRUE} to re-download."
    )
    return(invisible(dest))
  }

  sources <- .lasi_resolve_urls(urls)
  rlang::local_options(timeout = max(3600, getOption("timeout")))

  for (i in seq_along(sources)) {
    src <- sources[[i]]
    is_remote <- grepl("^https?://", src, ignore.case = TRUE)
    if (is_remote) {
      ext <- tolower(tools::file_ext(sub("\\?.*$", "", src)))
      if (!nzchar(ext)) ext <- "zip"
      tmp <- tempfile(pattern = paste0("lasi_dl_", i, "_"), fileext = paste0(".", ext))
      on.exit(unlink(tmp), add = TRUE)
      cli::cli_inform("Downloading archive {i}/{length(sources)} from {.url {src}}...")
      status <- tryCatch(
        utils::download.file(src, tmp, mode = "wb", quiet = TRUE),
        error = function(e) {
          cli::cli_abort("Download failed for {.url {src}}: {conditionMessage(e)}")
        }
      )
      if (!identical(as.integer(status), 0L) || !file.exists(tmp) || file.size(tmp) == 0) {
        cli::cli_abort("Download failed for {.url {src}}.")
      }
      local_file <- tmp
    } else {
      if (!file.exists(src)) {
        cli::cli_abort("Local archive or data file not found: {.path {src}}.")
      }
      local_file <- normalizePath(src, mustWork = TRUE)
      ext <- tolower(tools::file_ext(local_file))
    }

    if (ext == "zip") {
      cli::cli_inform("Unpacking {.file {basename(local_file)}} into {.path {dest}}...")
      utils::unzip(local_file, exdir = dest)
    } else if (ext %in% c("dta", "sav")) {
      file.copy(local_file, file.path(dest, basename(local_file)), overwrite = TRUE)
    } else {
      cli::cli_abort("Unsupported LASI file extension {.val {ext}}; expected {.val zip}, {.val dta}, or {.val sav}.")
    }
  }

  extracted <- .lasi_list_raw_files(dest)
  if (length(extracted) == 0) {
    cli::cli_warn("No {.file .dta} or {.file .sav} files were found in {.path {dest}} after extraction.")
  } else {
    found_tbls <- names(.classify_lasi_files(extracted))
    cli::cli_alert_success(
      "Ready in {.path {dest}}: {length(extracted)} file(s) covering {length(found_tbls)} LASI table(s): {.val {found_tbls}}."
    )
  }
  invisible(dest)
}


#' Download and build LASI Wave 1 microdata in one step
#'
#' Runs [lasi_download()] to fetch/unpack the Stata or SPSS files, then calls
#' [lasi_build()] to convert them into Parquet files and `labels.duckdb`.
#'
#' @param dta_dir Directory for extracted Stata/SPSS files.
#' @param output_dir Directory for built Parquet files and `labels.duckdb`.
#' @param urls Optional approved download URL(s) or local `.zip` path(s) passed
#'   to [lasi_download()].
#' @param compression Parquet compression codec passed to [lasi_build()].
#'   Default `"zstd"`.
#' @param overwrite Passed to [lasi_download()]. Default `FALSE`.
#' @return Normalized `output_dir`, invisibly.
#' @seealso [lasi_download()], [lasi_build()], [lasi_status()]
#' @examples
#' \dontrun{
#' lasi_setup("~/data/lasi_dta", "~/data/lasi", urls = "~/Downloads/LASI_Wave1.zip")
#' con <- lasi_connect("~/data/lasi")
#' }
#' @export
lasi_setup <- function(dta_dir, output_dir, urls = NULL, compression = "zstd", overwrite = FALSE) {
  lasi_download(dta_dir, urls = urls, overwrite = overwrite)
  lasi_build(dta_dir, output_dir, compression = compression)
  invisible(normalizePath(output_dir, mustWork = FALSE))
}


#' Inspect a built LASI data directory
#'
#' Reports which LASI tables are built in `data_dir`, their row and column
#' counts, Parquet file sizes, and whether variable labels are available.
#'
#' @param data_dir Directory created by [lasi_build()]. Defaults to
#'   `getOption("lasi.data_dir")`.
#' @param quiet If `TRUE`, suppress console summary output. Default `FALSE`.
#' @return Tibble with columns `table`, `rows`, `cols`, `size_mb`, `has_labels`.
#' @seealso [lasi_build()], [lasi_connect()]
#' @export
lasi_status <- function(data_dir = getOption("lasi.data_dir"), quiet = FALSE) {
  con <- suppressMessages(lasi_connect(data_dir, read_only = TRUE))
  on.exit(lasi_disconnect(con), add = TRUE)
  tbls <- lasi_tables(con)
  pq <- attr(con, "lasi_parquet")
  label_tbls <- tryCatch(
    DBI::dbGetQuery(con, "SELECT DISTINCT table_name FROM labels.meta_variable_labels")$table_name,
    error = function(e) character()
  )
  rows <- unname(vapply(tbls, function(t) {
    as.numeric(DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s", DBI::dbQuoteIdentifier(con, t)))$n[[1]])
  }, numeric(1)))
  cols <- unname(vapply(tbls, function(t) length(.lasi_fields(con, t)), integer(1)))
  size_mb <- round(as.numeric(file.size(pq[tbls])) / 2^20, 2)
  out <- tibble::tibble(
    table = tbls,
    rows = rows,
    cols = cols,
    size_mb = size_mb,
    has_labels = tbls %in% label_tbls
  )
  if (!quiet) {
    cli::cli_h2("LASI Wave 1 tables in {.path {normalizePath(data_dir)}}")
    w <- max(c(nchar(tbls), 5L))
    cli::cat_line(cli::style_bold(sprintf("  %-*s %12s %8s %10s", w, "table", "rows", "cols", "MB")))
    cli::cat_rule(width = w + 36)
    for (i in seq_len(nrow(out))) {
      cli::cat_line(sprintf(
        "  %s %12s %8d %10.2f",
        cli::col_cyan(formatC(out$table[i], width = -w)),
        format(out$rows[i], big.mark = ","),
        out$cols[i],
        out$size_mb[i]
      ))
    }
  }
  out
}


#' Install the `lasi` command-line tool
#'
#' Copies the bundled `lasi` CLI launcher into `dir` (for example
#' `"~/.local/bin"`).
#'
#' @param dir Target directory on your `PATH`. Default `"~/.local/bin"`.
#' @param overwrite If `TRUE`, replace an existing launcher. Default `FALSE`.
#' @return Path to the installed executable, invisibly.
#' @export
lasi_install_cli <- function(dir = "~/.local/bin", overwrite = FALSE) {
  src <- system.file("bin", "lasi", package = "lasi")
  if (!nzchar(src) || !file.exists(src)) {
    cli::cli_abort("Bundled CLI script {.file inst/bin/lasi} not found.")
  }
  dir <- path.expand(dir)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dir, "lasi")
  if (file.exists(dest) && !overwrite) {
    cli::cli_abort("{.path {dest}} already exists. Set {.code overwrite = TRUE} to replace it.")
  }
  file.copy(src, dest, overwrite = TRUE)
  Sys.chmod(dest, "755")
  cli::cli_alert_success("Installed {.code lasi} CLI to {.path {dest}}.")
  invisible(dest)
}
