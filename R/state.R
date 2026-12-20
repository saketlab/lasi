# mirrors nfhsN_state(); keep the contract identical across packages

.lasi_runtime_mode <- function() {
  opt_ni <- isTRUE(getOption("lasi.non_interactive", FALSE)) ||
    isTRUE(getOption("nfhs.non_interactive", FALSE))
  env_ni <- tolower(Sys.getenv("LASI_NON_INTERACTIVE", "")) %in% c("1", "true", "yes")
  env_ci <- tolower(Sys.getenv("CI", "")) %in% c("1", "true", "yes")
  if (opt_ni || env_ni || env_ci) {
    return("headless")
  }
  if (interactive()) {
    return("interactive")
  }
  if (isatty(stdin())) {
    return("tty")
  }
  "headless"
}

.lasi_can_prompt <- function(interactive_only = FALSE) {
  mode <- .lasi_runtime_mode()
  if (interactive_only) identical(mode, "interactive") else mode %in% c("interactive", "tty")
}


.lasi_check_con <- function(con, require_labels = FALSE, call = rlang::caller_env()) {
  if (!inherits(con, "DBIConnection")) {
    cli::cli_abort(c(
      "x" = "{.arg con} is not a valid {.pkg lasi} DuckDB connection.",
      "i" = "Open a connection with {.code con <- lasi_connect(data_dir)} first."
    ), class = "lasi_con_invalid", call = call)
  }
  valid <- .lasi_con_valid(con)
  if (!isTRUE(valid)) {
    ddir <- attr(con, "lasi_data_dir")
    hint <- if (!is.null(ddir) && nzchar(ddir)) {
      sprintf('con <- lasi_connect("%s")', ddir)
    } else {
      "con <- lasi_connect(data_dir)"
    }
    cli::cli_abort(c(
      "x" = "This {.pkg lasi} connection is closed (state: {.val disconnected}).",
      "i" = "Open a new connection with {.code {hint}}."
    ), class = "lasi_con_closed", call = call)
  }
  if (isTRUE(require_labels)) {
    lab_ok <- .lasi_labels_available(con)
    if (!isTRUE(lab_ok)) {
      cli::cli_abort(c(
        "x" = "{.file labels.duckdb} is not attached on this connection (state: {.val connected_degraded}).",
        "i" = "Rebuild with {.fn lasi_build} to generate {.file labels.duckdb}."
      ), class = "lasi_labels_missing", call = call)
    }
  }
  invisible(con)
}


.lasi_auth_state <- function() {
  has_env <- length(.lasi_split_urls(Sys.getenv("LASI_DATA_URL", ""))) > 0L
  list(
    state = if (has_env) "ready" else "missing",
    source = if (has_env) "env" else "none",
    has_url = has_env
  )
}


.lasi_raw_state <- function(dta_dir) {
  expected <- names(.LASI_FILE_PATTERNS)
  if (is.null(dta_dir) || !is.character(dta_dir) || length(dta_dir) != 1L || !nzchar(dta_dir)) {
    return(list(
      dir = NULL,
      state = "unchecked",
      found_tables = character(),
      missing_tables = expected
    ))
  }
  dta_exp <- path.expand(dta_dir)
  if (!dir.exists(dta_exp)) {
    return(list(
      dir = dta_exp,
      state = "missing",
      found_tables = character(),
      missing_tables = expected
    ))
  }
  dta_norm <- normalizePath(dta_exp, mustWork = TRUE)
  all_files <- .lasi_list_raw_files(dta_norm)
  found <- if (length(all_files)) suppressWarnings(names(.classify_lasi_files(all_files))) else character()
  missing <- setdiff(expected, found)
  st <- if (!length(found)) {
    "missing"
  } else if (length(missing)) {
    "partial"
  } else {
    "complete"
  }
  list(
    dir = dta_norm,
    state = st,
    found_tables = sort(found),
    missing_tables = sort(missing)
  )
}


.lasi_built_state <- function(data_dir) {
  expected <- names(.LASI_FILE_PATTERNS)
  if (is.null(data_dir) || !is.character(data_dir) || length(data_dir) != 1L || !nzchar(data_dir)) {
    return(list(
      dir = NULL,
      state = "missing",
      tables = character(),
      missing_tables = expected,
      labels_ok = FALSE,
      uncommitted_tables = character()
    ))
  }
  dir_exp <- path.expand(data_dir)
  if (!dir.exists(dir_exp)) {
    return(list(
      dir = dir_exp,
      state = "missing",
      tables = character(),
      missing_tables = expected,
      labels_ok = FALSE,
      uncommitted_tables = character()
    ))
  }
  dir_norm <- normalizePath(dir_exp, mustWork = TRUE)
  pq_files <- list.files(dir_norm, pattern = "\\.parquet$", full.names = TRUE)
  tables <- sort(tools::file_path_sans_ext(basename(pq_files)))
  missing <- setdiff(expected, tables)

  if (!length(tables)) {
    return(list(
      dir = dir_norm,
      state = "missing",
      tables = character(),
      missing_tables = expected,
      labels_ok = FALSE,
      uncommitted_tables = character()
    ))
  }

  labels_db <- file.path(dir_norm, "labels.duckdb")
  labels_ok <- FALSE
  label_tables <- character()
  uncommitted <- character()
  if (file.exists(labels_db)) {
    probe <- tryCatch(
      {
        c0 <- DBI::dbConnect(.duckdb_drv(), dbdir = labels_db, read_only = TRUE)
        on.exit(DBI::dbDisconnect(c0, shutdown = TRUE), add = TRUE)
        lt <- if (DBI::dbExistsTable(c0, "meta_variable_labels")) {
          DBI::dbGetQuery(c0, "SELECT DISTINCT table_name FROM meta_variable_labels")$table_name
        } else {
          character()
        }
        bad_m <- if (DBI::dbExistsTable(c0, "meta_build_manifest")) {
          mf <- DBI::dbGetQuery(c0, "SELECT table_name, status FROM meta_build_manifest")
          mf$table_name[mf$status != "committed"]
        } else {
          character()
        }
        list(ok = TRUE, lt = lt, bad_m = bad_m)
      },
      error = function(e) list(ok = FALSE, lt = character(), bad_m = character())
    )
    labels_ok <- isTRUE(probe$ok)
    label_tables <- probe$lt
    uncommitted <- union(probe$bad_m, setdiff(tables, label_tables))
  }

  st <- if (!labels_ok || length(uncommitted) > 0L) {
    "degraded"
  } else if (length(missing) > 0L) {
    "partial"
  } else {
    "complete"
  }

  list(
    dir = dir_norm,
    state = st,
    tables = tables,
    missing_tables = sort(missing),
    labels_ok = labels_ok,
    uncommitted_tables = sort(uncommitted)
  )
}


.lasi_con_state <- function(con) {
  if (is.null(con)) {
    return(list(
      state = "none",
      valid = FALSE,
      labels_ok = FALSE,
      tables = character(),
      views = character(),
      memory_limit = NA_character_
    ))
  }
  valid <- inherits(con, "DBIConnection") && .lasi_con_valid(con)
  if (!isTRUE(valid)) {
    return(list(
      state = "closed",
      valid = FALSE,
      labels_ok = FALSE,
      tables = character(),
      views = character(),
      memory_limit = NA_character_
    ))
  }
  part <- .lasi_partition_tbls(con)
  lab_ok <- .lasi_labels_available(con)
  mem <- tryCatch(
    DBI::dbGetQuery(con, "SELECT value FROM duckdb_settings() WHERE name = 'memory_limit'")$value[[1L]],
    error = function(e) NA_character_
  )
  list(
    state = if (isTRUE(lab_ok)) "open" else "open_degraded",
    valid = TRUE,
    labels_ok = isTRUE(lab_ok),
    tables = sort(part$raw),
    views = sort(part$views),
    memory_limit = as.character(mem)
  )
}


#' Inspect the lifecycle state of a LASI Wave 1 workspace or connection
#'
#' Non-throwing state inspector for the LASI Wave 1 data lifecycle:
#' `uninitialized -> auth_ready -> raw_partial -> raw_ready -> built_partial /
#' built_degraded -> ready -> connected / connected_degraded / disconnected`.
#'
#' Mirrors `nfhs1_state()` through `nfhs5_state()`: a JSON-serializable
#' readiness summary with `allowed_transitions` and `next_action`.
#'
#' @param data_dir Optional built Parquet directory. Defaults to
#'   `getOption("lasi.data_dir")` (or `attr(con, "lasi_data_dir")` if `con` is
#'   supplied).
#' @param dta_dir Optional directory containing raw LASI `.dta`/`.sav` files.
#' @param con Optional connection returned by [lasi_connect()].
#' @return An S3 list of class `c("lasi_state", "list")` with elements
#'   `package`, `wave`, `state`, `ready`, `runtime`, `auth`, `raw`, `built`,
#'   `connection`, `allowed_transitions`, and `next_action`.
#' @seealso [lasi_setup()], [lasi_status()], [lasi_connect()]
#' @examples
#' lasi_state()
#' @export
lasi_state <- function(data_dir = getOption("lasi.data_dir"),
                       dta_dir = NULL,
                       con = NULL) {
  if (is.null(data_dir) && !is.null(con)) {
    data_dir <- attr(con, "lasi_data_dir")
  }
  rt_mode <- .lasi_runtime_mode()
  runtime <- list(mode = rt_mode, can_prompt = .lasi_can_prompt())
  auth <- .lasi_auth_state()
  raw <- .lasi_raw_state(dta_dir)
  built <- .lasi_built_state(data_dir)
  conn <- .lasi_con_state(con)

  state <- if (identical(conn$state, "open")) {
    "connected"
  } else if (identical(conn$state, "open_degraded")) {
    "connected_degraded"
  } else if (identical(conn$state, "closed")) {
    "disconnected"
  } else if (identical(built$state, "complete")) {
    "ready"
  } else if (identical(built$state, "degraded")) {
    "built_degraded"
  } else if (identical(built$state, "partial")) {
    "built_partial"
  } else if (identical(raw$state, "complete")) {
    "raw_ready"
  } else if (identical(raw$state, "partial")) {
    "raw_partial"
  } else if (identical(auth$state, "ready")) {
    "auth_ready"
  } else {
    "uninitialized"
  }

  offline_fns <- c(
    "lasi_factsheet_indicators", "lasi_domain_info", "lasi_nfhs_crosswalk",
    "lasi_document_urls", "lasi_download_factsheet", "lasi_download_documents"
  )
  dd_arg <- if (!is.null(built$dir)) sprintf('"%s"', built$dir) else '"~/data/lasi"'
  raw_arg <- if (!is.null(raw$dir)) sprintf('"%s"', raw$dir) else '"~/data/lasi_dta"'

  plan <- switch(state,
    connected = list(
      transitions = c("lasi_table", "lasi_domain", "lasi_find", "lasi_factsheet", "lasi_svydesign", "lasi_disconnect", offline_fns),
      next_action = "Connection is ready. Query data with lasi_domain(con, 'chronic_conditions') or lasi_factsheet(con)."
    ),
    connected_degraded = list(
      transitions = c("lasi_table", "lasi_factsheet", "lasi_build", "lasi_disconnect", offline_fns),
      next_action = sprintf("labels.duckdb is unavailable; rebuild with lasi_build(%s, %s) to restore variable search and decoding.", raw_arg, dd_arg)
    ),
    disconnected = list(
      transitions = c("lasi_connect", "lasi_status", offline_fns),
      next_action = sprintf("Connection is closed. Reconnect with con <- lasi_connect(%s).", dd_arg)
    ),
    ready = list(
      transitions = c("lasi_connect", "lasi_status", offline_fns),
      next_action = sprintf("Built Parquet files are ready. Connect with con <- lasi_connect(%s).", dd_arg)
    ),
    built_partial = list(
      transitions = c("lasi_connect", "lasi_status", "lasi_build", offline_fns),
      next_action = sprintf(
        "Built %d table(s); missing %s. Connect now with lasi_connect(%s) or rebuild with lasi_build(%s, %s).",
        length(built$tables), paste(built$missing_tables, collapse = ", "), dd_arg, raw_arg, dd_arg
      )
    ),
    built_degraded = list(
      transitions = c("lasi_build", "lasi_connect", offline_fns),
      next_action = sprintf(
        "Parquet and labels.duckdb are out of sync (%s). Rebuild with lasi_build(%s, %s).",
        if (!built$labels_ok) "labels.duckdb missing/unreadable" else paste("uncommitted:", paste(built$uncommitted_tables, collapse = ", ")),
        raw_arg, dd_arg
      )
    ),
    raw_ready = list(
      transitions = c("lasi_build", offline_fns),
      next_action = sprintf(
        "All %d LASI tables found on disk. Build Parquet + labels.duckdb with lasi_build(%s, %s).",
        length(raw$found_tables), raw_arg, dd_arg
      )
    ),
    raw_partial = list(
      transitions = c("lasi_build", "lasi_download", offline_fns),
      next_action = sprintf(
        "Found %d raw LASI table(s) (%s). Build available tables with lasi_build(%s, %s).",
        length(raw$found_tables), paste(raw$found_tables, collapse = ", "), raw_arg, dd_arg
      )
    ),
    auth_ready = list(
      transitions = c("lasi_setup", "lasi_download", offline_fns),
      next_action = sprintf(
        "LASI archive URL configured (%s). Download and build with lasi_setup(%s, %s).",
        auth$source, raw_arg, dd_arg
      )
    ),
    list(
      transitions = c("lasi_setup", "lasi_download", "lasi_build", offline_fns),
      next_action = sprintf(
        "No built LASI data found. After free registration at IIPS (https://www.iipsindia.ac.in/content/LASI-data) or g2aging.org, pass your approved .zip path or URL to lasi_setup(%s, %s, urls = ...).",
        raw_arg, dd_arg
      )
    )
  )

  structure(
    list(
      package = "lasi",
      wave = "LASI Wave 1 (2017-18)",
      state = state,
      ready = state %in% c("ready", "connected"),
      runtime = runtime,
      auth = auth,
      raw = raw,
      built = built,
      connection = conn,
      allowed_transitions = unique(plan$transitions),
      next_action = plan$next_action
    ),
    class = c("lasi_state", "list")
  )
}


.state_badge <- function(state, other = "dim") {
  kind <- if (state %in% c("ready", "complete", "open")) {
    "ok"
  } else if (state %in% c("partial", "degraded")) {
    "warn"
  } else {
    other
  }
  .lasi_ui_badge(state, kind)
}

#' @export
print.lasi_state <- function(x, ...) {
  ready_badge <- .state_badge(if (isTRUE(x$ready)) "ready" else x$state, "warn")
  cat(
    .lasi_ui_banner(
      sprintf("<lasi_state: %s>", x$state),
      paste0(ready_badge, cli::col_silver(sprintf("   runtime: %s", x$runtime$mode)))
    ),
    "\n",
    sep = ""
  )

  rows <- c(Auth = paste0(
    .state_badge(x$auth$state, "warn"),
    cli::col_silver(sprintf(" (source: %s)", x$auth$source))
  ))

  if (!identical(x$raw$state, "unchecked")) {
    rows["Raw files"] <- paste0(
      .state_badge(x$raw$state),
      cli::col_silver(sprintf(" (%d found, %d missing)", length(x$raw$found_tables), length(x$raw$missing_tables)))
    )
  }

  built_dir_txt <- if (!is.null(x$built$dir)) paste0("  ", .lasi_ui_shorten_home(x$built$dir)) else ""
  rows["Built data"] <- paste0(
    .state_badge(x$built$state),
    cli::col_silver(sprintf(
      " (%d table(s), labels: %s)%s",
      length(x$built$tables), if (x$built$labels_ok) "ok" else "missing", built_dir_txt
    ))
  )

  if (!identical(x$connection$state, "none")) {
    rows["Connection"] <- paste0(
      .state_badge(x$connection$state, "warn"),
      cli::col_silver(sprintf(
        " (%d table(s), %d view(s), memory_limit: %s)",
        length(x$connection$tables), length(x$connection$views),
        x$connection$memory_limit %||% "unknown"
      ))
    )
  }

  rows["Next"] <- x$next_action

  cat(paste(.lasi_ui_kv(names(rows), unname(rows)), collapse = "\n"), "\n", sep = "")
  invisible(x)
}
