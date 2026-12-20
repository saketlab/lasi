#' Path to the lasi command-line script
#'
#' Returns the file path to the `lasi` command-line executable shipped with the
#' package. Run [lasi_install_cli()] to place `lasi` onto your `PATH`.
#'
#' @return A character string with the executable path.
#' @seealso [lasi_install_cli()]
#' @examples
#' lasi_cli_path()
#' @export
lasi_cli_path <- function() {
  system.file("bin", "lasi", package = "lasi")
}


#' Install the `lasi` command-line tool
#'
#' Writes a small launcher, `lasi` (`lasi.cmd` on Windows), into `dir`. The
#' launcher runs the command-line tool of the package with `Rscript`. `dir` must
#' be on your `PATH`. `lasi help` lists the commands.
#'
#' @param dir Directory for the launcher, for example `"~/.local/bin"`. The
#'   function makes the directory if it does not exist. If `NULL`, an
#'   interactive session asks before it writes to `"~/.local/bin"` (on Windows,
#'   to `lasi/bin` in `LOCALAPPDATA`). A script must give `dir`.
#' @param overwrite If `TRUE`, replace an existing launcher. Default `FALSE`.
#' @return The path of the launcher, invisibly.
#' @seealso [lasi_cli_path()], [lasi_setup()], [lasi_status()]
#' @examples
#' \donttest{
#' lasi_install_cli(tempdir())
#' }
#' @export
lasi_install_cli <- function(dir = NULL, overwrite = FALSE) {
  .lasi_cli_write_launcher(dir, overwrite)
}


# options without a value
.LASI_CLI_FLAGS <- c("fuzzy", "weighted", "prop", "overwrite", "append", "no-bar", "states")

.lasi_cli_default_dir <- function() "~/data/lasi"

# for shell completion
.lasi_cli_choices <- function() {
  list(
    format = .LASI_CLI_FORMATS,
    level = eval(formals(lasi_factsheet)$level),
    by = eval(formals(lasi_factsheet)$by),
    comparability = c("direct", "partial", "conceptual")
  )
}

# read by the parser, the help, the usage errors and the shell completions
.lasi_cli_commands <- function() {
  # options in `common` are described once, at the end of the help
  out <- c("format", "out", "table", "append")
  data <- c("data-dir", "threads")
  common <- c(out, data)
  fuzzy <- c("fuzzy", "threshold 0-1")
  choices <- lapply(.lasi_cli_choices(), paste, collapse = "|")
  # args: maximum number of positional arguments
  cmd <- function(group, usage, desc, ..., args = 0) {
    spec <- c(...)
    list(
      group = group, usage = usage, desc = desc, args = args,
      opts = unique(sub(" .*", "", spec)),
      options = sprintf("[--%s]", setdiff(spec, common))
    )
  }
  find <- "Search & Discovery"
  analyse <- "Quick Analysis"
  manage <- "Data Setup & Management"
  list(
    indicators = cmd(find, "[query]", "List or search the LASI fact sheet indicators", "topic T", fuzzy, "limit N", out, args = Inf),
    explain    = cmd(find, "<indicator>", "Explain indicator definition, rules, and live counts", data, args = 1),
    crosswalk  = cmd(find, "[query]", "Match LASI indicators to NFHS-1 to NFHS-5", "topic T", paste("comparability", choices$comparability), "limit N", out, args = Inf),
    domains    = cmd(find, "[domain]", "List curated research domains or inspect one domain", out, args = 1),
    vars       = cmd(find, "<query>", "Search variable names and labels in labels.duckdb", "table SURVEY_TABLE", fuzzy, "limit N", data, out, args = Inf),
    labels     = cmd(find, "<variable>", "Show variable label and coded response values", "table SURVEY_TABLE", data, out, args = 1),
    estimate   = cmd(analyse, "<ind[,ind2]>", "Compute weighted fact sheet estimates", "topic T", paste("level", choices$level), paste("by", choices$by), "state NAME", "top N", "sort desc|asc", "no-bar", data, out, args = Inf),
    summary    = cmd(analyse, "<domain> <var>", "Summary stats or proportions of a variable", "by GROUP_VAR", "weighted", "prop", data, out, args = 2),
    download   = cmd(manage, "[dta_dir]", "Download or unpack the approved LASI archives", "urls URL|ZIP", "overwrite", args = 1),
    build      = cmd(manage, "<dta_dir> [out_dir]", "Convert Stata or SPSS files to Parquet + labels.duckdb", args = 2),
    setup      = cmd(manage, "[dta_dir] [out_dir]", "Download, then build", "urls URL|ZIP", "overwrite", args = 2),
    status     = cmd(manage, "[data_dir]", "Show built Parquet tables, row counts, columns, and MB", "data-dir", out, args = 1),
    state      = cmd(manage, "", "Inspect raw files and built workspace state", "data-dir", "dta-dir DIR"),
    sitrep     = cmd(manage, "", "Same as state", "data-dir", "dta-dir DIR"),
    documents  = cmd(manage, "[dest_dir]", "Download questionnaires and reports from IIPS (public)", "docs a,b|all", "overwrite", args = 1),
    factsheet  = cmd(manage, "[dest_dir]", "Download the official Fact Sheet PDF (public)", "states", "overwrite", args = 1),
    completion = cmd("Shell", "<bash|zsh>", "Print shell tab completion", args = 1)
  )
}


.lasi_cli_usage <- function() {
  dot <- paste0("  ", .lasi_ui_sym("bullet"), "  ")
  row <- function(cmd, desc) {
    paste0("  ", cli::col_cyan(formatC(cmd, width = 32L, flag = "-")), " ", desc)
  }
  # \001 keeps an option and its value on the same line
  option_lines <- function(x) {
    if (!length(x)) {
      return(NULL)
    }
    txt <- paste(gsub(" ", "\001", x, fixed = TRUE), collapse = " ")
    cli::col_silver(gsub("\001", " ", strwrap(txt, .lasi_ui_width(), indent = 6L, exdent = 6L), fixed = TRUE))
  }
  cmds <- .lasi_cli_commands()
  groups <- vapply(cmds, `[[`, "", "group")
  notes <- c("Search & Discovery" = "no microdata needed, except vars and labels", "Quick Analysis" = "DuckDB on local Parquet")
  sections <- lapply(unique(groups), function(g) {
    rows <- lapply(names(cmds)[groups == g], function(nm) {
      c(row(trimws(paste(nm, cmds[[nm]]$usage)), cmds[[nm]]$desc), option_lines(cmds[[nm]]$options))
    })
    c(.lasi_ui_rule(g, if (g %in% names(notes)) notes[[g]]), unlist(rows), "")
  })
  paste(
    c(
      .lasi_ui_banner(
        paste0("lasi ", .lasi_cli_version(), dot, "LASI Wave 1 (2017-18) Microdata & Analysis CLI"),
        paste0(
          "DuckDB/Parquet analysis", dot,
          "Docs: ", cli::style_hyperlink("lasi.saketlab.org", "https://lasi.saketlab.org"), dot,
          "Data: ", cli::style_hyperlink("iipsindia.ac.in", "https://www.iipsindia.ac.in/content/LASI-data")
        )
      ),
      "",
      paste0(cli::style_bold("Usage: "), "lasi ", cli::col_cyan("<command>"), " [arguments] ", cli::col_silver("[options]")),
      "",
      unlist(sections),
      .lasi_ui_rule("Common Options"),
      row("--data-dir DIR", "Built Parquet directory (or set LASI_DATA_DIR / ~/data/lasi)"),
      row("--threads N", "DuckDB threads (default 2)"),
      row("--out FILE", "Export the results; the extension gives the format"),
      row("--format FORMAT", paste(.LASI_CLI_FORMATS, collapse = "|")),
      row("--table NAME, --append", "Name of the DuckDB output table; add rows to it"),
      row("--no-color", "Plain output"),
      row("--help, --version", "Show this help or the version"),
      "",
      cli::col_silver("Microdata access: apply at IIPS, then pass --urls or set LASI_DATA_URL.")
    ),
    collapse = "\n"
  )
}


# LASI labels start with the code: "1 Jammu and Kashmir"
.lasi_cli_strip_code <- function(x) sub("^[0-9]+[ .]+", "", x)

.lasi_cli_decode_state <- function(df, con) {
  if (!"stateid" %in% names(df)) {
    return(df)
  }
  labels <- if (.lasi_labels_available(con)) lasi_val_labels(con, "stateid")
  name <- .lasi_cli_strip_code(labels$label[match(df$stateid, labels$value)])
  df$state <- if (length(name)) ifelse(is.na(name), as.character(df$stateid), name) else as.character(df$stateid)
  df
}


.lasi_cli_run_summary <- function(con, domain, var, by = NULL, weighted = FALSE, prop = FALSE) {
  lazy <- lasi_domain(con, domain, decode = FALSE)
  spec <- LASI_DOMAINS[[domain]]
  avail <- colnames(lazy)
  missing <- setdiff(c(var, by), avail)
  if (length(missing)) {
    shown <- setdiff(avail, .LASI_SURVEY_VARS)
    cli::cli_abort(c(
      "x" = "Not in domain {.val {domain}}: {.val {missing}}.",
      "i" = "Available variables: {.val {c('stateid', 'residence', shown)}}"
    ))
  }
  if (weighted) wt_col <- .detect_weight_col(stats::setNames(as.list(avail), avail), "india")

  lazy <- dplyr::filter(lazy, !is.na(.data[[var]]))
  if (weighted) lazy <- dplyr::filter(lazy, !is.na(.data[[wt_col]]))
  if (!is.null(by)) lazy <- dplyr::filter(lazy, !is.na(.data[[by]]))
  lazy <- dplyr::mutate(lazy, .w = !!(if (weighted) rlang::sym(wt_col) else 1))
  value_labels <- function(v) {
    labels <- lasi_val_labels(con, v, table = spec$decode_table)
    if (nrow(labels)) labels else lasi_val_labels(con, v)
  }
  decode <- function(df, v) {
    if (is.null(v) || !.lasi_labels_available(con)) {
      return(df)
    }
    labels <- value_labels(v)
    if (nrow(labels)) df[[paste0(v, "_label")]] <- .lasi_cli_strip_code(labels$label[match(df[[v]], labels$value)])
    df
  }

  # LASI measurements have no value labels
  coded <- .lasi_labels_available(con) && nrow(value_labels(var)) > 0L
  if (prop || var %in% c(spec$decode_vars, "stateid", "residence") || coded) {
    agg <- lazy |>
      dplyr::summarise(
        n = dplyr::n(), wt = sum(.data$.w, na.rm = TRUE),
        .by = dplyr::all_of(unique(c(by, var)))
      ) |>
      dplyr::collect() |>
      dplyr::mutate(pct = round(100 * .data$wt / sum(.data$wt), 2), .by = dplyr::all_of(by %||% character()))
    agg$wt <- NULL
    agg <- decode(decode(agg, by), var)
    agg <- agg[order(if (!is.null(by)) agg[[by]] else rep(1L, nrow(agg)), -agg$pct), , drop = FALSE]
    return(tibble::as_tibble(agg))
  }

  agg <- lazy |>
    dplyr::mutate(.x = as.numeric(.data[[var]])) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean = sum(.data$.x * .data$.w, na.rm = TRUE) / sum(.data$.w, na.rm = TRUE),
      m2 = sum(.data$.w * .data$.x * .data$.x, na.rm = TRUE) / sum(.data$.w, na.rm = TRUE),
      min = min(.data$.x, na.rm = TRUE),
      max = max(.data$.x, na.rm = TRUE),
      .by = dplyr::all_of(by %||% character())
    ) |>
    dplyr::collect()
  agg$m2 <- sqrt(pmax(0, agg$m2 - agg$mean^2))
  names(agg)[names(agg) == "m2"] <- "sd"
  agg <- decode(agg, by)
  tibble::as_tibble(dplyr::relocate(agg, dplyr::any_of(c(by, paste0(by, "_label")))))
}


# ctx comes from .lasi_cli_context()
.lasi_cli_command <- function(cmd, pos, ctx) {
  opt <- ctx$opt
  emit <- ctx$emit
  query <- if (length(pos)) paste(pos, collapse = " ")
  need <- function(n) {
    if (length(pos) < n) {
      usage <- paste("lasi", cmd, .lasi_cli_commands()[[cmd]]$usage)
      cli::cli_abort("Usage: {.code {usage}}. Run {.code lasi help} for the options.")
    }
  }
  heading <- function(left, right) cat(.lasi_ui_rule(left, right), "\n", sep = "")
  split_list <- function(x) if (length(x)) trimws(unlist(strsplit(x, ",", fixed = TRUE)))
  con <- NULL
  on.exit(if (!is.null(con)) lasi_disconnect(con), add = TRUE)
  open_con <- function() {
    con <<- suppressMessages(lasi_connect(.lasi_cli_resolve_data_dir(opt("data-dir")), threads = ctx$threads))
  }
  # lasi_connect() scans every Parquet file; vars and labels read only labels.duckdb
  open_labels <- function() {
    db <- file.path(.lasi_cli_resolve_data_dir(opt("data-dir")), "labels.duckdb")
    if (!file.exists(db)) {
      return(open_con())
    }
    con <<- DBI::dbConnect(.duckdb_drv(), dbdir = ":memory:")
    .lasi_duckdb_settings(con, getOption("lasi.memory_limit", "1GB"), tempdir(), ctx$threads)
    DBI::dbExecute(con, sprintf("ATTACH '%s' AS labels (READ_ONLY)", .sql_str(db)))
    attr(con, "lasi_labels") <<- TRUE
  }

  if (cmd == "indicators") {
    res <- lasi_factsheet_indicators(
      topic = opt("topic"), search = query,
      fuzzy = isTRUE(opt("fuzzy")), fuzzy_threshold = ctx$threshold
    )
    if (ctx$to_screen) {
      res <- res[, intersect(c("indicator", "name", "topic", "label", "status", "similarity"), names(res)), drop = FALSE]
      if (nrow(res) == 0L && !isTRUE(opt("fuzzy"))) {
        cli::cli_alert_info("No indicator matches. Try {.code --fuzzy}, or {.code lasi indicators} for the full list.")
      }
    }
    return(emit(res))
  }

  if (cmd == "explain") {
    need(1L)
    # without built data, the card has no live counts
    if (!is.null(.lasi_cli_resolve_data_dir(opt("data-dir"), required = FALSE))) {
      tryCatch(open_con(), error = function(e) NULL)
    }
    print(lasi_explain(pos[1L], con = con))
    return(0L)
  }

  if (cmd == "crosswalk") {
    res <- lasi_nfhs_crosswalk(query, topic = opt("topic"), comparability = split_list(opt("comparability")))
    if (ctx$to_screen) res <- res[, c("lasi_name", "nfhs_name", "nfhs_rounds", "comparability", "harmonization_notes")]
    return(emit(res))
  }

  if (cmd == "domains") {
    if (!length(pos)) {
      return(emit(lasi_domain_info()))
    }
    dom <- tolower(pos[1L])
    if (!dom %in% lasi_domains()) {
      cli::cli_abort(c("x" = "Unknown domain {.val {dom}}.", "i" = "Available: {.val {lasi_domains()}}"))
    }
    spec <- LASI_DOMAINS[[dom]]
    if (!ctx$to_screen) {
      return(emit(tibble::tibble(
        domain = dom, variable = spec$vars, decodable = spec$vars %in% spec$decode_vars, view = spec$view
      )))
    }
    cat(.lasi_ui_banner(paste0("Domain: ", dom), cli::col_silver(spec$category)), "\n", sep = "")
    cat(paste(.lasi_ui_kv(
      c("Description", "View", "Decode vars", "Variables"),
      c(
        spec$description, cli::col_cyan(spec$view),
        paste(cli::col_green(spec$decode_vars), collapse = ", "),
        paste(cli::col_cyan(spec$vars), collapse = ", ")
      )
    ), collapse = "\n"), "\n", sep = "")
    return(0L)
  }

  if (cmd == "vars") {
    need(1L)
    open_labels()
    res <- suppressMessages(lasi_find(
      con, query,
      table = opt("table"), fuzzy = isTRUE(opt("fuzzy")), fuzzy_threshold = ctx$threshold
    ))
    return(emit(res, 50L))
  }

  if (cmd == "labels") {
    need(1L)
    open_labels()
    table <- opt("table")
    if (!is.null(table)) .lasi_check_label_table(con, table)
    res <- lasi_val_labels(con, pos[1L], table = table)
    if (ctx$to_screen) {
      lab <- lasi_var_label(con, pos[1L], table = table)$variable_label
      heading(paste0("Variable: ", pos[1L]), if (length(lab)) lab[1L] else "")
    }
    return(emit(res))
  }

  if (cmd == "estimate") {
    if (!length(pos) && is.null(opt("topic"))) {
      need(1L)
    }
    inds <- split_list(pos)
    inds <- inds[nzchar(inds)]
    level <- tolower(opt("level", if (is.null(opt("state"))) "india" else "state"))
    if (!level %in% .lasi_cli_choices()$level) cli::cli_abort("{.code --level} must be {.val india} or {.val state}.")
    by <- split_list(tolower(opt("by", "total")))
    ok <- .lasi_cli_choices()$by
    if (!all(by %in% ok)) cli::cli_abort("{.code --by} must be {.or {ok}}.")
    open_con()
    res <- lasi_factsheet(con, level = level, by = by, indicators = inds, topic = opt("topic"))
    res <- .lasi_cli_decode_state(res, con)
    res <- .lasi_cli_filter_rows(res, "value", opt("state"), ctx$sort, ctx$top)
    if (!ctx$to_screen) {
      return(emit(res))
    }
    one <- length(unique(res$name)) == 1L
    cols <- c(if (!one) c("indicator", "name"), "state", "by", "group", "value", "n")
    tbl <- res[, intersect(cols, names(res)), drop = FALSE]
    if (one) {
      heading(paste0("LASI Estimate: ", res$name[1L]), paste0(res$label[1L], " (#", res$indicator[1L], ")"))
      if (!isTRUE(opt("no-bar"))) {
        is_pct <- lasi_factsheet_indicators()
        is_pct <- identical(is_pct$type[match(res$name[1L], is_pct$name)], "pct")
        tbl$bar <- .lasi_ui_hbar(tbl$value, max_val = if (is_pct) 100)
      }
    }
    return(emit(tbl))
  }

  if (cmd == "summary") {
    need(2L)
    weighted <- isTRUE(opt("weighted"))
    open_con()
    res <- .lasi_cli_run_summary(con, pos[1L], pos[2L], by = opt("by"), weighted = weighted, prop = isTRUE(opt("prop")))
    if (ctx$to_screen) {
      heading(
        paste0("LASI Summary: ", pos[1L], " / ", pos[2L]),
        paste0(if (weighted) "weighted" else "unweighted", if (!is.null(opt("by"))) paste0(", by=", opt("by")))
      )
      if ("pct" %in% names(res) && nrow(res) > 0L) res$bar <- .lasi_ui_hbar(res$pct, max_val = 100)
    }
    return(emit(res))
  }

  if (cmd %in% c("state", "sitrep")) {
    data_dir <- .lasi_cli_resolve_data_dir(opt("data-dir"), required = FALSE)
    print(lasi_state(data_dir = data_dir, dta_dir = opt("dta-dir")))
    return(0L)
  }

  if (cmd == "status") {
    data_dir <- .lasi_cli_resolve_data_dir(opt("data-dir"), pos_dir = if (length(pos)) pos[1L])
    if (ctx$to_screen) heading("LASI Wave 1 Built Tables", .lasi_ui_shorten_home(data_dir))
    return(emit(lasi_status(data_dir, quiet = TRUE)))
  }

  pos_or <- function(i, default) if (length(pos) >= i) pos[i] else default
  overwrite <- isTRUE(opt("overwrite"))
  if (cmd == "build") need(1L)
  t0 <- Sys.time()
  cli::cli_h1("lasi {cmd}")
  if (cmd == "documents") {
    lasi_download_documents(pos_or(1L, "~/docs/lasi"), docs = split_list(opt("docs")), overwrite = overwrite)
  } else if (cmd == "factsheet") {
    lasi_download_factsheet(pos_or(1L, "~/docs/lasi"), include_states = isTRUE(opt("states")), overwrite = overwrite)
  } else {
    dta_dir <- pos_or(1L, "~/data/lasi_dta")
    out_dir <- pos_or(2L, .lasi_cli_default_dir())
    if (cmd == "download") {
      lasi_download(dta_dir, urls = opt("urls"), overwrite = overwrite)
      if (!length(.lasi_list_raw_files(path.expand(dta_dir)))) cli::cli_abort("No data files in {.path {dta_dir}}.")
    } else {
      if (cmd == "setup") {
        lasi_setup(dta_dir, out_dir, urls = opt("urls"), overwrite = overwrite)
      } else {
        lasi_build(dta_dir, out_dir)
      }
      cat(.lasi_ui_table(lasi_status(out_dir, quiet = TRUE)), "\n", sep = "")
    }
  }
  cli::cli_rule()
  cli::cli_alert_success("Finished in {format(round(Sys.time() - t0, 1))}.")
  0L
}
