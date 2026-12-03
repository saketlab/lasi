#' Build a codebook tibble
#'
#' Returns one row per variable with its label and value labels collapsed into
#' a readable string. Use `table` to restrict to one table; omit for all
#' tables.
#'
#' @param con Connection from [lasi_connect()].
#' @param table Table name, or `NULL` for all tables.
#' @param browse Open the result in the RStudio viewer or [utils::View()].
#'   Default `TRUE` in interactive sessions.
#' @return Tibble with columns `table`, `variable`, `variable_label`,
#'   `n_values`, `value_labels`.
#'
#' @examples
#' \dontrun{
#' lasi_codebook(con)
#' lasi_codebook(con, table = "individual", browse = FALSE)
#' }
#' @export
lasi_codebook <- function(con, table = NULL, browse = interactive()) {
  .lasi_check_con(con, require_labels = TRUE)
  inner_filter <- if (!is.null(table)) "WHERE table_name = ?" else ""
  outer_filter <- if (!is.null(table)) "WHERE v.table_name = ?" else ""
  params <- if (!is.null(table)) list(table, table) else list()

  q <- sprintf("
    SELECT
      v.table_name AS \"table\",
      v.variable,
      v.variable_label,
      COALESCE(agg.n_values, 0) AS n_values,
      COALESCE(agg.value_labels, '') AS value_labels
    FROM labels.meta_variable_labels v
    LEFT JOIN (
      SELECT table_name, variable,
             COUNT(*) AS n_values,
             STRING_AGG(
               CASE WHEN value = FLOOR(value)
                    THEN CAST(CAST(value AS BIGINT) AS VARCHAR)
                    ELSE CAST(value AS VARCHAR)
               END || '=' || label,
               '; '
               ORDER BY value
             ) AS value_labels
      FROM labels.meta_value_labels
      %s
      GROUP BY table_name, variable
    ) agg ON v.table_name = agg.table_name AND v.variable = agg.variable
    %s
    ORDER BY v.table_name, v.variable
  ", inner_filter, outer_filter)

  cb <- tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))

  if (browse && .lasi_can_prompt(interactive_only = TRUE)) .browse_codebook(cb)
  cb
}

#' Write an HTML codebook file
#'
#' Renders the codebook to a self-contained HTML file, grouped by table.
#'
#' @param con Connection from [lasi_connect()].
#' @param file Output path. Default `"lasi_codebook.html"`.
#' @param table Table name to include, or `NULL` for all tables.
#' @param open Open the file after writing. Default `TRUE` in interactive.
#' @return `file` invisibly.
#' @export
lasi_render_codebook <- function(con, file = "lasi_codebook.html",
                                 table = NULL, open = interactive()) {
  cb <- lasi_codebook(con, table = table, browse = FALSE)
  esc <- function(x) {
    gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  }

  lines <- c(
    "<!DOCTYPE html>",
    "<html><head>",
    "<meta charset='UTF-8'>",
    "<title>LASI Wave 1 Codebook</title>",
    "<style>",
    "  body { font-family: sans-serif; max-width: 960px; margin: 2em auto; font-size: 14px; }",
    "  h1   { font-size: 1.4em; }",
    "  h2   { font-size: 1.1em; border-bottom: 1px solid #ccc; padding-bottom: 4px; margin-top: 2em; }",
    "  table { border-collapse: collapse; width: 100%; margin-bottom: 1.5em; }",
    "  th, td { border: 1px solid #ddd; padding: 6px 10px; text-align: left; vertical-align: top; }",
    "  th { background: #f5f5f5; }",
    "  .var { font-family: monospace; font-weight: bold; }",
    "  .lbl { color: #555; }",
    "</style>",
    "</head><body>",
    "<h1>LASI Wave 1 Codebook</h1>",
    paste0(
      "<p>", nrow(cb), " variables across ",
      length(unique(cb$table)), " tables.</p>"
    )
  )

  for (tbl in unique(cb$table)) {
    rows <- cb[cb$table == tbl, ]
    val_cells <- vapply(rows$value_labels, function(vl) {
      if (nchar(vl) > 0) {
        items <- esc(strsplit(vl, "; ", fixed = TRUE)[[1]])
        paste0(
          "<ul style='margin:0;padding-left:1.2em'>",
          paste0("<li>", items, "</li>", collapse = ""),
          "</ul>"
        )
      } else {
        "<span class='lbl'>-</span>"
      }
    }, character(1))

    row_html <- sprintf(
      "<tr><td class='var'>%s</td><td>%s</td><td>%s</td></tr>",
      esc(rows$variable), esc(rows$variable_label), val_cells
    )

    lines <- c(
      lines,
      paste0("<h2>", esc(tbl), "</h2>"),
      "<table><tr><th>Variable</th><th>Label</th><th>Values</th></tr>",
      row_html,
      "</table>"
    )
  }

  lines <- c(lines, "</body></html>")
  writeLines(lines, file)
  cli::cli_alert_success(
    "Codebook written to {.path {normalizePath(file)}}"
  )
  if (open && .lasi_can_prompt(interactive_only = TRUE)) utils::browseURL(file)
  invisible(file)
}

#' Browse codebook interactively
#' @param cb Codebook tibble.
#' @return `cb` invisibly.
#' @keywords internal
.browse_codebook <- function(cb) {
  if (requireNamespace("DT", quietly = TRUE)) {
    print(DT::datatable(
      cb,
      filter = "top", rownames = FALSE,
      options = list(pageLength = 25, scrollX = TRUE),
      caption = paste("LASI codebook -", nrow(cb), "variables")
    ))
  } else {
    utils::View(cb, title = "LASI codebook")
  }
  invisible(cb)
}

#' Assign a questionnaire-section topic label from prefix conventions
#'
#' @param variable Character vector of variable names.
#' @param table Character vector of table names.
#' @return Character vector of topic labels.
#' @keywords internal
.lasi_var_topic <- function(variable, table) {
  dplyr::case_when(
    table == "biomarker" ~ "Biomarker",
    table == "community" ~ "Community",
    table == "cv_memberfile" ~ "Cover screen",
    table == "cv_deathmemberfile" ~ "Mortality",
    table == "hh_roster" ~ "Household roster",
    startsWith(variable, "dm") ~ "Demographics",
    startsWith(variable, "ht") ~ "Health",
    startsWith(variable, "mh") ~ "Mental health",
    startsWith(variable, "fm") ~ "Family/Reproductive",
    startsWith(variable, "fs") ~ "Family/Social",
    startsWith(variable, "fo") ~ "Food/Nutrition",
    startsWith(variable, "bm") ~ "Biomarker",
    startsWith(variable, "we") ~ "Work/Employment",
    startsWith(variable, "in") ~ "Income/Pension",
    startsWith(variable, "ad") ~ "Assets/Debt",
    startsWith(variable, "co") ~ "Consumption",
    startsWith(variable, "ho") ~ "Housing",
    startsWith(variable, "hc") ~ "Health care",
    startsWith(variable, "cv") ~ "Cover screen",
    grepl(
      "^(hhid|prim_key|stateid|state|ssuid|residence|source|metrocity)",
      variable
    ) ~ "Identifiers",
    grepl("weight$", variable) ~ "Survey design",
    TRUE ~ "Other"
  )
}
