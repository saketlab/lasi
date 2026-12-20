.add_join_hint_col <- function(res) {
  tbls <- unique(res$table)
  hint <- vapply(tbls, function(tbl_name) {
    hints <- Filter(function(v) {
      spec <- LASI_JOINS[[v]]
      tbl_name %in% c(spec$left, spec$right)
    }, LASI_VIEW_NAMES)
    if (length(hints) == 0) tbl_name else paste(hints, collapse = ", ")
  }, character(1))
  res$join_hint <- unname(hint[match(res$table, tbls)])
  res
}


.lasi_labels_available <- function(con) {
  attr(con, "lasi_labels") %||% tryCatch(
    {
      DBI::dbGetQuery(con, "SELECT 1 FROM labels.meta_variable_labels LIMIT 1")
      TRUE
    },
    error = function(e) FALSE
  )
}


.lasi_check_fuzzy <- function(fuzzy, fuzzy_threshold, call = rlang::caller_env()) {
  if (!is.logical(fuzzy) || length(fuzzy) != 1L || is.na(fuzzy)) {
    cli::cli_abort("{.arg fuzzy} must be {.code TRUE} or {.code FALSE}.", call = call)
  }
  if (!is.numeric(fuzzy_threshold) || length(fuzzy_threshold) != 1L ||
    is.na(fuzzy_threshold) || fuzzy_threshold < 0 || fuzzy_threshold > 1) {
    cli::cli_abort("{.arg fuzzy_threshold} must be a number between 0 and 1.", call = call)
  }
}


.find_fuzzy <- function(con, keyword, table = NULL, threshold = 0.75) {
  if (!.lasi_labels_available(con)) {
    cli::cli_warn("labels.duckdb not available - run lasi_build() first.")
    return(tibble::tibble(
      variable = character(), table = character(),
      variable_label = character(), similarity = numeric(), join_hint = character()
    ))
  }

  table_filter <- if (!is.null(table)) "WHERE m.table_name = ?" else ""
  params <- if (!is.null(table)) list(keyword, table, threshold) else list(keyword, threshold)

  q <- sprintf(
    "WITH kw AS (SELECT lower(?) AS k)
     SELECT * FROM (
       SELECT m.table_name AS \"table\", m.variable, m.variable_label,
              GREATEST(
                jaro_winkler_similarity(lower(m.variable_label), kw.k),
                jaro_winkler_similarity(lower(m.variable),       kw.k),
                COALESCE((
                  SELECT MAX(jaro_winkler_similarity(tok, kw.k))
                  FROM UNNEST(regexp_split_to_array(lower(m.variable_label), '[^a-z0-9]+')) AS u(tok)
                  WHERE length(tok) > 0
                ), 0.0)
              ) AS similarity
       FROM labels.meta_variable_labels m, kw
       %s
     ) WHERE similarity >= ?
     ORDER BY similarity DESC, \"table\", variable",
    table_filter
  )

  res <- tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))
  res <- .add_join_hint_col(res)
  res[, c("variable", "table", "variable_label", "similarity", "join_hint")]
}


.resolve_view <- function(con, variables) {
  if (length(variables) == 0) {
    return(NULL)
  }

  vars_lower <- unique(tolower(variables))
  n_vars <- length(vars_lower)
  placeholders <- paste(rep("?", n_vars), collapse = ", ")

  q <- sprintf(
    "SELECT variable, table_name
     FROM labels.meta_variable_labels
     WHERE variable IN (%s)", placeholders
  )
  rows <- tryCatch(
    DBI::dbGetQuery(con, q, params = as.list(vars_lower)),
    error = function(e) NULL
  )
  if (is.null(rows) || nrow(rows) == 0) {
    return(NULL)
  }

  var_tables <- split(rows$table_name, rows$variable)
  if (length(var_tables) < length(vars_lower)) {
    return(NULL)
  }

  common <- Reduce(intersect, var_tables)
  if (length(common) >= 1) {
    return(common[1])
  }

  for (view_name in LASI_VIEW_NAMES) {
    spec <- LASI_JOINS[[view_name]]
    covers <- c(spec$left, spec$right)
    if (all(vapply(var_tables, function(tbls) any(tbls %in% covers), logical(1)))) {
      return(view_name)
    }
  }
  NULL
}


#' Search for variables by keyword
#'
#' Searches variable labels and names. Returns the variable's table, label, and
#' which pre-joined view covers it (`join_hint`).
#'
#' Set `fuzzy = TRUE` to match near-spellings using Jaro-Winkler similarity.
#'
#' @param con Connection from [lasi_connect()].
#' @param keyword Case-insensitive string to search.
#' @param table Table name to restrict the search.
#' @param fuzzy If `TRUE`, uses Jaro-Winkler similarity instead of substring
#'   matching.
#' @param fuzzy_threshold Minimum Jaro-Winkler score (0-1). Default `0.75`.
#'
#' @return Tibble with columns `variable`, `table`, `variable_label`,
#'   `join_hint` (plus `similarity` when `fuzzy = TRUE`).
#' @export
#'
#' @examples
#' \dontrun{
#' lasi_find(con, "diabetes")
#' lasi_find(con, "hypertnsion", fuzzy = TRUE) # typo still works
#' }
lasi_find <- function(con, keyword, table = NULL,
                      fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .lasi_check_fuzzy(fuzzy, fuzzy_threshold)
  if (!is.null(table) && .lasi_labels_available(con)) .lasi_check_label_table(con, table)
  if (fuzzy) {
    return(.find_fuzzy(con, keyword, table, fuzzy_threshold))
  }

  res <- tryCatch(
    lasi_search_vars(con, keyword, table = table),
    error = function(e) {
      cli::cli_warn("labels.duckdb not available - run lasi_build() first.")
      tibble::tibble(table_name = character(), variable = character(), variable_label = character())
    }
  )
  res <- dplyr::rename(res, table = "table_name")
  res <- .add_join_hint_col(res)
  res <- res[, c("variable", "table", "variable_label", "join_hint")]

  matched_domains <- grep(keyword, names(LASI_DOMAINS), ignore.case = TRUE, value = TRUE)
  if (length(matched_domains) > 0) {
    cli::cli_alert_info(
      "Tip: try {.code lasi_domain(con, {.val {matched_domains[1]}})} for a ready-to-analyse tbl."
    )
  }

  res
}


#' Cross-table lazy tbl from variable names
#'
#' Looks up which tables the requested variables live in, picks the correct
#' pre-joined view, and returns a lazy `tbl` selecting those columns.
#'
#' @param con Connection from [lasi_connect()].
#' @param variables Character vector of variable names (case-insensitive).
#' @param extra_vars Variables always included in the SELECT.
#'
#' @return Lazy `tbl_dbi` selecting the requested columns.
#' @export
#'
#' @examples
#' \dontrun{
#' # Individual age + biomarker height, auto-joined
#' lasi_cross(con, c("dm005", "bm067")) |>
#'   dplyr::filter(!is.na(bm067)) |>
#'   dplyr::collect()
#' }
lasi_cross <- function(con, variables, extra_vars = c("hhid", "stateid", "residence")) {
  all_vars <- unique(c(extra_vars, tolower(variables)))
  view_name <- .resolve_view(con, variables)

  if (is.null(view_name)) {
    cli::cli_abort(c(
      "x" = "Could not find a single view or table covering all variables: {.val {variables}}",
      "i" = "Use {.fn lasi_find} to check which tables those variables live in."
    ))
  }

  available_cols <- .lasi_fields(con, view_name)
  select_cols <- all_vars[all_vars %in% available_cols]
  missing <- all_vars[!all_vars %in% available_cols]
  if (length(missing) > 0) {
    cli::cli_warn("Variables not found in view {.val {view_name}}: {.val {missing}}")
  }

  .lasi_tbl(con, view_name) |>
    dplyr::select(dplyr::all_of(select_cols))
}
