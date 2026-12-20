#' Classify age into groups appropriate for LASI (45+)
#'
#' @param age Numeric vector of ages.
#' @param breaks Age group boundaries. Default covers LASI's 45+ population in
#'   5-year intervals.
#' @param labels Optional character labels for each group.
#' @return Factor vector of age group labels.
#'
#' @examples
#' lasi_age_group(c(47, 55, 63, 72, 88))
#' @export
lasi_age_group <- function(age,
                           breaks = c(45, 50, 55, 60, 65, 70, 75, 80, Inf),
                           labels = NULL) {
  if (is.null(labels)) {
    n <- length(breaks)
    labels <- character(n - 1)
    for (i in seq_len(n - 1)) {
      if (is.infinite(breaks[i + 1])) {
        labels[i] <- paste0(breaks[i], "+")
      } else {
        labels[i] <- paste0(breaks[i], "-", breaks[i + 1] - 1)
      }
    }
  }
  cut(age,
    breaks = breaks, labels = labels,
    right = FALSE, include.lowest = TRUE
  )
}

#' Calculate BMI from height and weight
#'
#' @param height_cm Height in centimeters.
#' @param weight_kg Weight in kilograms.
#' @return Numeric vector of BMI values.
#'
#' @examples
#' lasi_bmi(165, 70)
#' @export
lasi_bmi <- function(height_cm, weight_kg) {
  height_m <- height_cm / 100
  weight_kg / (height_m^2)
}

#' Classify BMI into standard categories
#'
#' @param bmi Numeric vector of BMI values.
#' @return Factor with levels: Underweight, Normal, Overweight, Obese.
#'
#' @examples
#' lasi_bmi_category(c(17, 22, 27, 33))
#' @export
lasi_bmi_category <- function(bmi) {
  cut(
    bmi,
    breaks = c(-Inf, 18.5, 25, 30, Inf),
    labels = c("Underweight", "Normal", "Overweight", "Obese"),
    right  = FALSE
  )
}

#' Calculate waist-to-hip ratio
#'
#' @param waist Waist circumference (any unit, same as hip).
#' @param hip Hip circumference.
#' @return Numeric vector of waist-to-hip ratios.
#'
#' @examples
#' lasi_waist_hip_ratio(90, 100)
#' @export
lasi_waist_hip_ratio <- function(waist, hip) {
  waist / hip
}

#' Capitalize the first letter of each string
#'
#' Value labels from [lasi_decode()] may start with a lowercase letter while
#' [lasi_colours] keys start with a capital letter (`"Urban"`, `"Rural"`).
#' Matches `nfhs5_title_case()`.
#'
#' @param x Character vector.
#' @return Character vector with a capital first letter in each element.
#' @export
#'
#' @examples
#' lasi_title_case(c("urban", "rural"))
lasi_title_case <- function(x) {
  sub("^(\\w)", "\\U\\1", x, perl = TRUE)
}


#' Group a tbl by state
#'
#' Adds `stateid` to the grouping of a lazy or in-memory tbl. Call
#' `lasi_decode(con, stateid, table = "individual")` after `collect()` to add
#' state name labels.
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with `stateid` added to the grouping.
#'
#' @examples
#' \dontrun{
#' lasi_domain(con, "chronic_conditions", decode = FALSE) |>
#'   lasi_by_state() |>
#'   dplyr::summarise(
#'     pct_hypertension = mean(as.integer(ht002 == 1), na.rm = TRUE),
#'     n = dplyr::n()
#'   ) |>
#'   dplyr::collect()
#' }
#' @export
lasi_by_state <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(tbl, dplyr::across(dplyr::any_of(c(existing, "stateid"))))
}

#' Group a tbl by state and residence
#'
#' Adds `stateid` and `residence` to the grouping. Useful for state-level
#' urban/rural breakdowns.
#'
#' @param tbl A lazy `tbl_dbi` or collected data frame.
#' @return The same tbl with `stateid` and `residence` added to the grouping.
#' @export
lasi_by_state_residence <- function(tbl) {
  existing <- dplyr::group_vars(tbl)
  dplyr::group_by(
    tbl,
    dplyr::across(dplyr::any_of(c(existing, "stateid", "residence")))
  )
}

#' Variable manifest: all indicators with topic labels
#'
#' Returns one row per variable with its label and questionnaire section topic.
#'
#' @param con Connection from [lasi_connect()].
#' @param table Table name to restrict to, or `NULL` for all tables.
#' @return Tibble with columns `table_name`, `variable`, `variable_label`,
#'   `topic`.
#'
#' @examples
#' \dontrun{
#' manifest <- lasi_var_manifest(con)
#' dplyr::count(manifest, topic, sort = TRUE)
#' }
#' @export
lasi_var_manifest <- function(con, table = NULL) {
  q <- "SELECT table_name, variable, variable_label FROM labels.meta_variable_labels"
  params <- list()
  if (!is.null(table)) {
    q <- paste(q, "WHERE table_name = ?")
    params <- list(table)
  }
  q <- paste(q, "ORDER BY table_name, variable")
  df <- tibble::as_tibble(DBI::dbGetQuery(con, q, params = params))
  df$topic <- .lasi_var_topic(df$variable, df$table_name)
  dplyr::select(df, "table_name", "variable", "variable_label", "topic")
}

.sql_str <- function(x) gsub("'", "''", x, fixed = TRUE)

.lasi_con_valid <- function(con) {
  isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))
}

.lasi_list_raw_files <- function(dir) {
  files <- list.files(dir, pattern = "\\.(dta|sav)$", ignore.case = TRUE, recursive = TRUE, full.names = TRUE)
  files[!grepl("pilot", files, ignore.case = TRUE)]
}

.lasi_duckdb_settings <- function(con, memory_limit, temp_dir, threads) {
  if (!is.null(memory_limit)) DBI::dbExecute(con, sprintf("SET memory_limit = '%s'", .sql_str(memory_limit)))
  DBI::dbExecute(con, sprintf("SET temp_directory = '%s'", .sql_str(temp_dir)))
  if (!is.null(threads)) DBI::dbExecute(con, sprintf("SET threads = %d", as.integer(threads)))
  invisible(con)
}

# shared_home = FALSE keeps DuckDB out of ~/.duckdb (CRAN policy); older duckdb lacks it
.duckdb_drv <- function() {
  if ("shared_home" %in% names(formals(duckdb::duckdb))) {
    duckdb::duckdb(shared_home = FALSE)
  } else {
    duckdb::duckdb()
  }
}
