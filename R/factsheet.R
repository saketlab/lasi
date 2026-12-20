.lasi_fs_meta <- function() {
  path <- system.file("extdata", "factsheet_indicators.csv", package = "lasi")
  tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE))
}


.lasi_fsi <- function(id, view, value, pop = TRUE, type = "pct") {
  list(
    id = as.integer(id),
    view = view,
    value = rlang::enexpr(value),
    pop = rlang::enexpr(pop),
    type = type
  )
}


.lasi_fs_defs <- function() {
  # guard every OR branch with !is.na(); FALSE OR NULL is NULL and drops respondents
  yes <- function(x) rlang::expr(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) == 1)
  ans12 <- function(x) rlang::expr(!is.na(!!rlang::sym(x)) & !!rlang::sym(x) %in% c(1, 2))
  any_expr <- function(xs, fn) rlang::call2("(", Reduce(function(a, b) rlang::expr(!!a | !!b), lapply(xs, fn)))

  cvd_cols <- c("ht002", "ht006", "ht007")
  adl_cols <- paste0("ht40", 1:6)
  iadl_cols <- paste0("ht4", sprintf("%02d", 7:13))

  bmi_expr <- quote(bm071 / ((bm067 / 100.0) * (bm067 / 100.0)))
  bmi_pop <- quote(!is.na(bm067) & !is.na(bm071) & bm067 > 80 & bm067 < 250 & bm071 > 20 & bm071 < 250)

  grip_l <- quote(ifelse(!is.na(bm028) & !is.na(bm030), (bm028 + bm030) / 2.0, ifelse(!is.na(bm028), bm028, bm030)))
  grip_r <- quote(ifelse(!is.na(bm029) & !is.na(bm031), (bm029 + bm031) / 2.0, ifelse(!is.na(bm029), bm029, bm031)))
  grip_val <- rlang::expr(ifelse(bm026 == 2, !!grip_l, !!grip_r))

  defs <- list(
    .lasi_fsi(39, "individual", (!is.na(dm006) & dm006 == 1 & !is.na(dm007) & dm007 >= 5) | (!is.na(dm009) & dm009 == 3), dm006 %in% c(1, 2)),
    .lasi_fsi(40, "individual", dm006 == 2, dm006 %in% c(1, 2)),
    .lasi_fsi(43, "individual", !is.na(dm006) & dm006 == 1 & !is.na(dm007) & dm007 >= 10, dm006 %in% c(1, 2)),
    .lasi_fsi(44, "individual", dm021 == 1, !is.na(dm021) & dm021 %in% 1:7),
    .lasi_fsi(45, "individual", dm021 == 2, !is.na(dm021) & dm021 %in% 1:7),
    .lasi_fsi(46, "individual", we001 == 1, we001 %in% c(1, 2)),
    .lasi_fsi(47, "individual", (!is.na(we001) & we001 == 1 & !is.na(we004) & we004 == 1) | (!is.na(we005) & we005 == 1), we001 %in% c(1, 2)),
    .lasi_fsi(58, "individual", !is.na(we402) & we402 == 1, !is.na(we001) & we001 == 1),
    .lasi_fsi(89, "individual", !!any_expr(cvd_cols, yes), !!any_expr(cvd_cols, ans12)),
    .lasi_fsi(90, "individual", ht002 == 1, ht002 %in% c(1, 2)),
    .lasi_fsi(91, "individual", ht006 == 1, ht006 %in% c(1, 2)),
    .lasi_fsi(92, "individual", ht007 == 1, ht007 %in% c(1, 2)),
    .lasi_fsi(93, "individual", ht003 == 1, ht003 %in% c(1, 2)),
    .lasi_fsi(94, "individual", ht010 == 1, ht010 %in% c(1, 2)),
    .lasi_fsi(96, "individual", ht005 == 1, ht005 %in% c(1, 2)),
    .lasi_fsi(99, "individual", ht008 == 1, ht008 %in% c(1, 2)),
    .lasi_fsi(102, "individual", ht009 == 1, ht009 %in% c(1, 2)),
    .lasi_fsi(107, "individual", ht004 == 1, ht004 %in% c(1, 2)),
    .lasi_fsi(147, "individual", !!any_expr(adl_cols, yes), !!any_expr(adl_cols, ans12)),
    .lasi_fsi(148, "individual", !!any_expr(iadl_cols, yes), !!any_expr(iadl_cols, ans12)),
    .lasi_fsi(158, "individual_biomarker", bm017 >= 140 | bm018 >= 90, !is.na(bm017) & !is.na(bm018) & bm017 > 40 & bm017 < 300 & bm018 > 20 & bm018 < 200),
    .lasi_fsi(169, "individual_biomarker", (!!bmi_expr) < 18.5, !!bmi_pop),
    .lasi_fsi(170, "individual_biomarker", (!!bmi_expr) >= 25.0 & (!!bmi_expr) < 30.0, !!bmi_pop),
    .lasi_fsi(171, "individual_biomarker", (!!bmi_expr) >= 30.0, !!bmi_pop),
    .lasi_fsi(172, "individual_biomarker", (!is.na(dm003) & dm003 == 1 & bm076 >= 102) | (!is.na(dm003) & dm003 == 2 & bm076 >= 88), dm003 %in% c(1, 2) & !is.na(bm076) & bm076 > 30 & bm076 < 200),
    .lasi_fsi(173, "individual_biomarker", (!is.na(dm003) & dm003 == 1 & (bm076 / bm079) >= 0.90) | (!is.na(dm003) & dm003 == 2 & (bm076 / bm079) >= 0.85), dm003 %in% c(1, 2) & !is.na(bm076) & !is.na(bm079) & bm076 > 30 & bm076 < 200 & bm079 > 30 & bm079 < 200),
    .lasi_fsi(174, "individual_biomarker", !!grip_val, bm026 %in% c(1, 2) & !is.na(!!grip_val) & (!!grip_val) > 0 & (!!grip_val) < 100, type = "mean"),
    .lasi_fsi(175, "individual", !is.na(hc202) & hc202 > 0, TRUE),
    .lasi_fsi(178, "individual", !is.na(hc302) & hc302 > 0, TRUE),
    .lasi_fsi(192, "individual", hc102 == 1, hc102 %in% c(1, 2))
  )
  names(defs) <- vapply(defs, function(d) as.character(d$id), character(1))
  defs
}

utils::globalVariables(unique(unlist(lapply(.lasi_fs_defs(), function(d) c(all.vars(d$value), all.vars(d$pop))))))


# "90" is fact sheet number 90
.lasi_fs_number <- function(x) {
  if (is.character(x) && length(x) == 1L && grepl("^[0-9]{1,9}$", x)) as.integer(x) else x
}


.lasi_fs_resolve <- function(indicators) {
  meta <- .lasi_fs_meta()
  defs <- .lasi_fs_defs()
  if (is.null(indicators)) {
    return(defs)
  }
  ids <- integer(length(indicators))
  for (i in seq_along(indicators)) {
    x <- .lasi_fs_number(indicators[[i]])
    if (is.numeric(x)) {
      hit <- meta$indicator[meta$indicator == as.integer(x)]
      if (!length(hit)) cli::cli_abort("Unknown LASI fact sheet indicator number {.val {x}}.")
      ids[[i]] <- hit[[1]]
    } else if (is.character(x)) {
      hit <- meta$indicator[tolower(meta$name) == tolower(x)]
      if (!length(hit)) {
        close <- meta$name[which.min(utils::adist(tolower(x), tolower(meta$name)))]
        cli::cli_abort(c(
          "x" = "Unknown LASI fact sheet indicator {.val {x}}.",
          "i" = "Did you mean {.val {close}}? Run {.fn lasi_factsheet_indicators} to see all supported indicators."
        ))
      }
      ids[[i]] <- hit[[1]]
    } else {
      cli::cli_abort("{.arg indicators} must be indicator names (character) or fact sheet numbers (numeric).")
    }
  }
  defs[as.character(unique(ids))]
}


#' List LASI Wave 1 India Fact Sheet indicators supported by `lasi_factsheet()`
#'
#' Returns the catalog of LASI Wave 1 (2017-18) India Fact Sheet indicators
#' implemented in [lasi_factsheet()], with their official fact sheet serial
#' numbers, short names, topics, backing view, and reproduction notes.
#'
#' @param topic Optional topic name (case-insensitive) to filter by, e.g.
#'   `"Chronic diseases"` or `"Biomarkers"`. Default `NULL` returns all topics.
#' @param search Optional keyword (case-insensitive) to search across `name`,
#'   `topic`, and `label`. Default `NULL`.
#' @param fuzzy If `TRUE`, `search` also matches near-spellings. The best match
#'   is first.
#' @param fuzzy_threshold Minimum similarity (0-1) for `fuzzy = TRUE`.
#' @return A tibble with columns `indicator`, `name`, `topic`, `label`,
#'   `source_view`, `type`, `status`, `note` (plus `similarity` when
#'   `fuzzy = TRUE`).
#' @seealso [lasi_factsheet()], [lasi_explain()], [lasi_download_factsheet()]
#' @examples
#' lasi_factsheet_indicators()
#' lasi_factsheet_indicators(topic = "Biomarkers")
#' lasi_factsheet_indicators(search = "hypertension")
#' lasi_factsheet_indicators(search = "hypertnsion", fuzzy = TRUE)
#' @export
lasi_factsheet_indicators <- function(topic = NULL, search = NULL,
                                      fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .lasi_check_fuzzy(fuzzy, fuzzy_threshold)
  out <- .lasi_fs_meta()
  if (!is.null(topic)) {
    if (!is.character(topic) || length(topic) != 1L || is.na(topic) || !nzchar(topic)) {
      cli::cli_abort("{.arg topic} must be a single non-empty string.")
    }
    topics <- unique(out$topic)
    hit <- tolower(topics) == tolower(topic)
    if (!any(hit)) {
      cli::cli_abort(c(
        "x" = "Unknown topic {.val {topic}}.",
        "i" = "Available topics: {.val {topics}}"
      ))
    }
    out <- out[tolower(out$topic) == tolower(topic), , drop = FALSE]
  }
  if (!is.null(search)) {
    if (!is.character(search) || length(search) != 1L || is.na(search) || !nzchar(search)) {
      cli::cli_abort("{.arg search} must be a single non-empty string.")
    }
    if (fuzzy) {
      out$similarity <- .lasi_fuzzy_score(search, out$name, out$label, out$topic)
      out <- out[out$similarity >= fuzzy_threshold, , drop = FALSE]
      out <- out[order(-out$similarity, out$indicator), , drop = FALSE]
    } else {
      hay <- paste(out$name, out$topic, out$label)
      out <- out[grepl(tolower(search), tolower(hay), fixed = TRUE), , drop = FALSE]
    }
  }
  out
}


#' Reproduce LASI Wave 1 India Fact Sheet indicators in DuckDB
#'
#' Calculates survey-weighted LASI Wave 1 (2017-18) India Fact Sheet indicators
#' directly in DuckDB, matching the published breakdowns in
#' `LASI_W1_Factsheet_INDIA.pdf`: Total, Age (`45-59`, `60+`), Sex (`Male`,
#' `Female`), and Residence (`Rural`, `Urban`), at either the national
#' (`level = "india"`, using `indiaindividualweight`) or state
#' (`level = "state"`, using `stateindividualweight`) level.
#'
#' @param con Connection from [lasi_connect()].
#' @param level `"india"` (default, uses `indiaindividualweight`) or `"state"`
#'   (uses `stateindividualweight` and includes `stateid`).
#' @param by Character vector of breakdowns to compute. Any subset of
#'   `c("total", "age_group", "sex", "residence")`. Default computes all four
#'   breakdowns shown in the official LASI Wave 1 India Fact Sheet.
#' @param indicators Optional indicator names (such as
#'   `"hypertension_diagnosed"`, `"measured_hypertension"`) or official fact
#'   sheet numbers (`39`..`192`). Default `NULL` computes all indicators whose
#'   backing view is available in `con`.
#' @param topic Optional topic name from [lasi_factsheet_indicators()]. Ignored
#'   if `indicators` is given.
#' @return A tibble with columns `indicator`, `name`, `topic`, `label`,
#'   `stateid` (when `level = "state"`), `by`, `group`, `value`, and `n`.
#' @seealso [lasi_factsheet_indicators()], [lasi_explain()],
#'   [lasi_download_factsheet()]
#' @examples
#' \dontrun{
#' con <- lasi_connect("~/data/lasi")
#' lasi_factsheet(con, indicators = c("hypertension_diagnosed", "diabetes_diagnosed"))
#' lasi_disconnect(con)
#' }
#' @export
lasi_factsheet <- function(con,
                           level = c("india", "state"),
                           by = c("total", "age_group", "sex", "residence"),
                           indicators = NULL,
                           topic = NULL) {
  level <- match.arg(level)
  by <- rlang::arg_match(by, c("total", "age_group", "sex", "residence"), multiple = TRUE)

  if (is.null(indicators) && !is.null(topic)) {
    indicators <- lasi_factsheet_indicators(topic = topic)$indicator
  }
  defs <- .lasi_fs_resolve(indicators)
  meta <- .lasi_fs_meta()

  avail_tbls <- c(lasi_tables(con), lasi_views(con))
  views_needed <- unique(vapply(defs, `[[`, character(1), "view"))
  missing_views <- setdiff(views_needed, avail_tbls)
  if (length(missing_views) > 0) {
    if (!is.null(indicators)) {
      cli::cli_abort(c(
        "x" = "Requested indicator(s) need table/view {.val {missing_views}}, which is not available in {.arg con}.",
        "i" = "Available tables/views: {.val {avail_tbls}}."
      ))
    }
    cli::cli_warn("Skipping indicators needing unavailable view{?s} {.val {missing_views}}.")
    defs <- Filter(function(d) d$view %in% avail_tbls, defs)
  }

  w_col <- if (level == "india") "indiaindividualweight" else "stateindividualweight"
  by_view <- split(defs, vapply(defs, `[[`, character(1), "view"))

  parts <- list()
  for (vw in names(by_view)) {
    vdefs <- by_view[[vw]]
    avail_cols <- .lasi_fields(con, vw)
    if (!w_col %in% avail_cols) {
      cli::cli_abort("Weight column {.code {w_col}} not found in {.val {vw}}.")
    }
    keep <- vapply(vdefs, function(d) {
      all(c(all.vars(d$value), all.vars(d$pop)) %in% avail_cols)
    }, logical(1))
    if (!all(keep)) {
      dropped <- vapply(vdefs[!keep], function(d) meta$name[meta$indicator == d$id][[1]], character(1))
      if (!is.null(indicators)) {
        cli::cli_abort("Missing required columns in {.val {vw}} for indicator{?s}: {.val {dropped}}.")
      }
      cli::cli_warn("Skipping indicator{?s} with absent columns in {.val {vw}}: {.val {dropped}}.")
      vdefs <- vdefs[keep]
    }
    if (!length(vdefs)) next

    src <- dbplyr::sql_render(.lasi_tbl(con, vw), con)
    has_age <- "dm005" %in% avail_cols
    has_sex <- "dm003" %in% avail_cols
    has_res <- "residence" %in% avail_cols
    has_st <- "stateid" %in% avail_cols

    grp_cols <- list(
      stateid = if (level == "state" && has_st) rlang::sym("stateid") else rlang::expr(as.integer(NA)),
      age_grp = if (has_age) rlang::expr(ifelse(dm005 >= 60, "60+", "45-59")) else rlang::expr(as.character(NA)),
      sex_grp = if (has_sex) rlang::expr(ifelse(dm003 == 1, "Male", ifelse(dm003 == 2, "Female", NA_character_))) else rlang::expr(as.character(NA)),
      res_grp = if (has_res) rlang::expr(ifelse(residence == 1, "Rural", ifelse(residence == 2, "Urban", NA_character_))) else rlang::expr(as.character(NA)),
      wt = rlang::expr(as.numeric(!!rlang::sym(w_col)))
    )

    val_exprs <- lapply(vdefs, function(d) {
      if (d$type == "mean") {
        rlang::expr(ifelse(!!d$pop, as.numeric(!!d$value), NA_real_))
      } else {
        rlang::expr(ifelse(!!d$pop, as.numeric(as.integer(!!d$value)), NA_real_))
      }
    })
    names(val_exprs) <- paste0("v_", names(vdefs))

    stat_exprs <- list()
    for (id in names(vdefs)) {
      vsym <- rlang::sym(paste0("v_", id))
      stat_exprs[[paste0("num_", id)]] <- rlang::expr(sum(ifelse(is.na(!!vsym) | is.na(wt), 0.0, wt * !!vsym), na.rm = TRUE))
      stat_exprs[[paste0("den_", id)]] <- rlang::expr(sum(ifelse(is.na(!!vsym) | is.na(wt), 0.0, wt), na.rm = TRUE))
      stat_exprs[[paste0("n_", id)]] <- rlang::expr(sum(ifelse(is.na(!!vsym) | is.na(wt), 0L, 1L), na.rm = TRUE))
    }

    sel_sql <- function(exprs) {
      paste(
        dbplyr::translate_sql_(unname(exprs), con, window = FALSE),
        "AS",
        DBI::dbQuoteIdentifier(con, names(exprs)),
        collapse = ",\n"
      )
    }

    keys <- c("stateid", "age_grp", "sex_grp", "res_grp")
    sql <- sprintf(
      "SELECT %1$s, %2$s FROM (SELECT %3$s FROM (%4$s) src) q GROUP BY %1$s",
      paste(keys, collapse = ", "),
      sel_sql(stat_exprs),
      sel_sql(c(grp_cols, val_exprs)),
      src
    )
    cells <- DBI::dbGetQuery(con, sql)

    agg_one <- function(by_name, col_key) {
      gcols <- c(if (level == "state") "stateid", col_key)
      sub <- if (!is.null(col_key)) cells[!is.na(cells[[col_key]]), , drop = FALSE] else cells
      if (!nrow(sub)) {
        return(NULL)
      }
      stat_cols <- grep("^(num|den|n)_", names(sub), value = TRUE)
      agg <- if (length(gcols)) {
        dplyr::summarise(sub, dplyr::across(dplyr::all_of(stat_cols), sum), .by = dplyr::all_of(gcols))
      } else {
        dplyr::summarise(sub, dplyr::across(dplyr::all_of(stat_cols), sum))
      }
      dplyr::bind_rows(lapply(vdefs, function(d) {
        id <- as.character(d$id)
        scale <- if (d$type == "pct") 100 else 1
        out <- tibble::tibble(
          indicator = as.integer(d$id),
          by = by_name,
          group = if (is.null(col_key)) rep("Total", nrow(agg)) else as.character(agg[[col_key]]),
          value = scale * agg[[paste0("num_", id)]] / agg[[paste0("den_", id)]],
          n = as.integer(agg[[paste0("n_", id)]])
        )
        if (level == "state") out$stateid <- agg$stateid
        out[out$n > 0, , drop = FALSE]
      }))
    }

    map_by <- list(total = NULL, age_group = "age_grp", sex = "sex_grp", residence = "res_grp")
    for (b in by) {
      res_b <- agg_one(b, map_by[[b]])
      if (!is.null(res_b) && nrow(res_b)) parts[[length(parts) + 1L]] <- res_b
    }
  }

  if (!length(parts)) {
    cli::cli_abort("No fact sheet estimates could be computed from the tables in {.arg con}.")
  }
  res <- dplyr::bind_rows(parts)
  idx <- match(res$indicator, meta$indicator)
  res$name <- meta$name[idx]
  res$topic <- meta$topic[idx]
  res$label <- meta$label[idx]
  cols_order <- c("indicator", "name", "topic", "label", if (level == "state") "stateid", "by", "group", "value", "n")
  res <- tibble::as_tibble(res[, cols_order, drop = FALSE])
  res[order(res$indicator, match(res$by, c("age_group", "sex", "residence", "total")), res$group), , drop = FALSE]
}


#' Explain how a LASI Wave 1 Fact Sheet indicator is calculated
#'
#' Shows the source table/view, survey weights, numerator expression, and
#' denominator filter for any indicator in [lasi_factsheet_indicators()]. When
#' `con` is supplied, also computes the India weighted estimate and unweighted
#' sample count.
#'
#' @param indicator Indicator short name (e.g. `"hypertension_diagnosed"`) or
#'   fact sheet serial number (e.g. `90`).
#' @param con Optional connection from [lasi_connect()] to compute live sample
#'   size and weighted India estimate.
#' @return An object of class `"lasi_explain"`.
#' @seealso [lasi_factsheet()], [lasi_factsheet_indicators()]
#' @examples
#' lasi_explain("hypertension_diagnosed")
#' lasi_explain("measured_hypertension")
#' @export
lasi_explain <- function(indicator, con = NULL) {
  defs <- .lasi_fs_resolve(indicator)
  if (length(defs) != 1L) {
    cli::cli_abort("{.arg indicator} must identify a single indicator.")
  }
  d <- defs[[1]]
  meta <- .lasi_fs_meta()
  m <- meta[meta$indicator == d$id, , drop = FALSE]

  pub_path <- system.file("extdata", "factsheet_published.csv", package = "lasi")
  pub_val <- NA_real_
  if (nzchar(pub_path) && file.exists(pub_path)) {
    pub <- utils::read.csv(pub_path, stringsAsFactors = FALSE)
    hit <- pub$published[pub$indicator == d$id & pub$by == "total"]
    if (length(hit)) pub_val <- hit[[1]]
  }

  val <- NA_real_
  n_obs <- NA_integer_
  if (!is.null(con)) {
    live <- lasi_factsheet(con, level = "india", by = "total", indicators = d$id)
    if (nrow(live) == 1L) {
      val <- live$value[[1]]
      n_obs <- live$n[[1]]
    }
  }

  structure(
    list(
      indicator = d$id,
      name = m$name[[1]],
      topic = m$topic[[1]],
      label = m$label[[1]],
      view = d$view,
      type = d$type,
      status = m$status[[1]],
      note = m$note[[1]],
      value_expr = paste(deparse(d$value, width.cutoff = 500L), collapse = " "),
      pop_expr = paste(deparse(d$pop, width.cutoff = 500L), collapse = " "),
      published_india = pub_val,
      value = val,
      n = n_obs
    ),
    class = "lasi_explain"
  )
}


#' @export
format.lasi_explain <- function(x, ...) {
  unit <- if (x$type == "pct") "%" else ""
  lines <- c(
    sprintf("-- %s (LASI Wave 1 Fact Sheet #%d) --", x$name, x$indicator),
    x$label,
    sprintf("Topic: %s | Source view: %s | Weights: indiaindividualweight / stateindividualweight", x$topic, x$view),
    sprintf("Numerator:  %s", x$value_expr),
    sprintf("Population: %s", x$pop_expr)
  )
  if (!is.na(x$published_india)) {
    lines <- c(lines, sprintf("Published India total: %.1f%s", x$published_india, unit))
  }
  if (!is.na(x$value)) {
    lines <- c(lines, sprintf("Computed India total:  %.1f%s (weighted, n = %s)", x$value, unit, format(x$n, big.mark = ",")))
  }
  if (nzchar(x$note)) {
    lines <- c(lines, paste0("Note: ", x$note))
  }
  lines
}


#' @export
print.lasi_explain <- function(x, ...) {
  cli::cat_line(format(x))
  invisible(x)
}
