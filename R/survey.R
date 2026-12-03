#' Create a survey design from LASI data
#'
#' Wraps [survey::svydesign()] with the correct configuration for LASI:
#' stratified multistage cluster sampling with PSU IDs (`ssuid`) nested within
#' `stateid` x `residence` strata (`nest = TRUE`).
#'
#' Pass a collected data frame (run [dplyr::collect()] first if you have a lazy
#' table from [lasi_table()] or [lasi_domain()]).
#'
#' ## Design variables
#'
#' * `ssuid`: primary sampling unit (Secondary Sampling Unit / PSU).
#' * `stateid` x `residence`: sampling stratum.
#' * Weight columns vary by table level:
#'   - Individual: `indiaindividualweight` (India) / `stateindividualweight` (State)
#'   - Household: `indiahhweight` / `statehhweight`
#'   - CV: `cv_indiaweight` / `cv_stateweight`
#'   - DBS: `indiadbsweight` / `statedbsweight`
#'   - Spirometry: `indiaspiroweight` / `statespiroweight`
#'
#' ## Lonely PSUs
#'
#' Some LASI strata have only one PSU. Set
#' `options(survey.lonely.psu = "adjust")` before estimating variances.
#'
#' @param df A collected data frame with columns `ssuid`, `stateid`, `residence`,
#'   and a weight column.
#' @param weight_level One of `"india"` (default) or `"state"`. Determines
#'   which weight column to use when `weight` is `NULL`.
#' @param weight Optional explicit weight column name (overrides
#'   `weight_level`).
#'
#' @return A [survey::svydesign] object.
#' @seealso [lasi_svyby()], [lasi_weighted_mean()], [lasi_domain()]
#' @export
#'
#' @examples
#' \dontrun{
#' options(survey.lonely.psu = "adjust")
#' chronic <- lasi_domain(con, "chronic_conditions", decode = FALSE) |>
#'   dplyr::filter(!is.na(ht002)) |>
#'   dplyr::collect()
#'
#' design <- lasi_svydesign(chronic, weight_level = "india")
#' survey::svymean(~ I(ht002 == 1), design, na.rm = TRUE)
#' }
lasi_svydesign <- function(df, weight_level = c("india", "state"), weight = NULL) {
  rlang::check_installed("survey", reason = "for survey-weighted analysis")
  weight_level <- match.arg(weight_level)

  if (inherits(df, "tbl_lazy")) {
    cli::cli_abort(c(
      "x" = "{.arg df} is a lazy DuckDB table, not an in-memory data frame.",
      "i" = "Call {.code dplyr::collect()} first (filter and select the columns you need before collecting)."
    ))
  }

  needed <- c("ssuid", "stateid", "residence")
  missing_cols <- needed[!needed %in% names(df)]
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "x" = "Column{?s} not found in {.arg df}: {.val {missing_cols}}.",
      "i" = "All {.fn lasi_domain} results include these columns.",
      "i" = "For {.fn lasi_table} queries, add {.code select(..., ssuid, stateid, residence)}."
    ))
  }

  weight_col <- if (!is.null(weight)) {
    if (!weight %in% names(df)) {
      cli::cli_abort("Weight column {.val {weight}} not found in {.arg df}.")
    }
    weight
  } else {
    .detect_weight_col(df, weight_level)
  }

  design_cols <- c("ssuid", "stateid", "residence", weight_col)
  has_na <- design_cols[vapply(design_cols, function(col) anyNA(df[[col]]), logical(1))]
  if (length(has_na) > 0) {
    cli::cli_abort(c(
      "x" = "Survey design column{?s} contain {.code NA}: {.val {has_na}}.",
      "i" = "Filter out missing weights or cluster IDs first, for example {.code dplyr::filter(!is.na({has_na[1]}))}."
    ))
  }

  df$.lasi_stratum <- paste(df$stateid, df$residence, sep = ".")

  if (!.lasi_lonely_psu_chosen()) {
    cli::cli_inform(c(
      "i" = "Tip: some LASI strata have a single PSU; set {.code options(survey.lonely.psu = \"adjust\")} if variance calls report a lonely PSU."
    ), .frequency = "once", .frequency_id = "lasi_lonely_psu")
  }

  des <- survey::svydesign(
    ids     = ~ssuid,
    strata  = ~.lasi_stratum,
    weights = stats::as.formula(paste0("~", weight_col)),
    data    = df,
    nest    = TRUE
  )
  attr(des, "lasi_design_state") <- list(
    weight_level = weight_level,
    weight = weight_col,
    psu = "ssuid",
    strata = "stateid x residence",
    lonely_psu_option = getOption("survey.lonely.psu", "fail")
  )
  des
}


.detect_weight_col <- function(df, weight_level) {
  india_candidates <- c(
    "indiaindividualweight", "indiahhweight", "cv_indiaweight",
    "indiadbsweight", "indiaspiroweight"
  )
  state_candidates <- c(
    "stateindividualweight", "statehhweight", "cv_stateweight",
    "statedbsweight", "statespiroweight"
  )

  candidates <- if (weight_level == "india") india_candidates else state_candidates
  found <- candidates[candidates %in% names(df)]

  if (length(found) == 0) {
    cli::cli_abort(c(
      "x" = "No {weight_level}-level weight column found in {.arg df}.",
      "i" = "Expected one of: {.val {candidates}}.",
      "i" = "All {.fn lasi_domain} results include weight columns."
    ))
  }

  found[[1]]
}


.lasi_lonely_psu_chosen <- function() {
  !identical(getOption("survey.lonely.psu", "fail"), "fail")
}


#' Survey-weighted estimates by group with 95% confidence intervals
#'
#' Wraps [survey::svyby()] with [survey::svymean()] and computes 95% Wald
#' confidence intervals, matching `nfhs1_svyby()` through `nfhs5_svyby()`.
#' Supports one or more numeric outcome columns (`~ htn + diabetes`). For strata
#' with a single PSU, temporarily applies `survey.lonely.psu = "adjust"` unless
#' you have already chosen an option.
#'
#' @param design Survey design from [lasi_svydesign()].
#' @param formula One-sided formula of bare numeric column name(s), e.g.
#'   `~hypertension` or `~ hypertension + diabetes`.
#' @param by One-sided grouping formula, e.g. `~stateid` or `~residence`.
#' @param scale Multiplier applied to estimates, SEs, and CIs. Default `100`
#'   for percentages; use `1` for continuous outcomes.
#' @param ... Additional arguments passed to [survey::svyby()].
#' @return A tibble with grouping column(s), then `<var>`, `se_<var>`,
#'   `<var>_low`, and `<var>_high` for each outcome.
#' @seealso [lasi_svydesign()], [lasi_weighted_mean()]
#' @export
lasi_svyby <- function(design, formula, by, scale = 100, ...) {
  rlang::check_installed("survey", reason = "for survey-weighted grouped summaries")
  vars <- all.vars(formula)
  if (!length(vars) || !identical(labels(stats::terms(formula)), vars)) {
    cli::cli_abort(c(
      "x" = "{.arg formula} must contain only bare column names, such as {.code ~hypertension} or {.code ~ htn + diabetes}.",
      "i" = "Create binary columns with {.fn dplyr::mutate} before calling {.fn lasi_svydesign}."
    ))
  }
  by_vars <- all.vars(by)
  if (!.lasi_lonely_psu_chosen()) {
    old <- options(survey.lonely.psu = "adjust")
    on.exit(options(old), add = TRUE)
  }
  res <- as.data.frame(
    survey::svyby(formula, by, design, survey::svymean, na.rm = TRUE, na.rm.by = TRUE, keep.names = FALSE, ...)
  )
  se_cols <- setdiff(names(res), c(by_vars, vars))
  if (!all(vars %in% names(res)) || length(se_cols) != length(vars)) {
    cli::cli_abort("Outcomes in {.arg formula} must be numeric columns, not factors.")
  }

  out <- tibble::as_tibble(res[by_vars])
  for (i in seq_along(vars)) {
    v <- vars[[i]]
    est <- res[[v]] * scale
    se <- res[[se_cols[[i]]]] * scale
    out[[v]] <- est
    out[[paste0("se_", v)]] <- se
    out[[paste0(v, "_low")]] <- est - 1.96 * se
    out[[paste0(v, "_high")]] <- est + 1.96 * se
  }
  out
}


#' Fast survey-weighted mean in DuckDB or in memory
#'
#' Computes weighted point estimates directly in DuckDB (on a lazy `tbl_dbi`)
#' or on an in-memory data frame. Rows where the outcome or weight is `NA` are
#' excluded from the denominator.
#'
#' @param tbl A lazy `tbl_dbi` or data frame with a LASI weight column.
#' @param ... Named or unnamed expressions to average, e.g. `htn = ht002 == 1`.
#' @param by Optional character vector of grouping columns.
#' @param weight Optional weight column name. If `NULL`, auto-detects using
#'   `weight_level`.
#' @param weight_level `"india"` (default) or `"state"`.
#' @param scale Multiplier applied to means (e.g. `100` for percentages).
#'   Default `1`.
#' @return A collected tibble with grouping columns (if any), weighted means,
#'   and unweighted row count `n`.
#' @seealso [lasi_svydesign()], [lasi_svyby()]
#' @export
lasi_weighted_mean <- function(tbl, ..., by = NULL, weight = NULL,
                               weight_level = c("india", "state"), scale = 1) {
  weight_level <- match.arg(weight_level)
  cols <- colnames(tbl)
  w_col <- weight %||% .detect_weight_col(stats::setNames(as.list(cols), cols), weight_level)
  if (!w_col %in% cols) {
    cli::cli_abort("Weight column {.val {w_col}} not found in {.arg tbl}.")
  }
  dots <- rlang::enquos(..., .named = TRUE)
  if (length(dots) == 0L) {
    cli::cli_abort("Supply at least one expression to average.")
  }

  w_sym <- rlang::sym(w_col)
  sum_exprs <- lapply(dots, function(q) {
    e <- rlang::get_expr(q)
    rlang::expr(
      !!scale *
        sum(ifelse(is.na(!!e) | is.na(!!w_sym), 0, as.numeric(!!e) * as.numeric(!!w_sym)), na.rm = TRUE) /
        sum(ifelse(is.na(!!e) | is.na(!!w_sym), 0, as.numeric(!!w_sym)), na.rm = TRUE)
    )
  })
  sum_exprs$n <- rlang::expr(dplyr::n())

  if (!is.null(by)) {
    tbl <- dplyr::group_by(tbl, dplyr::across(dplyr::all_of(by)))
  }
  res <- dplyr::summarise(tbl, !!!sum_exprs, .groups = "drop")
  dplyr::collect(res)
}
