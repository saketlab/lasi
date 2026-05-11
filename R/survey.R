#' Create a survey design from LASI data
#'
#' Wraps [survey::svydesign()] with the correct configuration for LASI:
#' stratified two-stage cluster sampling with PSU IDs nested within strata.
#'
#' The data frame must contain `ssuid` (PSU), `stateid`, `residence`, and a
#' weight column. All [lasi_domain()] results include these columns.
#'
#' ## Design variables
#'
#' * `ssuid`: primary sampling unit (Secondary Sampling Unit / PSU).
#' * `stateid` x `residence`: sampling stratum (constructed as interaction).
#' * Weight columns vary by table level:
#'   - Individual: `stateindividualweight` / `indiaindividualweight`
#'   - Household: `statehhweight` / `indiahhweight`
#'   - CV: `cv_stateweight` / `cv_indiaweight`
#'   - DBS: `statedbsweight` / `indiadbsweight`
#'   - Spirometry: `statespiroweight` / `indiaspiroweight`
#'
#' `nest = TRUE` is required because PSU IDs may restart within each stratum.
#'
#' ## Lonely PSUs
#'
#' Some LASI strata have only one PSU. This function sets
#' `options(survey.lonely.psu = "adjust")` so variance estimation does not
#' fail on single-PSU strata.
#'
#' @param df A collected data frame with columns `ssuid`, `stateid`, `residence`,
#'   and a weight column. Typically the result of [lasi_domain()] or
#'   [lasi_table()] followed by [dplyr::collect()].
#' @param weight_level One of `"india"` (default) or `"state"`. Determines
#'   which weight column to use.
#'
#' @return A [survey::svydesign] object.
#' @export
#'
#' @examples
#' \dontrun{
#' chronic <- lasi_domain(con, "chronic_conditions", decode = FALSE) |>
#'   dplyr::filter(!is.na(ht201)) |>
#'   dplyr::collect()
#'
#' design <- lasi_svydesign(chronic, weight_level = "india")
#' survey::svymean(~ I(ht201 == 1), design, na.rm = TRUE)
#' }
lasi_svydesign <- function(df, weight_level = c("india", "state")) {
  rlang::check_installed("survey", reason = "for survey-weighted analysis")
  weight_level <- match.arg(weight_level)

  needed <- c("ssuid", "stateid", "residence")
  missing_cols <- needed[!needed %in% names(df)]
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "x" = "Column{?s} not found in {.arg df}: {.val {missing_cols}}.",
      "i" = "All {.fn lasi_domain} results include these columns.",
      "i" = "For {.fn lasi_table} queries, add {.code select(..., ssuid, stateid, residence)}."
    ))
  }

  weight_col <- .detect_weight_col(df, weight_level)
  df$.lasi_stratum <- paste(df$stateid, df$residence, sep = ".")

  options(survey.lonely.psu = "adjust")

  survey::svydesign(
    ids     = ~ssuid,
    strata  = ~.lasi_stratum,
    weights = stats::as.formula(paste0("~", weight_col)),
    data    = df,
    nest    = TRUE
  )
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
