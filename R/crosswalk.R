#' Find corresponding NFHS-1 through NFHS-5 indicators for a LASI indicator
#'
#' Looks up hand-curated, Alethia-scored crosswalk mappings between the
#' **Longitudinal Ageing Study in India (LASI Wave 1, 2017-18)** and India's
#' **National Family Health Survey** (`nfhs1` through `nfhs5`). Works completely
#' offline with no microdata or NFHS packages required.
#'
#' Each match carries a `comparability` rating (`"direct"`, `"partial"`, or
#' `"conceptual"`) and explicit `harmonization_notes` highlighting key
#' cross-survey differences:
#'
#' * **Target age group**: LASI surveys adults aged **45 and older** (and their
#'   spouses), whereas NFHS mainly covers women/men aged 15-49 (and 15+ for
#'   NFHS-5 blood pressure, blood sugar, tobacco, and alcohol).
#' * **Residence coding flip**: LASI codes **`1 = Rural, 2 = Urban`**, whereas
#'   NFHS codes `1 = Urban, 2 = Rural`.
#' * **Overweight/obese split**: LASI separates overweight (`25.0-29.9`, #170)
#'   and obesity (`>= 30.0`, #171), whereas NFHS combines both (`BMI >= 25.0`).
#'
#' Geriatric and retirement-specific LASI indicators (such as `"adl_any"`,
#' `"iadl_any"`, `"officially_retired"`, `"mean_grip_strength"`) have no NFHS
#' counterpart; querying them returns a 0-row tibble with an explanatory note.
#'
#' @param indicator Optional LASI indicator short name (e.g.
#'   `"measured_hypertension"`, `"underweight_bmi"`), LASI fact sheet serial
#'   number (e.g. `158`, `18`), or case-insensitive keyword (e.g.
#'   `"hypertension"`, `"diabetes"`, `"electricity"`). Default `NULL` returns
#'   the full curated crosswalk.
#' @param topic Optional topic filter (case-insensitive substring match against
#'   `lasi_topic` or `nfhs_topic`). Default `NULL`.
#' @param comparability Optional character vector restricting comparability
#'   tiers: any subset of `c("direct", "partial", "conceptual")`. Default `NULL`
#'   returns all tiers.
#' @return A tibble with columns `lasi_indicator`, `lasi_name`,
#'   `lasi_in_factsheet`, `lasi_topic`, `lasi_label`, `lasi_source`,
#'   `nfhs_indicator`, `nfhs_name`, `nfhs_topic`, `nfhs_rounds`, `nfhs_label`,
#'   `comparability`, `alethia_score`, and `harmonization_notes`.
#' @seealso [lasi_factsheet_indicators()], [lasi_factsheet()], [lasi_explain()]
#' @examples
#' lasi_nfhs_crosswalk()
#' lasi_nfhs_crosswalk("measured_hypertension")
#' lasi_nfhs_crosswalk("diabetes")
#' lasi_nfhs_crosswalk(comparability = "direct")
#' @export
lasi_nfhs_crosswalk <- function(indicator = NULL,
                                topic = NULL,
                                comparability = NULL) {
  path <- system.file("extdata", "nfhs_lasi_crosswalk.csv", package = "lasi")
  if (!nzchar(path) || !file.exists(path)) {
    cli::cli_abort("Crosswalk file {.file nfhs_lasi_crosswalk.csv} not found in package {.pkg lasi}.")
  }
  out <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE, na.strings = ""))
  out$nfhs_indicator <- as.integer(out$nfhs_indicator)
  out$lasi_indicator <- as.integer(out$lasi_indicator)
  out$lasi_in_factsheet <- as.logical(out$lasi_in_factsheet)
  out$alethia_score <- as.numeric(out$alethia_score)

  if (!is.null(comparability)) {
    comparability <- rlang::arg_match(comparability, c("direct", "partial", "conceptual"), multiple = TRUE)
    out <- out[out$comparability %in% comparability, , drop = FALSE]
  }

  if (!is.null(topic)) {
    if (!is.character(topic) || length(topic) != 1L || is.na(topic) || !nzchar(topic)) {
      cli::cli_abort("{.arg topic} must be a single non-empty string.")
    }
    pat <- tolower(topic)
    hit <- grepl(pat, tolower(out$lasi_topic), fixed = TRUE) |
      grepl(pat, tolower(out$nfhs_topic), fixed = TRUE)
    out <- out[hit, , drop = FALSE]
  }

  if (!is.null(indicator)) {
    indicator <- .lasi_fs_number(indicator)
    if (is.numeric(indicator)) {
      if (anyNA(indicator)) cli::cli_abort("{.arg indicator} must not contain {.code NA}.")
      ids <- as.integer(indicator)
      out <- out[out$lasi_indicator %in% ids, , drop = FALSE]
      if (!nrow(out)) {
        cli::cli_inform(c(
          "i" = "No NFHS counterpart found for LASI Wave 1 indicator #{ids}.",
          "i" = "NFHS focuses on reproductive, maternal, child, and general adult (15-49) health and does not field ageing/geriatric indicators."
        ))
      }
    } else if (is.character(indicator)) {
      if (length(indicator) != 1L || is.na(indicator) || !nzchar(indicator)) {
        cli::cli_abort("{.arg indicator} must be a single non-empty string or numeric indicator ID.")
      }
      key <- tolower(trimws(indicator))
      exact <- !is.na(out$lasi_name) & tolower(out$lasi_name) == key
      if (any(exact)) {
        out <- out[exact, , drop = FALSE]
      } else {
        hay <- tolower(paste(
          ifelse(is.na(out$lasi_name), "", out$lasi_name),
          out$lasi_topic, out$lasi_label,
          out$nfhs_name, out$nfhs_topic, out$nfhs_label,
          out$harmonization_notes
        ))
        out <- out[grepl(key, hay, fixed = TRUE), , drop = FALSE]
      }
      if (!nrow(out)) {
        lasi_names <- lasi_factsheet_indicators()$name
        if (key %in% tolower(lasi_names)) {
          cli::cli_inform(c(
            "i" = "LASI indicator {.val {indicator}} has no counterpart in NFHS-1 through NFHS-5.",
            "i" = "NFHS focuses on reproductive, maternal, child, and adult (15-49) health and does not field geriatric, ADL/IADL, or retirement indicators."
          ))
        }
      }
    } else {
      cli::cli_abort("{.arg indicator} must be a LASI indicator name/keyword (character) or fact sheet number (numeric).")
    }
  }

  cols <- c(
    "lasi_indicator", "lasi_name", "lasi_in_factsheet", "lasi_topic", "lasi_label", "lasi_source",
    "nfhs_indicator", "nfhs_name", "nfhs_topic", "nfhs_rounds", "nfhs_label",
    "comparability", "alethia_score", "harmonization_notes"
  )
  ord <- order(
    match(out$comparability, c("direct", "partial", "conceptual")),
    -out$alethia_score,
    out$lasi_indicator,
    out$nfhs_indicator
  )
  out[ord, cols, drop = FALSE]
}
