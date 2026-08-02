.LASI_ID_VARS <- c(
  "hhid", "prim_key", "stateid", "state", "residence", "ssuid"
)

.LASI_SURVEY_VARS <- c(
  .LASI_ID_VARS, "stateindividualweight", "indiaindividualweight"
)

LASI_DOMAINS <- list(
  demographics = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm004_month", "dm004_year",
      "dm005",
      "dm006",
      "dm007",
      "dm008",
      "dm009",
      "dm010",
      "dm012",
      "dm013",
      "mpce_quintile",
      "living_arrangements"
    ),
    decode_vars = c("dm008", "dm010", "dm013", "mpce_quintile")
  ),
  chronic_conditions = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "ht002",
      "ht003",
      "ht004",
      "ht005",
      "ht006",
      "ht007",
      "ht008",
      "ht009",
      "ht010"
    ),
    decode_vars = c(
      "ht002", "ht003", "ht004", "ht005",
      "ht006", "ht007", "ht008", "ht009", "ht010"
    )
  ),
  acute_conditions = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "ht201",
      "ht202",
      "ht203",
      "ht204",
      "ht205",
      "ht206",
      "ht207",
      "ht208",
      "ht209",
      "ht210"
    ),
    decode_vars = c(
      "ht201", "ht202", "ht203", "ht204", "ht205",
      "ht206", "ht207", "ht208", "ht209", "ht210"
    )
  ),
  physical_health = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "ht301",
      "ht302",
      "ht303",
      "ht304",
      "ht305",
      "ht306",
      "ht307",
      "ht308",
      "ht309",
      "ht310",
      "ht311",
      "ht401",
      "ht402",
      "ht403",
      "ht404",
      "ht405",
      "ht406",
      "ht407",
      "ht408",
      "ht409",
      "ht410",
      "ht411",
      "ht412",
      "ht413"
    ),
    decode_vars = c("ht301", "ht302")
  ),
  cognitive_health = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "mh002",
      "mh003",
      "mh004",
      "mh005",
      "mh006",
      "mh007",
      "mh008",
      "mh009",
      "mh012",
      "mh056",
      "mh036",
      "mh038",
      "mh045",
      "mh051",
      "mh052",
      "mh053",
      "mh054"
    ),
    decode_vars = character()
  ),
  mental_health = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "fs701",
      "fs702",
      "fs703",
      "fs704",
      "fs705",
      "fs706",
      "fs707",
      "fs708",
      "fs709",
      "fs710"
    ),
    decode_vars = c(
      "fs701", "fs702", "fs703", "fs704", "fs705",
      "fs706", "fs707", "fs708", "fs709", "fs710"
    )
  ),
  reproductive_health = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "fm302b",
      "fm302c",
      "fm302d",
      "fm302e",
      "fm311",
      "fs320"
    ),
    decode_vars = c("fm311")
  ),
  biomarkers = list(
    view = "individual_biomarker",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "bm067",
      "bm071",
      "bm076",
      "bm079",
      "bm006",
      "bm007",
      "bm008",
      "bm010",
      "bm011",
      "bm012",
      "bm017",
      "bm018",
      "bm019",
      "bm026",
      "bm028",
      "bm029",
      "bm030",
      "bm031"
    ),
    decode_vars = c("bm026")
  ),
  healthcare_utilization = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "hc002",
      "hc003",
      "hc102",
      "hc103",
      "hc202",
      "hc203",
      "hc302",
      "hc305",
      "hc325",
      "hc327"
    ),
    decode_vars = c("hc002", "hc102", "hc103", "hc305")
  ),
  work_retirement = list(
    view = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005",
      "we001",
      "we004",
      "we005",
      "we016",
      "we018",
      "we020",
      "we027",
      "we402",
      "we404"
    ),
    decode_vars = c("we001", "we004", "we005", "we016", "we402")
  ),
  dbs = list(
    view = "individual_dbs",
    vars = c(
      c(.LASI_ID_VARS, "statedbsweight", "indiadbsweight"),
      "dm005",
      "hb",
      "hba1c",
      "crp"
    ),
    decode_vars = character()
  ),
  spirometry = list(
    view = "individual_spirometry",
    vars = c(
      c(.LASI_ID_VARS, "statespiroweight", "indiaspiroweight"),
      "dm005",
      "bm084",
      "fvc",
      "fev1",
      "pef",
      "fef2575",
      "fev1fvc",
      "ref_fvc_gli",
      "ref_fev1_gli",
      "pre_fvc_gli",
      "pre_fev1_gli",
      "pre_fev1fvc_gli",
      "fev1_z",
      "fvc_z",
      "fev1fvc_z",
      "fev1_lln",
      "fvc_lln",
      "acceptable",
      "usable",
      "repeatable"
    ),
    decode_vars = c("bm084", "acceptable", "usable", "repeatable")
  )
)


#' List available research domains
#'
#' @return Character vector of domain names.
#' @export
#'
#' @examples
#' \dontrun{
#' lasi_domains()
#' }
lasi_domains <- function() {
  names(LASI_DOMAINS)
}


#' Get a variable set for a research domain
#'
#' Returns a tbl with the relevant variables for a topic area. `decode = TRUE`
#' (default) collects and adds `_label` columns for factor variables.
#' `decode = FALSE` returns a lazy `tbl_dbi` for grouped summaries.
#'
#' Every domain includes survey design variables so you can pass the result
#' directly to [lasi_svydesign()].
#'
#' @param con Connection from [lasi_connect()].
#' @param domain One of [lasi_domains()].
#' @param decode If `TRUE`, collects and decodes factor variables. If `FALSE`,
#'   returns a lazy `tbl_dbi` with raw numeric codes.
#'
#' @return `decode = FALSE`: lazy `tbl_dbi`. `decode = TRUE`: in-memory tibble
#'   with `_label` columns.
#' @export
#'
#' @examples
#' \dontrun{
#' # Hypertension prevalence
#' lasi_domain(con, "chronic_conditions", decode = FALSE) |>
#'   dplyr::filter(ht002 == 1) |>
#'   dplyr::count() |>
#'   dplyr::collect()
#' }
lasi_domain <- function(con, domain, decode = TRUE) {
  if (!domain %in% names(LASI_DOMAINS)) {
    cli::cli_abort(c(
      "x" = "Unknown domain {.val {domain}}.",
      "i" = "Available: {.val {lasi_domains()}}"
    ))
  }

  spec <- LASI_DOMAINS[[domain]]

  lazy <- lasi_table(con, spec$view)

  missing <- setdiff(spec$vars, colnames(lazy))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "x" = "Domain {.val {domain}} refers to variable{?s} absent from {.val {spec$view}}: {.val {missing}}.",
      "i" = "Either the build is stale or the domain definition is wrong; check {.fn lasi_var_manifest}."
    ))
  }

  lazy <- dplyr::select(lazy, dplyr::all_of(spec$vars))
  if (!decode) {
    return(lazy)
  }

  # Collect before decoding to avoid nested CAST/LEFT JOIN subqueries.
  out <- dplyr::collect(lazy)
  for (v in c("residence", spec$decode_vars)) {
    out <- lasi_decode(out, con, !!rlang::sym(v), table = "individual")
  }
  out
}
