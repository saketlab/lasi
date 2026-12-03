.LASI_ID_VARS <- c(
  "hhid", "prim_key", "stateid", "state", "residence", "ssuid"
)

.LASI_SURVEY_VARS <- c(
  .LASI_ID_VARS, "stateindividualweight", "indiaindividualweight"
)

LASI_DOMAINS <- list(
  demographics = list(
    view = "individual",
    decode_table = "individual",
    category = "Demographics & socioeconomic",
    description = "Sex, age, schooling, literacy, marital status, religion, caste, MPCE quintile, and living arrangements.",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm003",
      "dm004_month", "dm004_year",
      "dm005",
      "dm006",
      "dm007",
      "dm008",
      "dm009",
      "dm010",
      "dm012",
      "dm013",
      "dm021",
      "mpce_quintile",
      "living_arrangements"
    ),
    decode_vars = c("dm003", "dm008", "dm010", "dm013", "dm021", "mpce_quintile")
  ),
  chronic_conditions = list(
    view = "individual",
    decode_table = "individual",
    category = "Chronic & acute health",
    description = "Self-reported physician-diagnosed hypertension, diabetes, cancer, lung disease, heart disease, stroke, bone/joint disease, neurological/psychiatric problems, and high cholesterol.",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm003", "dm005",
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
    decode_table = "individual",
    category = "Chronic & acute health",
    description = "Endemic, vector-borne, water-borne, and infectious illnesses in the past 2 years.",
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
    decode_table = "individual",
    category = "Functional & physical health",
    description = "Physical/mental impairments and Activities of Daily Living (ADL, ht401-ht406) / Instrumental ADL (IADL, ht407-ht413) limitations.",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm003", "dm005",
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
    decode_table = "individual",
    category = "Mental & cognitive health",
    description = "Word recall, orientation, arithmetic, numeracy, and executive function scores.",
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
    decode_table = "individual",
    category = "Mental & cognitive health",
    description = "CES-D depressive symptom items (fs701-fs710).",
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
    decode_table = "individual",
    category = "Chronic & acute health",
    description = "Fertility history, reproductive health problems, and women's health screening.",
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
    decode_table = "biomarker",
    category = "Biomarkers & direct health exams",
    description = "Measured height, weight, waist/hip circumference, blood pressure (3 readings + average), and grip strength.",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm003", "dm005",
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
    decode_table = "individual",
    category = "Health care & insurance",
    description = "Health insurance coverage (hc102), inpatient hospitalizations (hc202), outpatient consultations (hc302), and facility types.",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm003", "dm005",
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
    decode_table = "individual",
    category = "Work, retirement & pension",
    description = "Lifetime work history (we001), current employment (we004), organized-sector retirement (we402), and pensions.",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm003", "dm005",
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
    decode_table = "dbs",
    category = "Biomarkers & direct health exams",
    description = "Dried blood spot (DBS) laboratory assays: haemoglobin, HbA1c, and high-sensitivity CRP.",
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
    decode_table = "spirometry",
    category = "Biomarkers & direct health exams",
    description = "Lung function spirometry (FVC, FEV1, PEF, GLI 2012 predicted values and z-scores).",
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
#' @param details If `TRUE`, return a structured metadata tibble (same as
#'   [lasi_domain_info()]). Default `FALSE` returns a character vector of
#'   domain names.
#' @return Character vector of domain names, or a tibble when `details = TRUE`.
#' @seealso [lasi_domain_info()], [lasi_domain()]
#' @export
#'
#' @examples
#' lasi_domains()
#' lasi_domains(details = TRUE)
lasi_domains <- function(details = FALSE) {
  if (isTRUE(details)) {
    return(lasi_domain_info())
  }
  names(LASI_DOMAINS)
}


#' Describe all LASI research domains and their backing views
#'
#' Returns a categorized catalog of all curated research domains in `lasi`,
#' showing the topic category, description, backing table/view, and variable
#' count.
#'
#' @return Tibble with columns `domain`, `category`, `description`, `view`,
#'   `n_vars`.
#' @seealso [lasi_domains()], [lasi_domain()]
#' @export
#'
#' @examples
#' lasi_domain_info()
lasi_domain_info <- function() {
  nms <- names(LASI_DOMAINS)
  tibble::tibble(
    domain = nms,
    category = unname(vapply(LASI_DOMAINS, function(x) x$category %||% "Other", character(1))),
    description = unname(vapply(LASI_DOMAINS, function(x) x$description %||% "", character(1))),
    view = unname(vapply(LASI_DOMAINS, `[[`, character(1), "view")),
    n_vars = unname(vapply(LASI_DOMAINS, function(x) length(x$vars), integer(1)))
  )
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
#' @param domain One of [lasi_domains()]. Run [lasi_domain_info()] to browse
#'   domains by category.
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
  if (!is.character(domain) || length(domain) != 1L || is.na(domain) || !domain %in% names(LASI_DOMAINS)) {
    cli::cli_abort(c(
      "x" = "Unknown domain {.val {domain}}.",
      "i" = "Available: {.val {lasi_domains()}}"
    ))
  }

  spec <- LASI_DOMAINS[[domain]]
  lazy <- lasi_table(con, spec$view)
  avail <- .lasi_fields(con, spec$view)

  missing <- setdiff(spec$vars, avail)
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

  out <- dplyr::collect(lazy)
  decode_tbl <- spec$decode_table %||% "individual"
  if ("residence" %in% names(out)) {
    out <- lasi_decode(out, con, residence, table = "individual")
  }
  for (v in spec$decode_vars) {
    if (v %in% names(out)) {
      out <- lasi_decode(out, con, !!rlang::sym(v), table = decode_tbl)
    }
  }
  out
}
