.LASI_SURVEY_VARS <- c(
  "hhid", "prim_key", "stateid", "state", "residence",
  "ssuid", "stateindividualweight", "indiaindividualweight"
)

LASI_DOMAINS <- list(
  demographics = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm004_month", "dm004_year", # birth date
      "dm005", # age at last birthday
      "dm006", # ever attended school
      "dm007", # years of schooling
      "dm008", # highest education level
      "dm009", # can read & write
      "dm010", # religion
      "dm012", # caste
      "dm013", # caste category (SC/ST/OBC/General)
      "mpce_quintile", # consumption quintile
      "living_arrangements" # living arrangements
    ),
    decode_vars = c("residence", "dm008", "dm010", "dm013", "mpce_quintile")
  ),
  chronic_conditions = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "ht201", # ever diagnosed hypertension
      "ht202", # ever diagnosed diabetes
      "ht203", # ever diagnosed cancer
      "ht204", # ever diagnosed chronic lung disease
      "ht205", # ever diagnosed heart disease
      "ht206", # ever diagnosed stroke
      "ht207", # ever diagnosed arthritis
      "ht208", # ever diagnosed psychiatric/emotional
      "ht209" # ever diagnosed neurological/Alzheimer's
    ),
    decode_vars = c(
      "residence", "ht201", "ht202", "ht203", "ht204",
      "ht205", "ht206", "ht207", "ht208", "ht209"
    )
  ),
  physical_health = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "ht301", # self-rated health
      "ht302", # difficulty walking 100 yards
      "ht303", # difficulty sitting 2 hours
      "ht304", # difficulty getting up from chair
      "ht305", # difficulty climbing stairs
      "ht306", # difficulty stooping/kneeling
      "ht307", # difficulty reaching arms above shoulder
      "ht308", # difficulty pulling/pushing large objects
      "ht309", # difficulty lifting/carrying 5 kg
      "ht310" # difficulty picking up small coin
    ),
    decode_vars = c("residence", "ht301")
  ),
  cognitive_health = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "ht401", # orientation: day of week
      "ht402", # orientation: date
      "ht403", # orientation: month
      "ht404", # orientation: year
      "ht405", # orientation: day/night
      "ht406", # immediate word recall
      "ht407", # delayed word recall
      "ht408", # serial 7 subtraction
      "ht409" # backward counting
    ),
    decode_vars = c("residence")
  ),
  mental_health = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "mh001", # felt depressed
      "mh002", # felt everything was an effort
      "mh003", # sleep was restless
      "mh004", # felt happy
      "mh005", # felt lonely
      "mh006", # enjoyed life
      "mh007", # felt sad
      "mh008", # could not get going
      "mh009", # had a lot of energy
      "mh010" # felt afraid
    ),
    decode_vars = c("residence")
  ),
  reproductive_health = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "fm302b", # number of live births
      "fm302c", # number of stillbirths
      "fm302d", # number of spontaneous abortions
      "fm302e", # number of MTP
      "fm311", # birth defects history
      "fs320" # birth order
    ),
    decode_vars = c("residence", "fm311")
  ),
  biomarkers = list(
    view = "individual_biomarker",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "bm067", # height (cm)
      "bm071", # weight (kg)
      "bm076", # waist circumference
      "bm079", # hip circumference
      "bm001", # systolic blood pressure reading 1
      "bm002", # diastolic blood pressure reading 1
      "bm003", # pulse rate reading 1
      "bm040", # grip strength dominant hand
      "bm041" # grip strength non-dominant hand
    ),
    decode_vars = c("residence")
  ),
  healthcare_utilization = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "ht501", # outpatient visit in last 12 months
      "ht502", # inpatient hospitalization last 12 months
      "ht503", # covered by health insurance
      "ht504", # type of health insurance
      "ht505" # out-of-pocket expenditure
    ),
    decode_vars = c("residence", "ht503")
  ),
  work_retirement = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .LASI_SURVEY_VARS,
      "dm005", # age
      "we001", # currently working
      "we002", # type of work
      "we003", # hours worked per week
      "we101", # ever retired
      "we102" # age at retirement
    ),
    decode_vars = c("residence", "we001", "we002")
  ),
  dbs = list(
    view = "individual_dbs",
    decode_table = "individual",
    vars = c(
      "hhid", "prim_key", "stateid", "state", "residence",
      "ssuid", "statedbsweight", "indiadbsweight",
      "dm005", # age
      "hb", # haemoglobin (g/dL)
      "hba1c", # glycated haemoglobin (%)
      "crp" # C-reactive protein (mg/L)
    ),
    decode_vars = c("residence")
  ),
  spirometry = list(
    view = "individual_spirometry",
    decode_table = "individual",
    vars = c(
      "hhid", "prim_key", "stateid", "state", "residence",
      "ssuid", "statespiroweight", "indiaspiroweight",
      "dm005", # age
      "bm084", # spirometry consent
      "fvc", # forced vital capacity
      "fev1", # forced expiratory volume in 1s
      "pef", # peak expiratory flow
      "fef2575", # forced expiratory flow 25-75%
      "fev1fvc", # FEV1/FVC ratio
      "ref_fvc_gli", # GLI predicted FVC
      "ref_fev1_gli", # GLI predicted FEV1
      "pre_fvc_gli", # percent predicted FVC
      "pre_fev1_gli", # percent predicted FEV1
      "pre_fev1fvc_gli", # percent predicted FEV1/FVC
      "fev1_z", # FEV1 z-score
      "fvc_z", # FVC z-score
      "fev1fvc_z", # FEV1/FVC z-score
      "fev1_lln", # FEV1 lower limit of normal
      "fvc_lln", # FVC lower limit of normal
      "acceptable", # acceptable spirometry graph
      "usable", # usable spirometry graph
      "repeatable" # repeatable spirometry result
    ),
    decode_vars = c("residence", "bm084", "acceptable", "usable", "repeatable")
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
#' # Chronic conditions prevalence
#' lasi_domain(con, "chronic_conditions", decode = FALSE) |>
#'   dplyr::filter(ht201 == 1) |>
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

  avail <- .view_columns(con, spec$view)
  sel_vars <- spec$vars[spec$vars %in% avail]
  missing <- spec$vars[!spec$vars %in% avail]

  if (length(missing) > 0) {
    cli::cli_warn("Domain {.val {domain}}: variables not found and skipped: {.val {missing}}")
  }

  lazy <- dplyr::tbl(con, spec$view) |>
    dplyr::select(dplyr::all_of(sel_vars))

  if (!decode) {
    return(lazy)
  }

  for (v in spec$decode_vars) {
    if (v %in% sel_vars) {
      lazy <- lasi_decode(lazy, con, !!rlang::sym(v), table = spec$decode_table)
    }
  }
  dplyr::collect(lazy)
}
