library(DBI)
library(duckdb)

withr::local_options(lasi.threads = 1L, arrow.use_threads = FALSE, .local_envir = teardown_env())
if (requireNamespace("arrow", quietly = TRUE)) arrow::set_cpu_count(1)

.lasi_test_fixture <- function(.local_envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = .local_envir)
  out <- withr::local_tempdir(.local_envir = .local_envir)
  st_dir <- file.path(root, "Lasi_Wave1_States_and_UTs")
  dir.create(st_dir, recursive = TRUE, showWarnings = FALSE)

  n <- 16L
  ind <- tibble::tibble(
    hhid = sprintf("H%02d", 1:n),
    prim_key = sprintf("P%02d", 1:n),
    stateid = haven::labelled(rep(c(1L, 2L), each = n / 2), c(Maharashtra = 1, Kerala = 2), label = "State"),
    state = rep(c("Maharashtra", "Kerala"), each = n / 2),
    residence = haven::labelled(rep(c(1L, 2L), n / 2), c(Rural = 1, Urban = 2), label = "Residence"),
    ssuid = rep(1:4, length.out = n),
    indiaindividualweight = rep(1.0, n),
    stateindividualweight = rep(1.0, n),
    dm003 = haven::labelled(rep(c(1L, 2L), each = 4, times = 2), c(Male = 1, Female = 2), label = "Sex"),
    dm004_month = rep(6L, n),
    dm004_year = rep(c(1965L, 1950L), n / 2),
    dm005 = rep(c(52L, 67L), n / 2),
    dm006 = haven::labelled(rep(c(1L, 2L), n / 2), c(Yes = 1, No = 2), label = "Ever attended school"),
    dm007 = rep(c(12L, NA_integer_), n / 2),
    dm008 = haven::labelled(rep(c(5L, NA_integer_), n / 2), c(`Higher secondary` = 5), label = "Education level"),
    dm009 = rep(c(NA_integer_, 4L), n / 2),
    dm010 = haven::labelled(rep(1L, n), c(Hindu = 1), label = "Religion"),
    dm012 = rep(1L, n),
    dm013 = haven::labelled(rep(1L, n), c(SC = 1), label = "Caste"),
    dm021 = haven::labelled(rep(c(1L, 2L), n / 2), c(`Currently married` = 1, Widowed = 2), label = "Marital status"),
    mpce_quintile = haven::labelled(rep(1:4, length.out = n), c(Poorest = 1, Poorer = 2, Middle = 3, Richer = 4), label = "MPCE quintile"),
    living_arrangements = rep(1L, n),
    we001 = haven::labelled(rep(c(1L, 2L), n / 2), c(Yes = 1, No = 2), label = "Ever worked"),
    we004 = haven::labelled(rep(c(1L, 2L), n / 2), c(Yes = 1, No = 2), label = "Currently working"),
    we005 = haven::labelled(rep(2L, n), c(No = 2), label = "Stopped working"),
    we016 = haven::labelled(rep(1L, n), c(Yes = 1), label = "Work type"),
    we018 = rep(1L, n), we020 = rep(1L, n), we027 = rep(1L, n),
    we402 = haven::labelled(rep(c(1L, 2L, 2L, 2L), length.out = n), c(Yes = 1, No = 2), label = "Officially retired"),
    we404 = rep(2L, n),
    ht002 = haven::labelled(rep(c(1L, 2L, 2L, 2L), length.out = n), c(Yes = 1, No = 2), label = "Diagnosed hypertension"),
    ht003 = haven::labelled(rep(c(1L, 2L), n / 2), c(Yes = 1, No = 2), label = "Diagnosed diabetes"),
    ht004 = haven::labelled(rep(2L, n), c(Yes = 1, No = 2), label = "Diagnosed cancer"),
    ht005 = haven::labelled(rep(c(1L, 2L, 2L, 2L), length.out = n), c(Yes = 1, No = 2), label = "Chronic lung disease"),
    ht006 = haven::labelled(rep(2L, n), c(Yes = 1, No = 2), label = "Chronic heart disease"),
    ht007 = haven::labelled(rep(2L, n), c(Yes = 1, No = 2), label = "Stroke"),
    ht008 = haven::labelled(rep(c(1L, 2L), n / 2), c(Yes = 1, No = 2), label = "Bone/joint disease"),
    ht009 = haven::labelled(rep(2L, n), c(Yes = 1, No = 2), label = "Neurological/psychiatric"),
    ht010 = haven::labelled(rep(2L, n), c(Yes = 1, No = 2), label = "High cholesterol"),
    ht301 = haven::labelled(rep(2L, n), c(Yes = 1, No = 2), label = "Physical/mental impairment"),
    ht302 = haven::labelled(rep(NA_integer_, n), c(Locomotor = 1), label = "Type of impairment"),
    ht401 = rep(c(1L, 2L, 2L, 2L), length.out = n),
    ht402 = rep(2L, n), ht403 = rep(2L, n), ht404 = rep(2L, n), ht405 = rep(2L, n), ht406 = rep(2L, n),
    ht407 = rep(c(1L, 2L), n / 2),
    ht408 = rep(2L, n), ht409 = rep(2L, n), ht410 = rep(2L, n), ht411 = rep(2L, n), ht412 = rep(2L, n), ht413 = rep(2L, n),
    hc002 = haven::labelled(rep(1L, n), c(Yes = 1), label = "Visited health care"),
    hc003 = rep(1L, n),
    hc102 = haven::labelled(rep(c(1L, 2L, 2L, 2L), length.out = n), c(Yes = 1, No = 2), label = "Health insurance"),
    hc103 = haven::labelled(rep(1L, n), c(RSBY = 1), label = "Insurance type"),
    hc202 = rep(c(1L, 0L, 0L, 0L), length.out = n),
    hc203 = rep(1L, n),
    hc302 = rep(c(2L, 0L), n / 2),
    hc305 = haven::labelled(rep(1L, n), c(Public = 1), label = "Facility type"),
    hc325 = rep(0L, n), hc327 = rep(0L, n)
  )
  haven::write_dta(ind, file.path(st_dir, "3_LASI_W1_Individual_data.dta"))

  bio <- tibble::tibble(
    hhid = ind$hhid,
    prim_key = ind$prim_key,
    stateid = as.integer(ind$stateid),
    state = ind$state,
    residence = as.integer(ind$residence),
    ssuid = ind$ssuid,
    indiaindividualweight = ind$indiaindividualweight,
    stateindividualweight = ind$stateindividualweight,
    bm006 = rep(c(145, 120), n / 2), bm007 = rep(c(92, 78), n / 2), bm008 = rep(72, n),
    bm010 = rep(c(144, 120), n / 2), bm011 = rep(c(92, 78), n / 2), bm012 = rep(72, n),
    bm017 = rep(c(145.0, 120.0), n / 2),
    bm018 = rep(c(92.0, 78.0), n / 2),
    bm019 = rep(72.0, n),
    bm026 = haven::labelled(rep(1L, n), c(Right = 1, Left = 2), label = "Dominant hand"),
    bm028 = rep(20.0, n), bm029 = rep(24.0, n), bm030 = rep(22.0, n), bm031 = rep(26.0, n),
    bm067 = rep(160.0, n),
    bm071 = rep(c(45.0, 58.0, 70.0, 82.0), length.out = n),
    bm076 = rep(c(105.0, 80.0), n / 2),
    bm079 = rep(100.0, n)
  )
  haven::write_dta(bio, file.path(st_dir, "4_LASI_W1_Biomarker_data.dta"))

  suppressMessages(lasi_build(root, out))
  con <- suppressMessages(lasi_connect(out))
  withr::defer(lasi_disconnect(con), envir = .local_envir)
  con
}
