test_that("lasi_factsheet_indicators and bundled published benchmarks are complete and well-formed", {
  ind <- lasi_factsheet_indicators()
  expect_s3_class(ind, "tbl_df")
  expect_gte(nrow(ind), 25L)
  expect_false(anyDuplicated(ind$indicator) > 0)
  expect_false(anyDuplicated(ind$name) > 0)

  bio <- lasi_factsheet_indicators(topic = "Biomarkers")
  expect_true(nrow(bio) >= 5L && all(bio$topic == "Biomarkers"))
  expect_error(lasi_factsheet_indicators(topic = "Nope"), "Unknown topic")

  htn <- lasi_factsheet_indicators(search = "hypertension")
  expect_true(all(c("hypertension_diagnosed", "measured_hypertension") %in% htn$name))

  pub_path <- system.file("extdata", "factsheet_published.csv", package = "lasi")
  expect_true(nzchar(pub_path) && file.exists(pub_path))
  pub <- utils::read.csv(pub_path, stringsAsFactors = FALSE)
  expect_true(all(c("indicator", "name", "by", "group", "published", "source") %in% names(pub)))
  expect_true(all(ind$name %in% pub$name))
  expect_equal(pub$published[pub$name == "hypertension_diagnosed" & pub$by == "total"], 25.8)
  expect_equal(pub$published[pub$name == "measured_hypertension" & pub$by == "total"], 30.2)
  expect_equal(pub$published[pub$name == "diabetes_diagnosed" & pub$by == "total"], 11.5)
})

test_that("lasi_factsheet computes exact weighted India and state indicators across all 4 breakdowns", {
  con <- .lasi_test_fixture()
  fs <- lasi_factsheet(con, level = "india")
  expect_s3_class(fs, "tbl_df")
  expect_true(all(c("indicator", "name", "topic", "label", "by", "group", "value", "n") %in% names(fs)))
  expect_setequal(unique(fs$by), c("total", "age_group", "sex", "residence"))

  get_tot <- function(nm) fs$value[fs$name == nm & fs$by == "total"]
  expect_equal(get_tot("hypertension_diagnosed"), 25)
  expect_equal(get_tot("diabetes_diagnosed"), 50)
  expect_equal(get_tot("measured_hypertension"), 50)
  expect_equal(get_tot("underweight_bmi"), 25)
  expect_equal(get_tot("overweight_bmi"), 25)
  expect_equal(get_tot("obese_bmi"), 25)
  expect_equal(get_tot("mean_grip_strength"), 25)
  expect_equal(get_tot("health_insurance_ind"), 25)
  expect_equal(get_tot("hospitalized_12m"), 25)
  expect_equal(get_tot("outpatient_12m"), 50)

  fs_st <- lasi_factsheet(con, level = "state", by = "total", indicators = "diabetes_diagnosed")
  expect_true("stateid" %in% names(fs_st))
  expect_equal(nrow(fs_st), 2L)
  expect_equal(fs_st$value, c(50, 50))

  fs_bio <- lasi_factsheet(con, topic = "Biomarkers", by = "total")
  expect_true(all(fs_bio$topic == "Biomarkers"))
  expect_error(lasi_factsheet(con, indicators = "diabtes_diagnosed"), "diabetes_diagnosed")
})

test_that("lasi_explain works offline and with live connection", {
  con <- .lasi_test_fixture()
  ex_off <- lasi_explain("measured_hypertension")
  expect_s3_class(ex_off, "lasi_explain")
  expect_equal(ex_off$published_india, 30.2)
  expect_output(print(ex_off), "30.2%")

  ex_live <- lasi_explain("measured_hypertension", con = con)
  expect_equal(ex_live$value, 50)
  expect_equal(ex_live$n, 16L)
  expect_output(print(ex_live), "50.0%")
})

test_that("lasi_factsheet guards multi-item OR conditions against SQL FALSE OR NULL bias", {
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  st_dir <- file.path(root, "Lasi_Wave1_States_and_UTs")
  dir.create(st_dir, recursive = TRUE)

  # ht402=NA must count as 0, not drop out: 1/4, not 1/3
  ind <- tibble::tibble(
    hhid = paste0("H", 1:4),
    prim_key = paste0("P", 1:4),
    stateid = c(1L, 1L, 2L, 2L),
    residence = c(1L, 2L, 1L, 2L),
    ssuid = 1:4,
    indiaindividualweight = rep(1.0, 4),
    stateindividualweight = rep(1.0, 4),
    dm003 = c(1L, 2L, 1L, 2L),
    dm005 = c(50L, 65L, 52L, 70L),
    ht002 = c(1L, 2L, 2L, 2L),
    ht006 = c(2L, NA_integer_, 2L, 2L),
    ht007 = c(2L, 2L, 2L, 2L),
    ht401 = c(1L, 2L, 2L, 2L),
    ht402 = c(2L, NA_integer_, 2L, 2L),
    ht403 = rep(2L, 4), ht404 = rep(2L, 4), ht405 = rep(2L, 4), ht406 = rep(2L, 4)
  )
  haven::write_dta(ind, file.path(st_dir, "3_LASI_W1_Individual_data.dta"))
  suppressMessages(lasi_build(root, out))
  con <- suppressMessages(lasi_connect(out))
  withr::defer(lasi_disconnect(con))

  fs <- lasi_factsheet(con, level = "india", by = "total", indicators = c("cvd_any", "adl_any"))
  expect_equal(fs$n[fs$name == "cvd_any"], 4L)
  expect_equal(fs$value[fs$name == "cvd_any"], 25)
  expect_equal(fs$n[fs$name == "adl_any"], 4L)
  expect_equal(fs$value[fs$name == "adl_any"], 25)
})

test_that("a digit string is a fact sheet number", {
  expect_identical(.lasi_fs_resolve(c("90", "literate")), .lasi_fs_resolve(list(90, "literate")))
  expect_identical(lasi_nfhs_crosswalk("158"), lasi_nfhs_crosswalk(158))
  expect_gt(nrow(lasi_nfhs_crosswalk("158")), 0)
  expect_error(.lasi_fs_resolve("99999"), "indicator number")
})
