# Contract with bharatverse (R/estimate-lasi.R, R/biomarkers.R, R/connect.R).
# Renaming any of these breaks bharatverse silently: it wraps lasi calls in tryCatch.
test_that("API used by bharatverse is exported with the expected shape", {
  ns <- getNamespaceExports("lasi")
  expect_true(all(c(
    "lasi_connect", "lasi_disconnect", "lasi_find", "lasi_table",
    "lasi_factsheet", "lasi_val_labels", "lasi_nfhs_crosswalk"
  ) %in% ns))

  con <- .lasi_test_fixture()
  ind <- colnames(lasi_table(con, "individual"))
  expect_true(all(c(
    "indiaindividualweight", "stateindividualweight", "stateid",
    "residence", "dm005", "ht002", "ht003"
  ) %in% ind))

  fs <- lasi_factsheet(con, level = "state", by = "total", indicators = "diabetes_diagnosed")
  expect_true(all(c("name", "stateid", "by", "group", "value", "n") %in% names(fs)))
  expect_named(lasi_val_labels(con, "stateid", table = "individual"), c("value", "label"))
})

test_that("bundled NFHS crosswalk matches bharatverse's copy", {
  skip_if_not_installed("bharatverse")
  theirs <- system.file("extdata", "nfhs_lasi_crosswalk.csv", package = "bharatverse")
  skip_if(!nzchar(theirs))
  ours <- system.file("extdata", "nfhs_lasi_crosswalk.csv", package = "lasi")
  expect_identical(tools::md5sum(ours)[[1]], tools::md5sum(theirs)[[1]])
})
