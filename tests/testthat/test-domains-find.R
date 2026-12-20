test_that("lasi_domain_info and lasi_domains describe all research domains", {
  info <- lasi_domain_info()
  expect_s3_class(info, "tbl_df")
  expect_equal(info$domain, lasi_domains())
  expect_identical(info, lasi_domains(details = TRUE))
  expect_true(all(c("domain", "category", "description", "view", "n_vars") %in% names(info)))
  expect_true(all(c("demographics", "chronic_conditions", "biomarkers", "healthcare_utilization", "work_retirement") %in% info$domain))
})

test_that("lasi_domain returns lazy or decoded data and validates domain names", {
  con <- .lasi_test_fixture()
  lazy <- lasi_domain(con, "chronic_conditions", decode = FALSE)
  expect_s3_class(lazy, "tbl_lazy")
  expect_true(all(c("ssuid", "stateid", "residence", "indiaindividualweight", "ht002") %in% colnames(lazy)))

  dec <- lasi_domain(con, "chronic_conditions", decode = TRUE)
  expect_s3_class(dec, "tbl_df")
  expect_true(all(c("residence_label", "ht002_label") %in% names(dec)))
  expect_setequal(unique(dec$residence_label), c("Rural", "Urban"))

  expect_error(lasi_domain(con, "not_a_domain"), "Unknown domain")
})

test_that("lasi_find and lasi_cross resolve variables across tables and pre-joined views", {
  con <- .lasi_test_fixture()
  hits <- suppressMessages(lasi_find(con, "hypertension"))
  expect_true("ht002" %in% hits$variable)

  fuz <- lasi_find(con, "hypertnsion", fuzzy = TRUE, fuzzy_threshold = 0.7)
  expect_true("similarity" %in% names(fuz))
  expect_true("ht002" %in% fuz$variable)

  cross <- lasi_cross(con, c("dm005", "bm067"))
  expect_s3_class(cross, "tbl_lazy")
  expect_true(all(c("dm005", "bm067") %in% colnames(cross)))

  expect_error(lasi_cross(con, "nonexistent_var"), "Could not find")
})

test_that("lasi_find() rejects an unknown table", {
  con <- .lasi_test_fixture()
  expect_error(lasi_find(con, "hypertension", table = "nosuch"), "Unknown table")
  expect_error(lasi_find(con, "hypertension", table = "nosuch", fuzzy = TRUE), "Unknown table")
  expect_gt(nrow(suppressMessages(lasi_find(con, "hypertension", table = "individual"))), 0)
})
