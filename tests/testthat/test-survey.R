skip_if_not_installed("survey")

test_that("lasi_svydesign configures stratified cluster design and guards beginners", {
  con <- .lasi_test_fixture()
  lazy <- lasi_domain(con, "chronic_conditions", decode = FALSE)
  expect_error(lasi_svydesign(lazy), "collect")

  df <- dplyr::collect(lazy)
  df$htn <- as.integer(df$ht002 == 1)

  des <- suppressMessages(lasi_svydesign(df, weight_level = "india"))
  expect_s3_class(des, "survey.design")
  expect_equal(unname(coef(survey::svymean(~htn, des))), 0.25)

  withr::local_options(survey.lonely.psu = "adjust")
  by_res <- lasi_svyby(des, ~htn, ~residence)
  expect_named(by_res, c("residence", "htn", "se_htn", "htn_low", "htn_high"))

  wm <- lasi_table(con, "individual") |>
    lasi_weighted_mean(htn = ht002 == 1, by = "residence", scale = 100)
  expect_equal(wm$htn[order(wm$residence)], by_res$htn[order(by_res$residence)], tolerance = 1e-8)

  df_na <- df
  df_na$indiaindividualweight[1] <- NA_real_
  expect_error(suppressMessages(lasi_svydesign(df_na)), "NA")
  expect_error(lasi_svydesign(data.frame(x = 1:4)), "ssuid")
})
