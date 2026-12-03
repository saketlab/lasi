test_that("lasi anthropometric, age, grouping, and theme helpers work", {
  expect_equal(as.character(lasi_age_group(c(47, 62, 85))), c("45-49", "60-64", "80+"))
  expect_equal(round(lasi_bmi(160, 64), 2), 25.0)
  expect_equal(as.character(lasi_bmi_category(c(17, 22, 27, 32))), c("Underweight", "Normal", "Overweight", "Obese"))
  expect_equal(lasi_waist_hip_ratio(90, 100), 0.9)

  df <- tibble::tibble(stateid = c(1, 2), residence = c(1, 2), x = 1:2)
  expect_equal(dplyr::group_vars(lasi_by_state(df)), "stateid")
  expect_setequal(dplyr::group_vars(lasi_by_state_residence(df)), c("stateid", "residence"))

  expect_equal(lasi_title_case(c("urban", "rural", NA)), c("Urban", "Rural", NA))
  expect_true(all(c(
    "qualitative", "sequential_blue", "sequential_warm", "sequential_green",
    "diverging", "diverging_spectral", "diverging_rdylbu", "diverging_piyg",
    "diverging_prgn", "diverging_brbg"
  ) %in% names(lasi_palettes)))

  expect_s3_class(theme_lasi(), "theme")
  expect_s3_class(theme_lasi_map(), "theme")
  expect_s3_class(scale_fill_lasi(), "Scale")
  expect_s3_class(scale_colour_lasi(), "Scale")
  expect_s3_class(scale_fill_lasi_c("diverging_piyg"), "Scale")
  expect_s3_class(scale_colour_lasi_c("diverging_brbg"), "Scale")
  expect_s3_class(scale_fill_lasi_diverging(), "Scale")
  expect_s3_class(scale_x_percent(), "Scale")
  expect_s3_class(scale_y_percent(), "Scale")

  bar_df <- tibble::tibble(
    stateid_label = c("Kerala", "Maharashtra"),
    htn = c(40, 28),
    htn_low = c(37, 25),
    htn_high = c(43, 31)
  )
  p1 <- lasi_plot_ranked_bar(bar_df, htn) + scale_y_percent()
  p2 <- lasi_plot_ranked_bar(bar_df, htn, text = TRUE)
  expect_s3_class(p1, "ggplot")
  expect_s3_class(p2, "ggplot")
  expect_silent(ggplot2::ggplot_build(p1))
  expect_silent(ggplot2::ggplot_build(p2))
})
