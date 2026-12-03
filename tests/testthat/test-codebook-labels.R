test_that("lasi_codebook, lasi_render_codebook, lasi_var_manifest, and lasi_decode work cleanly", {
  con <- .lasi_test_fixture()
  cb <- lasi_codebook(con, table = "individual", browse = FALSE)
  expect_s3_class(cb, "tbl_df")
  expect_true("ht002" %in% cb$variable)
  expect_match(cb$value_labels[cb$variable == "ht002"], "1=Yes")

  html_out <- withr::local_tempfile(fileext = ".html")
  suppressMessages(lasi_render_codebook(con, file = html_out, table = "individual", open = FALSE))
  expect_true(file.exists(html_out))
  expect_true(any(grepl("LASI Wave 1 Codebook", readLines(html_out))))

  mf <- lasi_var_manifest(con, table = "individual")
  expect_equal(mf$topic[mf$variable == "ht002"], "Health")
  expect_equal(mf$topic[mf$variable == "dm005"], "Demographics")

  lazy_d <- lasi_table(con, "individual") |>
    dplyr::select(hhid, residence) |>
    lasi_decode(con, residence, table = "individual")
  expect_s3_class(lazy_d, "tbl_lazy")
  df_d <- dplyr::collect(lazy_d)
  expect_setequal(unique(df_d$residence_label), c("Rural", "Urban"))

  expect_error(lasi_decode(df_d, con, residence, table = "individual"), "overwrite")
  expect_no_error(lasi_decode(df_d, con, residence, table = "individual", overwrite = TRUE))
})
