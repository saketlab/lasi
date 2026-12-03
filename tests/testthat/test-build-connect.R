test_that("lasi_build, lasi_connect, lasi_table, lasi_views, and lasi_status work end-to-end", {
  con <- .lasi_test_fixture()
  expect_setequal(lasi_tables(con), c("individual", "biomarker"))
  expect_true("individual_biomarker" %in% lasi_views(con))

  ind <- lasi_table(con, "individual")
  expect_s3_class(ind, "tbl_lazy")
  expect_equal(nrow(dplyr::collect(ind)), 16L)

  ib <- lasi_table(con, "individual_biomarker")
  expect_true(all(c("dm005", "bm017", "bm067", "bm071") %in% colnames(ib)))

  expect_error(lasi_table(con, "not_a_table"), "not found")

  st <- lasi_status(attr(con, "lasi_data_dir"), quiet = TRUE)
  expect_s3_class(st, "tbl_df")
  expect_equal(st$rows[st$table == "individual"], 16)
  expect_true(st$has_labels[st$table == "individual"])
})

test_that("lasi_connect validates data_dir, memory_limit, and threads", {
  withr::with_options(list(lasi.data_dir = NULL), {
    expect_error(lasi_connect(), "data_dir")
  })
  empty_dir <- withr::local_tempdir()
  expect_error(lasi_connect(empty_dir), "No .parquet files")

  con0 <- .lasi_test_fixture()
  dd <- attr(con0, "lasi_data_dir")
  expect_error(lasi_connect(dd, memory_limit = "lots"), "memory_limit")
  expect_error(lasi_connect(dd, threads = 0), "threads")
})

test_that("lasi_connect excludes overlapping metro_cities duplicate rows by default", {
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  st_dir <- file.path(root, "Lasi_Wave1_States_and_UTs")
  mc_dir <- file.path(root, "Lasi_Wave1_Metro_Cities")
  dir.create(st_dir, recursive = TRUE)
  dir.create(mc_dir, recursive = TRUE)

  ind_st <- tibble::tibble(hhid = c("H1", "H2", "H3"), prim_key = c("P1", "P2", "P3"), stateid = c(7L, 7L, 27L), dm005 = c(50L, 60L, 65L))
  ind_mc <- ind_st[1:2, ]
  haven::write_dta(ind_st, file.path(st_dir, "3_LASI_W1_Individual_data.dta"))
  haven::write_dta(ind_mc, file.path(mc_dir, "3_LASI_W1_Individual_data.dta"))
  suppressMessages(lasi_build(root, out))

  con_st <- suppressMessages(lasi_connect(out))
  on.exit(lasi_disconnect(con_st), add = TRUE)
  expect_equal(nrow(dplyr::collect(lasi_table(con_st, "individual"))), 3L)

  con_mc <- suppressMessages(lasi_connect(out, sample = "metro_cities"))
  on.exit(lasi_disconnect(con_mc), add = TRUE)
  expect_equal(nrow(dplyr::collect(lasi_table(con_mc, "individual"))), 2L)

  con_all <- suppressMessages(lasi_connect(out, sample = "all"))
  on.exit(lasi_disconnect(con_all), add = TRUE)
  expect_equal(nrow(dplyr::collect(lasi_table(con_all, "individual"))), 5L)
})
