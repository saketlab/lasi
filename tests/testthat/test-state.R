test_that("lasi_state reports every lifecycle state cleanly without crashing", {
  withr::local_options(lasi.data_dir = NULL, lasi.non_interactive = TRUE)
  withr::local_envvar(LASI_DATA_URL = NA)

  st0 <- lasi_state(data_dir = tempfile(), dta_dir = tempfile())
  expect_s3_class(st0, "lasi_state")
  expect_equal(st0$state, "uninitialized")
  expect_false(st0$ready)
  expect_equal(st0$runtime$mode, "headless")
  expect_false(st0$runtime$can_prompt)
  expect_output(print(st0), "lasi_state: uninitialized")

  withr::with_envvar(c(LASI_DATA_URL = "https://example.org/LASI.zip"), {
    st_auth <- lasi_state(data_dir = tempfile(), dta_dir = tempfile())
    expect_equal(st_auth$state, "auth_ready")
    expect_equal(st_auth$auth$source, "env")
  })

  raw_dir <- withr::local_tempdir()
  file.create(file.path(raw_dir, "3_LASI_W1_Individual_data.dta"))
  st_rp <- lasi_state(data_dir = tempfile(), dta_dir = raw_dir)
  expect_equal(st_rp$state, "raw_partial")
  expect_equal(st_rp$raw$found_tables, "individual")

  # built_degraded: parquet without labels.duckdb
  deg_dir <- withr::local_tempdir()
  c0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(c0, sprintf("COPY (SELECT 1 AS stateid) TO '%s' (FORMAT PARQUET)", file.path(deg_dir, "individual.parquet")))
  DBI::dbDisconnect(c0, shutdown = TRUE)
  st_deg <- lasi_state(data_dir = deg_dir)
  expect_equal(st_deg$state, "built_degraded")
  expect_false(st_deg$built$labels_ok)

  con <- .lasi_test_fixture()
  ddir <- attr(con, "lasi_data_dir")
  st_bp <- lasi_state(data_dir = ddir)
  expect_equal(st_bp$state, "built_partial")
  expect_true(st_bp$built$labels_ok)

  st_con <- lasi_state(con = con)
  expect_equal(st_con$state, "connected")
  expect_true(st_con$ready)

  lasi_disconnect(con)
  expect_no_error(lasi_disconnect(con))

  st_disc <- lasi_state(con = con)
  expect_equal(st_disc$state, "disconnected")
  expect_error(lasi_table(con, "individual"), class = "lasi_con_closed")
  expect_error(lasi_codebook(con, browse = FALSE), class = "lasi_con_closed")
  expect_error(lasi_table(list(), "individual"), class = "lasi_con_invalid")
})

test_that("lasi_build commits labels transactionally AFTER Parquet swap and records manifest", {
  skip_if_not_installed("haven")
  skip_if_not_installed("arrow")
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  st_dir <- file.path(root, "Lasi_Wave1_States_and_UTs")
  dir.create(st_dir, recursive = TRUE)

  ind <- tibble::tibble(
    hhid = c("H1", "H2"), prim_key = c("P1", "P2"),
    stateid = c(1L, 2L), residence = c(1L, 2L), ssuid = c(1L, 2L),
    indiaindividualweight = c(1, 1),
    ht002 = haven::labelled(c(1L, 2L), c(Yes = 1, No = 2), label = "Hypertension")
  )
  haven::write_dta(ind, file.path(st_dir, "3_LASI_W1_Individual_data.dta"))
  suppressMessages(lasi_build(root, out, threads = 1L))

  c0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(out, "labels.duckdb"), read_only = TRUE)
  mf <- DBI::dbGetQuery(c0, "SELECT * FROM meta_build_manifest")
  DBI::dbDisconnect(c0, shutdown = TRUE)
  expect_equal(mf$table_name, "individual")
  expect_equal(mf$status, "committed")
  expect_equal(as.integer(mf$rows), 2L)

  # corrupt rebuild must not clobber the previous labels
  writeLines("not a valid dta", file.path(st_dir, "3_LASI_W1_Individual_data.dta"))
  expect_error(suppressMessages(lasi_build(root, out, threads = 1L)))

  c1 <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(out, "labels.duckdb"), read_only = TRUE)
  on.exit(DBI::dbDisconnect(c1, shutdown = TRUE), add = TRUE)
  vl <- DBI::dbGetQuery(c1, "SELECT * FROM meta_variable_labels WHERE table_name = 'individual'")
  expect_true("ht002" %in% vl$variable)
})

test_that("lasi_download aborts cleanly in headless mode when no URL or zip is given", {
  withr::local_options(lasi.non_interactive = TRUE)
  withr::local_envvar(LASI_DATA_URL = NA)
  dest <- withr::local_tempdir()
  expect_error(lasi_download(dest), class = "lasi_url_missing")
})
