test_that("lasi_build enforces <8GB RAM budget before reading data and validates memory args", {
  skip_if_not_installed("haven")
  skip_if_not_installed("arrow")
  out <- withr::local_tempdir()

  expect_error(lasi_build("x", out, chunk_size = 0), "chunk_size")
  expect_error(lasi_build("x", out, chunk_size = NA), "chunk_size")
  expect_error(lasi_build("x", out, threads = 0), "threads")
  expect_error(lasi_build("x", out, chunk_bytes = 1), "chunk_bytes")
  expect_error(lasi_build("x", out, memory_limit = "plenty"), "memory_limit")
  expect_error(lasi_build("x", out, max_memory = "lots"), "max_memory")

  expect_lte(.lasi_build_peak_bytes(1e9, "512MB"), 6e9)
  expect_error(lasi_build("x", out, chunk_bytes = 2e9), "max_memory")
  expect_error(lasi_build("x", out, memory_limit = "4GB"), "max_memory")
  expect_error(lasi_build("x", out, max_memory = "2GB"), "max_memory")
})

test_that(".lasi_rows_per_chunk keeps wide tables inside byte budget", {
  expect_equal(.lasi_rows_per_chunk(2500L, 50000L, 100e6), 5000L)
  expect_equal(.lasi_rows_per_chunk(100L, 50000L, 100e6), 50000L)
  expect_equal(.lasi_rows_per_chunk(1e6, 50000L, 100e6), 12L)

  for (n_cols in c(5L, 200L, 1500L, 3500L, 6500L)) {
    expect_lte(.lasi_rows_per_chunk(n_cols, 50000L, 100e6) * n_cols * 8, 100e6)
    expect_gte(.lasi_rows_per_chunk(n_cols, 50000L, 100e6), 1L)
  }
})

test_that("lasi_build streams multi-chunk Stata files accurately with small chunk_size", {
  skip_if_not_installed("haven")
  skip_if_not_installed("arrow")
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  st_dir <- file.path(root, "Lasi_Wave1_States_and_UTs")
  dir.create(st_dir, recursive = TRUE)

  n <- 23L
  ind <- tibble::tibble(
    hhid = sprintf("H%02d", 1:n),
    prim_key = sprintf("P%02d", 1:n),
    stateid = rep(1:2, length.out = n),
    residence = rep(1:2, length.out = n),
    ssuid = rep(1:4, length.out = n),
    indiaindividualweight = rep(1.0, n),
    ht002 = rep(c(1L, 2L), length.out = n)
  )
  haven::write_dta(ind, file.path(st_dir, "3_LASI_W1_Individual_data.dta"))

  # 5 chunks: 5+5+5+5+3
  suppressMessages(lasi_build(root, out, chunk_size = 5L, memory_limit = "128MB", threads = 1L))
  con <- suppressMessages(lasi_connect(out, memory_limit = "64MB", threads = 1L))
  withr::defer(lasi_disconnect(con))
  got <- dplyr::collect(lasi_table(con, "individual"))
  expect_equal(nrow(got), n)
  expect_equal(got$prim_key, ind$prim_key)
  expect_equal(got$ht002, ind$ht002)
})

test_that("lasi_connect enforces default <2GB memory_limit, spill dir, and tight-RAM out-of-core queries", {
  dir <- withr::local_tempdir()
  spill <- withr::local_tempdir()
  con0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(con0, sprintf(
    "COPY (SELECT i AS id, (i %% 35) + 1 AS stateid, (i %% 2) + 1 AS residence,
            CASE WHEN i %% 4 = 0 THEN 1 ELSE 2 END AS ht002,
            CASE WHEN i %% 2 = 0 THEN 50 ELSE 65 END AS dm005,
            (i %% 2) + 1 AS dm003,
            1.0 AS indiaindividualweight, 1.0 AS stateindividualweight
     FROM range(5000) t(i)) TO '%s' (FORMAT PARQUET)",
    file.path(dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con0, shutdown = TRUE)

  expect_error(lasi_connect(dir, memory_limit = "lots"), "memory_limit")
  expect_error(lasi_connect(dir, threads = 0), "threads")

  expect_lte(.lasi_parse_bytes(eval(formals(lasi_connect)$memory_limit)), 2e9)

  con <- suppressWarnings(lasi_connect(dir, memory_limit = "64MB", temp_directory = spill, threads = 1L))
  settings <- DBI::dbGetQuery(
    con,
    "SELECT name, value FROM duckdb_settings() WHERE name IN ('memory_limit', 'temp_directory', 'threads')"
  )
  vals <- stats::setNames(settings$value, settings$name)
  expect_equal(as.numeric(sub(" .*", "", vals[["memory_limit"]])), 64e6 / 2^20, tolerance = 0.05)
  expect_equal(normalizePath(vals[["temp_directory"]]), normalizePath(spill))
  expect_equal(as.integer(vals[["threads"]]), 1L)

  lazy_tbl <- lasi_table(con, "individual")
  expect_s3_class(lazy_tbl, "tbl_lazy")

  wm <- lasi_weighted_mean(lazy_tbl, htn = ht002 == 1, scale = 100)
  expect_equal(wm$n, 5000L)
  expect_equal(wm$htn, 25)

  fs <- lasi_factsheet(con, level = "india", by = "total", indicators = "hypertension_diagnosed")
  expect_equal(fs$n, 5000L)
  expect_equal(fs$value, 25)

  lasi_disconnect(con)
  expect_false(DBI::dbIsValid(con))
})
