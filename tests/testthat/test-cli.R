run <- function(...) .lasi_cli_main(c(..., "--no-color"))
text <- function(expr) paste(capture.output(expr), collapse = "\n")

test_that("lasi_install_cli() writes a launcher that runs the CLI and blocks -e injection", {
  expect_true(file.exists(lasi_cli_path()))
  dir <- withr::local_tempdir()
  expect_message(path <- lasi_install_cli(dir), "Installed")
  expect_true(file.exists(path))
  expect_error(lasi_install_cli(dir), "overwrite")
  expect_no_error(suppressMessages(lasi_install_cli(dir, overwrite = TRUE)))
  skip_on_cran()
  skip_on_os("windows")
  out <- system2(path, "help", stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("download", out)))
  inj <- suppressWarnings(
    system2(path, shQuote(c("-e", "cat('INJECTED')")), stdout = TRUE, stderr = TRUE)
  )
  expect_false(any(grepl("INJECTED", inj, fixed = TRUE)))
  expect_true(any(grepl("Unknown command", inj, fixed = TRUE)))
})

test_that("lasi_install_cli() does not write to the home directory without consent", {
  withr::local_options(lasi.non_interactive = TRUE)
  expect_error(lasi_install_cli(), "No launcher directory")
})

test_that("CLI discovery commands work without microdata", {
  withr::local_envvar(LASI_DATA_DIR = "")
  expect_match(text(expect_equal(run("help"), 0L)), "Usage: lasi", fixed = TRUE)
  expect_match(text(run("version")), "lasi", fixed = TRUE)
  expect_match(text(run("completion", "bash")), "india state", fixed = TRUE)
  expect_match(text(run("completion", "zsh")), "#compdef lasi", fixed = TRUE)

  expect_match(text(run("indicators")), "adl_any", fixed = TRUE)
  expect_match(text(run("indicators", "hypertension")), "measured_hypertension", fixed = TRUE)
  expect_match(text(run("indicators", "hypertnsion", "--fuzzy")), "measured_hypertension", fixed = TRUE)
  expect_message(text(run("indicators", "hypertnsion")), "--fuzzy")
  expect_match(text(run("explain", "measured_hypertension", "--data-dir", tempfile())), "hypertension")
  expect_match(text(run("crosswalk", "hypertension")), "comparability", fixed = TRUE)
  expect_match(text(run("domains")), "biomarkers", fixed = TRUE)
  expect_match(text(run("domains", "biomarkers")), "individual", fixed = TRUE)

  expect_error(run("no-such-cmd"), "Unknown command")
  expect_error(run("indicators", "--bogus"), "Unknown option")
  expect_error(run("indicators", "--topic"), "requires a value")
  expect_error(run("estimate", "adl_any", "--sort", "up"), "desc or asc")
  expect_error(run("domains", "nope"), "Unknown domain")
})

test_that("CLI analysis and exports work on a built fixture", {
  con <- .lasi_test_fixture()
  dir <- attr(con, "lasi_data_dir")
  on_data <- function(...) run(..., "--data-dir", dir)

  expect_match(text(run("status", dir)), "individual", fixed = TRUE)
  expect_match(text(on_data("state")), "lasi_state: ", fixed = TRUE)
  expect_match(text(on_data("vars", "hypertension")), "ht002", fixed = TRUE)
  expect_match(text(on_data("labels", "dm003")), "Female", fixed = TRUE)

  # 1 of 4 persons has ht002 == 1
  est <- text(on_data("estimate", "hypertension_diagnosed"))
  expect_match(est, "25", fixed = TRUE)
  out <- withr::local_tempdir()
  csv <- file.path(out, "e.csv")
  suppressMessages(on_data("estimate", "hypertension_diagnosed", "--state", "kerala", "--out", csv))
  res <- utils::read.csv(csv)
  expect_equal(res$state, "Kerala")
  expect_equal(res$value, 25)

  expect_match(text(on_data("summary", "demographics", "dm003", "--weighted")), "50.00", fixed = TRUE)
  avg <- text(on_data("summary", "demographics", "dm005", "--by", "residence"))
  expect_match(avg, "52.00", fixed = TRUE)
  expect_match(avg, "Rural", fixed = TRUE)
  expect_error(on_data("summary", "demographics", "nope"), "Not in domain")

  for (ext in c("tsv", "json", "parquet", "duckdb")) {
    f <- file.path(out, paste0("i.", ext))
    expect_message(run("indicators", "--out", f), "Wrote 30 rows")
    expect_true(file.exists(f))
  }
})

test_that("a wrong --data-dir never reads other data", {
  good <- withr::local_tempdir()
  file.create(file.path(good, "individual.parquet"))
  withr::local_envvar(LASI_DATA_DIR = good)
  expect_equal(.lasi_cli_resolve_data_dir(), normalizePath(good))
  expect_error(.lasi_cli_resolve_data_dir(tempfile("no_data_")), "no Parquet files")
})

test_that("CLI options that cannot apply are errors", {
  dir <- attr(.lasi_test_fixture(), "lasi_data_dir")
  est <- function(...) run("estimate", "hypertension_diagnosed", ..., "--data-dir", dir)
  expect_error(est("--level", "india", "--state", "Kerala"), "needs estimates by state")
  expect_error(est("--state", "Keralla"), "No state matches")
  expect_error(run("vars", "age", "--table", "nosuch", "--data-dir", dir), "Unknown table")
  expect_error(run("status", dir, "extra"), "Unexpected argument")
})

test_that("summary does not average a variable with value labels", {
  con <- .lasi_test_fixture()
  coded <- DBI::dbGetQuery(con, "SELECT DISTINCT variable FROM labels.meta_value_labels")$variable
  var <- intersect(setdiff(LASI_DOMAINS$demographics$vars, LASI_DOMAINS$demographics$decode_vars), coded)
  vars <- intersect(var, colnames(lasi_domain(con, "demographics", decode = FALSE)))
  skip_if(!length(vars))
  expect_true("pct" %in% names(.lasi_cli_run_summary(con, "demographics", vars[1])))
})

test_that("help lists every command and every option", {
  withr::local_envvar(COLUMNS = "80")
  help <- text(run("help"))
  cmds <- .lasi_cli_commands()
  for (nm in names(cmds)) expect_match(help, paste0("(^|\n)  ", nm, " "))
  for (o in unique(unlist(lapply(cmds, `[[`, "opts")))) expect_match(help, paste0("--", o, "\\b"))
  expect_error(run("summary"), "lasi summary <domain> <var>", fixed = TRUE)
})
