test_that("lasi_document_urls lists verified IIPS PDFs and lasi_download_factsheet skips existing PDF", {
  urls <- lasi_document_urls()
  expect_s3_class(urls, "tbl_df")
  expect_true(all(c("doc", "category", "filename", "description", "url", "source") %in% names(urls)))
  expect_true(all(c("factsheet_india", "factsheet_states", "individual_questionnaire", "household_questionnaire") %in% urls$doc))
  expect_true(all(startsWith(urls$url, "https://www.iipsindia.ac.in/")))

  dest <- withr::local_tempdir()
  fs_fname <- urls$filename[urls$doc == "factsheet_india"]
  pdf_path <- file.path(dest, fs_fname)
  writeLines("%PDF-1.4", pdf_path)

  res <- suppressMessages(lasi_download_factsheet(dest, overwrite = FALSE))
  expect_equal(res$doc, "factsheet_india")
  expect_false(res$downloaded)
  expect_equal(res$path, normalizePath(pdf_path))
})

test_that("lasi_download unpacks local zip archives, checks tables, and resolves LASI_DATA_URL", {
  src <- withr::local_tempdir()
  dta_path <- file.path(src, "3_LASI_W1_Individual_data.dta")
  haven::write_dta(tibble::tibble(hhid = "H1", prim_key = "P1", dm005 = 55L), dta_path)
  zip_path <- file.path(src, "lasi_wave1.zip")
  utils::zip(zip_path, dta_path, flags = "-qj")

  dest <- withr::local_tempdir()
  out <- suppressMessages(lasi_download(dest, urls = zip_path))
  expect_identical(out, normalizePath(dest))
  expect_true(file.exists(file.path(dest, "3_LASI_W1_Individual_data.dta")))

  expect_message(lasi_download(dest, urls = zip_path), "already")

  # explicit urls beat LASI_DATA_URL
  withr::local_envvar(LASI_DATA_URL = zip_path)
  expect_equal(.lasi_resolve_urls(NULL), zip_path)
  expect_equal(.lasi_resolve_urls("https://example.org/override.zip"), "https://example.org/override.zip")
})

test_that("lasi_install_cli writes an executable launcher", {
  dir <- withr::local_tempdir()
  expect_message(path <- lasi_install_cli(dir), "Installed")
  expect_true(file.exists(path))
  expect_error(lasi_install_cli(dir), "overwrite")
  expect_no_error(suppressMessages(lasi_install_cli(dir, overwrite = TRUE)))
})
