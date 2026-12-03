#!/usr/bin/env Rscript
# Usage: Rscript inst/scripts/download_factsheet.R [dest_dir] [--states] [--overwrite]

args <- commandArgs(trailingOnly = TRUE)
flags <- args[grepl("^--", args)]
pos <- args[!grepl("^--", args)]
dest <- if (length(pos) >= 1L && nzchar(pos[[1L]])) pos[[1L]] else "data-raw/factsheet"

lasi::lasi_download_factsheet(
  dest,
  include_states = "--states" %in% flags,
  overwrite = "--overwrite" %in% flags
)
