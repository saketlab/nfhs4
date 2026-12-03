#!/usr/bin/env Rscript
# Download the official NFHS-4 (2015-16) India Fact Sheet PDF (OF31).
# Usage: Rscript inst/scripts/download_factsheet.R [dest_dir] [--overwrite]

args <- commandArgs(trailingOnly = TRUE)
dest <- if (length(args) >= 1L && nzchar(args[[1L]])) args[[1L]] else "data-raw/factsheet"
nfhs4::nfhs4_download_factsheet(dest, overwrite = "--overwrite" %in% args)
