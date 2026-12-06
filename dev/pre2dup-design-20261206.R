#!/usr/bin/env Rscript
#
# Make the approved PRE2DUP design and the PRE2DUP group map from the files of
# inst/2023-mht/pre2dup_evidence_20261204/. Run it from the package root:
#
#     Rscript dev/pre2dup-design-20261206.R
#
# - rxpre2dup_design_20261206.xlsx holds the 215 rows of the sheet packages of
#   rxpre2dup_design_proposed.xlsx. Each row has status "approved", and its
#   source states the approval date. Every other cell is unchanged.
# - pre2dup_groups_20261206.csv lists the bases (product_category, atc, lform)
#   that groups.csv flags as inconsistent. The column form of groups.csv is
#   the lform.
#
# The workbook has no creator, so docProps names no user.
# tests/testthat/test-v20261206-pre2dup-design.R checks both files.

evidence_dir <- file.path("inst", "2023-mht", "pre2dup_evidence_20261204")
out_dir <- file.path("inst", "2023-mht")

approval_note <- "approved 2026-12-06 by the package maintainer"

# DESIGN ====

design <- as.data.frame(readxl::read_excel(
  file.path(evidence_dir, "rxpre2dup_design_proposed.xlsx"),
  sheet = "packages"
))
stopifnot(nrow(design) == 215L, all(design$status == "auto"))
design$status <- "approved"
design$source <- paste0(design$source, "; ", approval_note)

wb <- openxlsx::createWorkbook(creator = "")
openxlsx::addWorksheet(wb, "packages")
openxlsx::writeData(wb, "packages", design)
openxlsx::saveWorkbook(
  wb,
  file.path(out_dir, "rxpre2dup_design_20261206.xlsx"),
  overwrite = TRUE
)

# GROUP MAP ====

groups <- data.table::fread(
  file.path(evidence_dir, "groups.csv"),
  encoding = "UTF-8",
  na.strings = ""
)
split <- groups[inconsistent %in% TRUE, .(product_category, atc, lform = form)]
stopifnot(nrow(split) == 6L)
data.table::fwrite(split, file.path(out_dir, "pre2dup_groups_20261206.csv"))

cat("wrote", nrow(design), "design rows and", nrow(split), "split bases\n")
