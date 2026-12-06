#!/usr/bin/env Rscript
#
# Make the approved PRE2DUP design of 2026-12-07 from the evidence of all
# 2,194 LMED batches in inst/2023-mht/pre2dup_evidence_20261207/. Run it from
# the package root:
#
#     Rscript dev/pre2dup-design-20261207.R
#
# - The evidence folder holds byte copies of the 6 files of the all-batch run
#   in the study's data repository. MANIFEST.md5 gives the md5 of each file,
#   in the format of md5sum.
# - rxpre2dup_design_20261207.xlsx holds the 237 rows of the sheet packages of
#   rxpre2dup_design_proposed.xlsx. Each row has status "approved", and its
#   source states the approval date. Every other cell is unchanged.
# - The group map stays inst/2023-mht/pre2dup_groups_20261206.csv.
#
# The workbook has no creator, so docProps names no user.
# tests/testthat/test-v20261207.R checks the design and the evidence folder.

evidence_dir <- file.path("inst", "2023-mht", "pre2dup_evidence_20261207")
out_dir <- file.path("inst", "2023-mht")

approval_note <- "approved 2026-12-07 by the package maintainer"

# EVIDENCE ====

manifest <- read.table(
  file.path(evidence_dir, "MANIFEST.md5"),
  col.names = c("md5", "file"),
  colClasses = "character"
)
stopifnot(
  nrow(manifest) == 6L,
  identical(
    unname(tools::md5sum(file.path(evidence_dir, manifest$file))),
    manifest$md5
  )
)

# DESIGN ====

design <- as.data.frame(readxl::read_excel(
  file.path(evidence_dir, "rxpre2dup_design_proposed.xlsx"),
  sheet = "packages"
))
stopifnot(nrow(design) == 237L, all(design$status == "auto"))
design$status <- "approved"
design$source <- paste0(design$source, "; ", approval_note)

wb <- openxlsx::createWorkbook(creator = "")
openxlsx::addWorksheet(wb, "packages")
openxlsx::writeData(wb, "packages", design)
openxlsx::saveWorkbook(
  wb,
  file.path(out_dir, "rxpre2dup_design_20261207.xlsx"),
  overwrite = TRUE
)

cat("wrote", nrow(design), "design rows\n")
