#!/usr/bin/env Rscript
#
# Make the approved PRE2DUP design of 2026-12-18. Run it from the package
# root:
#
#     Rscript dev/pre2dup-design-20261218.R
#
# - rxpre2dup_design_20261218.xlsx holds the 237 rows of
#   rxpre2dup_design_20261207.xlsx unchanged, then one row per row of
#   pre2dup_licence_units_20261218.csv.
# - A licence row has pack_ddd = unit_ddd, form "Kapsel, mjuk", the three
#   durations of the licence table, and status "approved".
# - The licence table gives the refill intervals of the oral 100 mg licence
#   products. add_lmed_v20261218() turns each licence dispensing of these
#   products into one unit of unit_ddd, so that PRE2DUP matches it to its row.
#
# The workbook has no creator, so docProps names no user.
# tests/testthat/test-v20261218.R checks the design and the licence table.

out_dir <- file.path("inst", "2023-mht")

approval_note <- "approved 2026-12-18 by the package maintainer"
licence_source <- paste0(
  "measured licence refill interval, pre2dup_licence_units_20261218.csv; ",
  approval_note
)

# DESIGN OF 2026-12-07 ====

old <- as.data.frame(readxl::read_excel(
  file.path(out_dir, "rxpre2dup_design_20261207.xlsx"),
  sheet = "packages"
))
stopifnot(nrow(old) == 237L)

# LICENCE ROWS ====

units <- utils::read.csv(
  file.path(out_dir, "pre2dup_licence_units_20261218.csv"),
  colClasses = "character",
  encoding = "UTF-8"
)
stopifnot(nrow(units) == 3L)

licence <- data.frame(
  atc = units$atc,
  produkt = units$produkt,
  lnmn = units$lnmn,
  pack_ddd = as.numeric(units$unit_ddd),
  form = "Kapsel, mjuk",
  dur_min = as.numeric(units$dur_min),
  dur_usual = as.numeric(units$dur_usual),
  dur_max = as.numeric(units$dur_max),
  status = "approved",
  source = licence_source,
  note = NA_character_
)
stopifnot(identical(names(licence), names(old)))

design <- rbind(old, licence)

wb <- openxlsx::createWorkbook(creator = "")
openxlsx::addWorksheet(wb, "packages")
openxlsx::writeData(wb, "packages", design)
openxlsx::saveWorkbook(
  wb,
  file.path(out_dir, "rxpre2dup_design_20261218.xlsx"),
  overwrite = TRUE
)

cat("wrote", nrow(design), "design rows\n")
