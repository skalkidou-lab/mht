# The approved PRE2DUP design and the PRE2DUP group map of inst/2023-mht/,
# checked against the evidence files of inst/2023-mht/pre2dup_evidence_20261204/.
#
# The option mht.pre2dup_design_dir redirects the tests to a folder with copies
# of rxpre2dup_design_20261206.xlsx and pre2dup_groups_20261206.csv. CI does
# not set it, so it reads the shipped files.

pre2dup_design_file <- "rxpre2dup_design_20261206.xlsx"
pre2dup_groups_file <- "pre2dup_groups_20261206.csv"
pre2dup_design_approval <- "; approved 2026-12-06 by the package maintainer"
pre2dup_design_private <- c("ricwh", "/home", "argos", "rudbeck")

# The folder that holds the two dated files.
pre2dup_design_dir <- function() {
  return(getOption(
    "mht.pre2dup_design_dir",
    system.file("2023-mht", package = "mht")
  ))
}

# The folder of the plan 1 evidence. It is always the shipped one.
pre2dup_design_evidence_dir <- function() {
  return(system.file("2023-mht", "pre2dup_evidence_20261204", package = "mht"))
}

# The sheet packages of a workbook as a data.frame.
pre2dup_design_sheet <- function(path) {
  return(as.data.frame(suppressMessages(readxl::read_excel(
    path,
    sheet = "packages"
  ))))
}

pre2dup_design_read_csv <- function(path) {
  return(data.table::fread(path, encoding = "UTF-8", na.strings = ""))
}

test_that("the approved design has the 215 proposed rows", {
  d <- pre2dup_design_sheet(file.path(
    pre2dup_design_dir(),
    pre2dup_design_file
  ))
  expect_identical(nrow(d), 215L)
})

test_that("every approved row equals its proposed row except status and source", {
  d <- pre2dup_design_sheet(file.path(
    pre2dup_design_dir(),
    pre2dup_design_file
  ))
  p <- pre2dup_design_sheet(file.path(
    pre2dup_design_evidence_dir(),
    "rxpre2dup_design_proposed.xlsx"
  ))
  expect_identical(names(d), names(p))
  keep <- setdiff(names(p), c("status", "source"))
  expect_identical(d[keep], p[keep])
  expect_identical(d$source, paste0(p$source, pre2dup_design_approval))
})

test_that("every approved row has status approved", {
  d <- pre2dup_design_sheet(file.path(
    pre2dup_design_dir(),
    pre2dup_design_file
  ))
  expect_identical(nrow(d), 215L)
  expect_true(all(d$status == "approved"))
})

test_that("swereg::rxpre2dup_read_design() accepts the approved design", {
  testthat::skip_if_not_installed("swereg", minimum_version = "27.3.27")
  path <- file.path(pre2dup_design_dir(), pre2dup_design_file)
  x <- swereg::rxpre2dup_read_design(path)
  expect_identical(nrow(x), 215L)
  expect_true(all(x$status == "approved"))
})

test_that("no zip member of the approved design names a private string", {
  path <- file.path(pre2dup_design_dir(), pre2dup_design_file)
  dir <- tempfile("pre2dup-design-")
  on.exit(unlink(dir, recursive = TRUE))
  members <- utils::unzip(path, list = TRUE)$Name
  utils::unzip(path, exdir = dir)
  expect_true("docProps/core.xml" %in% members)
  # A directory entry has no content.
  members <- members[!grepl("/$", members)]
  for (m in members) {
    f <- file.path(dir, m)
    bytes <- readBin(f, "raw", file.size(f))
    # A binary member can hold NUL bytes, which rawToChar() refuses.
    bytes[bytes == as.raw(0)] <- as.raw(32)
    text <- tolower(rawToChar(bytes))
    for (p in pre2dup_design_private) {
      expect_false(
        grepl(p, text, fixed = TRUE),
        label = paste0("zip member ", m, " contains '", p, "'")
      )
    }
  }
})

test_that("the group map lists exactly the 6 inconsistent bases of groups.csv", {
  map <- pre2dup_design_read_csv(file.path(
    pre2dup_design_dir(),
    pre2dup_groups_file
  ))
  g <- pre2dup_design_read_csv(file.path(
    pre2dup_design_evidence_dir(),
    "groups.csv"
  ))
  want <- g[inconsistent %in% TRUE, .(product_category, atc, lform = form)]
  expect_identical(nrow(want), 6L)
  expect_identical(names(map), c("product_category", "atc", "lform"))
  expect_identical(nrow(map), 6L)
  expect_identical(anyDuplicated(map), 0L)
  data.table::setkeyv(map, names(map))
  data.table::setkeyv(want, names(want))
  expect_identical(map, want)
})
