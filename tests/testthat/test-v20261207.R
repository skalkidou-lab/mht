# The PRE2DUP design of 2026-12-07, the evidence folder it comes from, and the
# entry points add_lmed_v20261207() and pre2dup_comparison_v20261207().
#
# The option mht.pre2dup_design_dir_20261207 redirects the design tests to a
# folder with a copy of rxpre2dup_design_20261207.xlsx, and the option
# mht.pre2dup_evidence_dir_20261207 redirects the evidence tests to a copy of
# the evidence folder. CI sets neither, so it reads the shipped files.
#
# These tests do not call skip_on_cran(). The discriminator runs them
# non-interactively and without NOT_CRAN, where skip_on_cran() skips them.

p5_design_file <- "rxpre2dup_design_20261207.xlsx"
p5_approval <- "; approved 2026-12-07 by the package maintainer"
p5_private <- c("ricwh", "/home", "argos", "rudbeck")
p5_evidence_files <- c(
  "days_per_ddd.csv",
  "false_stops.csv",
  "groups.csv",
  "packages.csv",
  "provenance.csv",
  "rxpre2dup_design_proposed.xlsx"
)
p5_first <- as.Date("2020-01-06")

p5_design_path <- function() {
  dir <- getOption(
    "mht.pre2dup_design_dir_20261207",
    system.file("2023-mht", package = "mht")
  )
  return(file.path(dir, p5_design_file))
}

p5_evidence_dir <- function() {
  return(getOption(
    "mht.pre2dup_evidence_dir_20261207",
    system.file("2023-mht", "pre2dup_evidence_20261207", package = "mht")
  ))
}

# The sheet packages of a workbook as a data.frame.
p5_sheet <- function(path) {
  return(as.data.frame(suppressMessages(readxl::read_excel(
    path,
    sheet = "packages"
  ))))
}

p5_disp <- function(lopnr, produkt, atc, lnmn, lform, edatum, fddd) {
  return(data.table::data.table(
    lopnr = lopnr,
    edatum = edatum,
    atc = atc,
    produkt = produkt,
    fddd = fddd,
    lnmn = lnmn,
    antal = 1,
    lform = lform
  ))
}

# Two packages whose design rows are the same in both designs.
p5_vagifem <- function(lopnr, edatum) {
  return(p5_disp(
    lopnr,
    "Vagifem®",
    "G03CA03",
    "Vagifem vagtabl 25mkg NovoNord",
    "Vaginaltablett",
    edatum,
    15
  ))
}

p5_estradot <- function(lopnr, edatum) {
  return(p5_disp(
    lopnr,
    "Estradot",
    "G03CA03",
    "Estradot, depotplåster 50 mikrogram/24 timmar Orifarm AB",
    "Depotplåster",
    edatum,
    84
  ))
}

# A C5 package with a row in the design of 2026-12-07 only.
p5_duphaston <- function(lopnr, edatum) {
  return(p5_disp(
    lopnr,
    "Duphaston®",
    "G03DB01",
    "Duphaston tabl 5mg",
    "Tablett",
    edatum,
    50
  ))
}

# A Divigel pack of 91 DDD, which matches no row of either design.
p5_divigel <- function(lopnr, edatum) {
  return(p5_disp(
    lopnr,
    "Divigel",
    "G03CA03",
    "Divigel, gel 1 mg",
    "Gel",
    edatum,
    91
  ))
}

p5_no_stays <- function() {
  return(data.table::data.table(
    lopnr = integer(0),
    indatum = as.Date(character(0)),
    utdatum = as.Date(character(0))
  ))
}

p5_skeleton <- function(ids, n = 80L) {
  w <- cstime::date_to_isoyearweek_c(p5_first + 7L * (seq_len(n) - 1L))
  return(data.table::data.table(
    id = rep(ids, each = n),
    isoyearweek = rep(w, length(ids))
  ))
}

# Every category except the intrauterine devices D3 and E1.
p5_cats <- setdiff(
  c(
    paste0("A", 1:7),
    paste0("B", 1:12),
    paste0("C", 1:5),
    paste0("D", 1:4),
    "E1",
    "F1",
    "H1",
    "I1",
    "I2"
  ),
  c("D3", "E1")
)

# Run one entry point on a new skeleton of `ids`.
p5_run <- function(fun, lmed, ids) {
  s <- p5_skeleton(ids)
  fun(s, lmed, p5_no_stays(), pre2dup_categories = p5_cats, verbose = FALSE)
  return(s)
}

# DESIGN ====

test_that("the design of 2026-12-07 has the 237 proposed rows", {
  d <- p5_sheet(p5_design_path())
  expect_identical(nrow(d), 237L)
})

test_that("every design row equals its proposed row except status and source", {
  d <- p5_sheet(p5_design_path())
  p <- p5_sheet(file.path(p5_evidence_dir(), "rxpre2dup_design_proposed.xlsx"))
  expect_identical(nrow(p), 237L)
  expect_identical(names(d), names(p))
  keep <- setdiff(names(p), c("status", "source"))
  expect_identical(d[keep], p[keep])
  expect_identical(d$source, paste0(p$source, p5_approval))
})

test_that("every design row of 2026-12-07 has status approved", {
  d <- p5_sheet(p5_design_path())
  expect_identical(nrow(d), 237L)
  expect_true(all(d$status == "approved"))
})

test_that("swereg::rxpre2dup_read_design() accepts the design of 2026-12-07", {
  testthat::skip_if_not_installed("swereg", minimum_version = "27.3.27")
  x <- swereg::rxpre2dup_read_design(p5_design_path())
  expect_identical(nrow(x), 237L)
  expect_true(all(x$status == "approved"))
})

test_that("no zip member of the design of 2026-12-07 names a private string", {
  path <- p5_design_path()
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
    for (p in p5_private) {
      expect_false(
        grepl(p, text, fixed = TRUE),
        label = paste0("zip member ", m, " contains '", p, "'")
      )
    }
  }
})

# EVIDENCE ====

test_that("the shipped evidence of 2026-12-07 equals its manifest", {
  dir <- p5_evidence_dir()
  manifest <- utils::read.table(
    file.path(dir, "MANIFEST.md5"),
    col.names = c("md5", "file"),
    colClasses = "character"
  )
  expect_identical(sort(manifest$file), sort(p5_evidence_files))
  expect_identical(
    sort(list.files(dir)),
    sort(c(p5_evidence_files, "MANIFEST.md5"))
  )
  expect_identical(
    unname(tools::md5sum(file.path(dir, manifest$file))),
    manifest$md5
  )
})

# ENTRY POINTS ====

test_that("add_lmed_v20261207() equals add_lmed_v20261206() on packages in both designs", {
  lmed <- rbind(
    p5_vagifem(1L, p5_first + 56L * (0:6)),
    p5_estradot(2L, p5_first + 84L * (0:5))
  )
  old <- p5_run(add_lmed_v20261206, lmed, 1:3)
  new <- p5_run(add_lmed_v20261207, lmed, 1:3)
  expect_identical(names(new), names(old))
  for (col in names(old)) {
    expect_identical(new[[col]], old[[col]], label = col)
  }
  expect_identical(
    attr(new, "pre2dup_coverage"),
    attr(old, "pre2dup_coverage")
  )
  expect_identical(attr(new, "pre2dup_coverage")$coverage, c(1, 1))
})

test_that("add_lmed_v20261207() uses the Duphaston row that only its design holds", {
  old_design <- p5_sheet(system.file(
    "2023-mht",
    "rxpre2dup_design_20261206.xlsx",
    package = "mht"
  ))
  new_design <- p5_sheet(p5_design_path())
  is_row <- function(d) {
    return(d$atc == "G03DB01" & d$lnmn == "Duphaston tabl 5mg")
  }
  expect_identical(sum(is_row(old_design)), 0L)
  expect_identical(sum(is_row(new_design)), 1L)

  lmed <- rbind(
    p5_estradot(1L, p5_first + 84L * (0:6)),
    p5_duphaston(1L, p5_first + 70L * (0:5))
  )
  old <- p5_run(add_lmed_v20261206, lmed, 1L)
  new <- p5_run(add_lmed_v20261207, lmed, 1L)
  # The groups are Estradot (A1) and Duphaston (C5), in that order.
  expect_identical(attr(old, "pre2dup_coverage")$coverage, c(1, 0))
  expect_identical(attr(new, "pre2dup_coverage")$coverage, c(1, 1))
  expect_identical(attr(new, "pre2dup_coverage")$n_purchases, c(7L, 6L))

  # The set without PRE2DUP does not read the design.
  same <- grep("pre2dup", names(old), value = TRUE, invert = TRUE)
  for (col in same) {
    expect_identical(new[[col]], old[[col]], label = col)
  }
  differ <- vapply(
    paste0("approachpre2dup", 1:6),
    function(col) return(sum(new[[col]] != old[[col]])),
    integer(1)
  )
  expect_identical(
    unname(differ),
    c(0L, 0L, 38L, 38L, 38L, 0L)
  )
})

# The provenance of one run, as a function of the key.
p5_provenance <- function(lmed, ids, min_cell) {
  out <- pre2dup_comparison_v20261207(
    lmed,
    p5_no_stays(),
    ids = ids,
    pre2dup_categories = p5_cats,
    min_cell = min_cell
  )
  prov <- out$provenance
  return(function(k) {
    return(prov$value[prov$key == k])
  })
}

# Person 1: 7 Vagifem purchases that match a design row. Person 2: 5 Divigel
# purchases that match none.
p5_one_each <- function() {
  return(rbind(
    p5_vagifem(1L, p5_first + 56L * (0:6)),
    p5_divigel(2L, p5_first + 91L * (0:4))
  ))
}

test_that("pre2dup_comparison_v20261207() gives the exact purchase totals at min_cell = 1", {
  prov <- pre2dup_comparison_v20261207(
    p5_one_each(),
    p5_no_stays(),
    ids = 1:2,
    pre2dup_categories = p5_cats,
    min_cell = 1
  )$provenance
  value <- function(k) {
    return(prov$value[prov$key == k])
  }
  expect_identical(value("function"), "pre2dup_comparison_v20261207")
  expect_identical(value("n_purchases_all"), "12")
  expect_identical(value("n_unmatched_all"), "5")
  expect_identical(value("n_purchases:A3|G03CA03|Vaginaltablett"), "7")
  expect_identical(value("n_purchases:A1|G03CA03|Gel"), "5")
  expect_identical(
    match(c("n_purchases_all", "n_unmatched_all"), prov$key),
    match("n_hosp_stays_used", prov$key) + 1:2
  )
})

test_that("pre2dup_comparison_v20261207() masks each purchase total below min_cell", {
  value <- p5_provenance(p5_one_each(), 1:2, min_cell = 10)
  # Both groups are below min_cell. The total of 12 is not.
  expect_identical(value("n_purchases_all"), "12")
  expect_identical(value("n_unmatched_all"), NA_character_)
  expect_identical(
    value("n_purchases:A3|G03CA03|Vaginaltablett"),
    NA_character_
  )
  expect_identical(value("n_purchases:A1|G03CA03|Gel"), NA_character_)
})

test_that("pre2dup_comparison_v20261207() sums the unmatched total before masking", {
  # Person 3: 6 Estradot purchases of 99 DDD, which match no design row. The
  # two unmatched groups hold 5 and 6 purchases, each below min_cell, and 11
  # together.
  lmed <- rbind(p5_one_each(), p5_estradot(3L, p5_first + 84L * (0:5)))
  lmed[lopnr == 3L, fddd := 99]
  value <- p5_provenance(lmed, 1:3, min_cell = 10)
  expect_identical(value("n_purchases_all"), "18")
  expect_identical(value("n_unmatched_all"), "11")
  expect_identical(
    value("n_purchases:A1|G03CA03|Depotpl\u00e5ster|estradot"),
    NA_character_
  )
  expect_identical(value("n_purchases:A1|G03CA03|Gel"), NA_character_)
})

# The last group of the route, Duphaston (C5), has only purchases with
# antal 0, which swereg drops. The first group, Vagifem (A3), has 7 purchases
# that match a design row.
p5_last_group_empty <- function() {
  lmed <- rbind(
    p5_vagifem(1L, p5_first + 56L * (0:6)),
    p5_duphaston(1L, p5_first + 70L * (0:2))
  )
  lmed[produkt == "Duphaston®", antal := 0]
  return(lmed)
}

p5_expect_last_empty <- function(coverage) {
  expect_identical(
    coverage$group,
    c("A3|G03CA03|Vaginaltablett", "C5|G03DB01|Tablett")
  )
  expect_identical(coverage$n_purchases, c(7L, 0L))
  expect_identical(coverage$coverage, c(1, NA))
}

test_that("a last PRE2DUP group with no valid purchase keeps its coverage row", {
  s <- p5_run(add_lmed_v20261207, p5_last_group_empty(), 1L)
  p5_expect_last_empty(attr(s, "pre2dup_coverage"))
})

test_that("a last PRE2DUP group whose package_coverage is NULL keeps its coverage row", {
  real <- swereg::add_rxpre2dup
  # The attribute is NULL when swereg reports no coverage for a group.
  testthat::local_mocked_bindings(
    add_rxpre2dup = function(skeleton, ...) {
      out <- real(skeleton, ...)
      if (nrow(attr(out, "package_coverage")) == 0L) {
        data.table::setattr(out, "package_coverage", NULL)
      }
      return(out)
    },
    .package = "swereg"
  )
  # A NULL coverage makes the value assertions below fail, not error.
  coverage <- NULL
  expect_no_error(
    coverage <- attr(
      p5_run(add_lmed_v20261207, p5_last_group_empty(), 1L),
      "pre2dup_coverage"
    )
  )
  p5_expect_last_empty(coverage)
})
