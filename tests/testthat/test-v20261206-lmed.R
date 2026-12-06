# add_lmed_v20261206() writes every column of add_lmed_v20261113() with the
# same values, and adds approachpre2dup1 to approachpre2dup6 and the 28
# rd_approachpre2dup* columns, whose PRE2DUP categories come from PRE2DUP.
#
# These tests do not call skip_on_cran(). The discriminator runs them
# non-interactively and without NOT_CRAN, where skip_on_cran() skips them.
#
# Toy week 1 starts on Monday 2020-01-06.

FIRST <- as.Date("2020-01-06")
VAGIFEM_LNMN <- "Vagifem, vaginaltablett 25 mikrogram Orifarm AB"
UTROGESTAN_LNMN <- "Utrogestan, vaginalkapsel, mjuk 200 mg Orifarm AB"
APPROACHES <- paste0("approach", 1:6)
RD_SUFFIXES <- c(outer(
  c(outer(c(1:6, "3b"), c("_single", "_multiple"), paste0)),
  c("_prev3y", "_prevany"),
  paste0
))
RD_OLD <- paste0("rd_approach", RD_SUFFIXES)
RD_NEW <- paste0("rd_approachpre2dup", RD_SUFFIXES)
NEW_APPROACHES <- paste0("approachpre2dup", 1:6)

weeks <- function(n, first = FIRST) {
  return(cstime::date_to_isoyearweek_c(first + 7L * (seq_len(n) - 1L)))
}

skel <- function(ids, n, first = FIRST) {
  return(data.table::data.table(
    id = rep(ids, each = n),
    isoyearweek = rep(weeks(n, first), length(ids))
  ))
}

# One dispensing per date, one pack each unless antal says otherwise.
disp <- function(lopnr, produkt, atc, lnmn, lform, edatum, fddd, antal = 1) {
  return(data.table::data.table(
    lopnr = lopnr,
    edatum = edatum,
    atc = atc,
    produkt = produkt,
    fddd = fddd,
    lnmn = lnmn,
    antal = antal,
    lform = lform
  ))
}

vagifem <- function(lopnr, edatum) {
  return(disp(
    lopnr,
    "Vagifem",
    "G03CA03",
    VAGIFEM_LNMN,
    "Vaginaltablett",
    edatum,
    15
  ))
}

divigel <- function(lopnr, edatum, fddd = 91) {
  return(disp(
    lopnr,
    "Divigel",
    "G03CA03",
    "Divigel, gel 1 mg",
    "Gel",
    edatum,
    fddd
  ))
}

utrogestan <- function(lopnr, edatum) {
  return(disp(
    lopnr,
    "Utrogestan",
    "G03DA04",
    UTROGESTAN_LNMN,
    "Vaginalkapsel, mjuk",
    edatum,
    100
  ))
}

no_stays <- function() {
  return(data.table::data.table(
    lopnr = integer(0),
    indatum = as.Date(character(0)),
    utdatum = as.Date(character(0))
  ))
}

# A dropped prescription warns in the duration code.
muffle_dropped <- function(expr) {
  return(withCallingHandlers(expr, warning = function(w) {
    if (grepl("prescriptions dropped", conditionMessage(w), fixed = TRUE)) {
      invokeRestart("muffleWarning")
    }
  }))
}

# The small fixture. Person 1 takes Vagifem every 8 weeks. Person 2 takes
# Divigel and Utrogestan. Person 3 takes Divigel and has a Mirena. Person 4
# has no dispensing.
fixture_lmed <- function() {
  return(rbind(
    vagifem(1L, FIRST + 56L * (0:6)),
    divigel(2L, FIRST + 91L * (0:4)),
    utrogestan(2L, FIRST + 70L * (0:5)),
    disp(
      3L,
      "Mirena",
      "G02BA03",
      "Mirena, intrauterint inlägg 20 mikrogram/24 timmar",
      "Intrauterint inlägg",
      FIRST + 14L,
      1
    ),
    divigel(3L, FIRST + 91L * (0:4))
  ))
}

fixture_skeleton <- function() {
  return(skel(1:4, 60L))
}

run_new <- function(
  skeleton,
  lmed,
  cats = c("A3", "C1"),
  hosp = no_stays(),
  ...
) {
  muffle_dropped(mht::add_lmed_v20261206(
    skeleton,
    lmed,
    hosp,
    pre2dup_categories = cats,
    verbose = FALSE,
    ...
  ))
  return(skeleton[])
}

run_old <- function(skeleton, lmed, ...) {
  muffle_dropped(mht::add_lmed_v20261113(
    skeleton,
    lmed,
    verbose = FALSE,
    ...
  ))
  return(skeleton[])
}

# Every column of `old` is identical() in `new`.
expect_old_columns <- function(new, old) {
  expect_true(all(names(old) %in% names(new)))
  for (col in names(old)) {
    expect_identical(new[[col]], old[[col]], label = col)
  }
  return(invisible(TRUE))
}

runs <- function(x) {
  r <- rle(x)
  return(paste(r$lengths, r$values, collapse = " | "))
}

test_that("a. the existing columns equal a fresh add_lmed_v20261113() run", {
  lmed <- fixture_lmed()
  new <- run_new(fixture_skeleton(), lmed)
  old <- run_old(fixture_skeleton(), lmed)
  expect_old_columns(new, old)
  added <- setdiff(names(new), names(old))
  expect_length(added, 34L)
  expect_setequal(added, c(NEW_APPROACHES, RD_NEW))
  expect_length(RD_NEW, 28L)
})

test_that("b. the existing columns equal fixed values on the small fixture", {
  new <- run_new(fixture_skeleton(), fixture_lmed())
  p <- split(new, by = "id")
  expect_identical(
    runs(p[["1"]]$approach6),
    paste(
      c(
        rep("3 local_mht | 5 no_local_or_systemic_mht", 6L),
        "3 local_mht | 9 no_local_or_systemic_mht"
      ),
      collapse = " | "
    )
  )
  expect_identical(runs(p[["1"]]$approach1), "60 local_or_none_mht")
  expect_identical(runs(p[["2"]]$approach1), "60 systemic_mht")
  expect_identical(
    runs(p[["2"]]$approach3),
    "60 estrogen_progesterone_bioidentical"
  )
  expect_identical(
    runs(p[["3"]]$approach3),
    "2 estrogen_only | 58 estrogen_progesterone_synthetic"
  )
  expect_identical(runs(p[["3"]]$E1), "2 FALSE | 58 TRUE")
  expect_identical(runs(p[["4"]]$approach6), "60 no_local_or_systemic_mht")
  expect_identical(
    runs(p[["1"]]$rd_approach6_single_prev3y),
    "3 local_mht | 57 exclude"
  )
  expect_identical(
    runs(p[["1"]]$rd_approach6_multiple_prevany),
    paste(
      "3 local_mht | 5 previousany | 3 local_mht | 5 previousany |",
      "3 local_mht | 5 previousany | 3 local_mht | 5 previousany |",
      "3 local_mht | 5 previousany | 3 local_mht | 5 previousany |",
      "3 local_mht | 9 previousany"
    )
  )
  expect_false(any(new$ri_mht_excluded_product))
  expect_true(all(is.na(new$ri_mht_excluded_reason)))
})

test_that("c. a shuffled skeleton keeps its row order and the existing columns", {
  lmed <- fixture_lmed()
  set.seed(20261206)
  shuffled <- fixture_skeleton()[sample.int(240L)]
  order_in <- paste(shuffled$id, shuffled$isoyearweek)
  new <- run_new(data.table::copy(shuffled), lmed)
  old <- run_old(data.table::copy(shuffled), lmed)
  expect_identical(paste(new$id, new$isoyearweek), order_in)
  expect_old_columns(new, old)

  sorted <- run_new(fixture_skeleton(), lmed)
  data.table::setorderv(new, c("id", "isoyearweek"))
  for (col in c(NEW_APPROACHES, RD_NEW)) {
    expect_identical(new[[col]], sorted[[col]], label = col)
  }
})

test_that("d. stale rd_ columns are replaced or deleted as in add_lmed_v20261113()", {
  lmed <- fixture_lmed()
  stale <- function() {
    s <- fixture_skeleton()
    s[, rd_approach1_single := "stale"]
    s[, rd_approach1_single_prev3y := "stale"]
    s[, rd_approachpre2dup9_single := "stale"]
    s[, rd_approachpre2dup1_single_prev3y := "stale"]
    return(s)
  }
  new <- run_new(stale(), lmed)
  old <- run_old(stale(), lmed)
  expect_old_columns(new, old)
  expect_false("rd_approach1_single" %in% names(new))
  expect_false("rd_approachpre2dup9_single" %in% names(new))
  expect_false(any(new$rd_approachpre2dup1_single_prev3y == "stale"))
  expect_identical(
    sort(grep("^rd_approach", names(new), value = TRUE)),
    sort(c(RD_OLD, RD_NEW))
  )
})

test_that("e. create_rd = FALSE writes no rd_ column and keeps the existing columns", {
  lmed <- fixture_lmed()
  s <- fixture_skeleton()
  s[, rd_approachpre2dup1_single_prev3y := "stale"]
  s[, rd_approach1_single_prev3y := "stale"]
  new <- run_new(data.table::copy(s), lmed, create_rd = FALSE)
  old <- run_old(data.table::copy(s), lmed, create_rd = FALSE)
  expect_old_columns(new, old)
  expect_length(grep("^rd_approach", names(new)), 0L)
  expect_true(all(NEW_APPROACHES %in% names(new)))
  expect_identical(
    setdiff(names(new), names(old)),
    NEW_APPROACHES
  )
})

test_that("f. ISO week 53 is a week of both sets", {
  s <- skel(1:2, 20L, first = as.Date("2020-11-02"))
  expect_true("2020-53" %in% s$isoyearweek)
  # Person 1: one Vagifem on Monday 2020-12-28, the Monday of 2020-W53.
  # Person 2: Vagifem every 8 weeks across the turn of the year.
  lmed <- rbind(
    vagifem(1L, as.Date("2020-12-28")),
    vagifem(2L, as.Date("2020-11-02") + 56L * (0:2))
  )
  new <- run_new(data.table::copy(s), lmed, cats = "A3")
  old <- run_old(data.table::copy(s), lmed)
  expect_old_columns(new, old)
  expect_identical(
    new[id == 1L & A3 == TRUE, isoyearweek],
    c("2020-53", "2021-01", "2021-02")
  )
  expect_identical(
    new[id == 1L & approachpre2dup6 == "local_mht", isoyearweek][1L],
    "2020-53"
  )
  p2 <- new[id == 2L]
  expect_identical(p2[isoyearweek == "2020-53", approach6], "local_mht")
  expect_identical(runs(p2$approachpre2dup6), "20 local_mht")
  expect_identical(
    runs(p2$approach6),
    paste(
      "3 local_mht | 5 no_local_or_systemic_mht | 3 local_mht |",
      "5 no_local_or_systemic_mht | 3 local_mht | 1 no_local_or_systemic_mht"
    )
  )
})

test_that("g. a Sunday dispensing counts in its own week, a Monday one in the next", {
  s <- skel(1:4, 10L)
  sunday <- as.Date("2020-03-08")
  monday <- as.Date("2020-03-09")
  expect_identical(format(c(sunday, monday), "%u"), c("7", "1"))
  lmed <- rbind(
    divigel(1L, sunday, fddd = 7),
    divigel(2L, monday, fddd = 7),
    vagifem(3L, sunday),
    vagifem(4L, monday)
  )
  new <- run_new(data.table::copy(s), lmed, cats = "A3")
  old <- run_old(data.table::copy(s), lmed)
  expect_old_columns(new, old)
  expect_identical(
    new[id == 1L & A1 == TRUE, isoyearweek],
    c("2020-10", "2020-11")
  )
  expect_identical(new[id == 2L & A1 == TRUE, isoyearweek], "2020-11")
  first_local <- function(i) {
    return(new[id == i & approachpre2dup6 == "local_mht", isoyearweek][1L])
  }
  expect_identical(first_local(3L), "2020-10")
  expect_identical(first_local(4L), "2020-11")
})

test_that("h. Vagifem every 8 weeks is continuous with PRE2DUP and broken without", {
  new <- run_new(fixture_skeleton(), fixture_lmed())
  p1 <- new[id == 1L]
  expect_identical(
    runs(p1$approachpre2dup6),
    "58 local_mht | 2 no_local_or_systemic_mht"
  )
  expect_identical(sum(rle(p1$approach6 == "local_mht")$values), 7L)
})

test_that("i. D3 and E1 weeks are the same in both sets", {
  # Person 3 holds a Mirena (E1) and Divigel (A1). Person 5 holds a Jadelle
  # (D3) and Divigel. A1 is not a PRE2DUP category here, so every approach
  # of these persons is the same in both sets.
  lmed <- rbind(
    fixture_lmed(),
    disp(
      5L,
      "Jadelle",
      "G03AC03",
      "Jadelle, implantat 75 mg",
      "Implantat",
      FIRST + 21L,
      1
    ),
    divigel(5L, FIRST + 91L * (0:4))
  )
  new <- run_new(skel(c(1:5), 60L), lmed, cats = c("A3", "C1"))
  for (i in c(3L, 5L)) {
    p <- new[id == i]
    for (k in seq_along(APPROACHES)) {
      expect_identical(p[[NEW_APPROACHES[k]]], p[[APPROACHES[k]]])
    }
    for (k in seq_along(RD_OLD)) {
      expect_identical(p[[RD_NEW[k]]], p[[RD_OLD[k]]])
    }
  }
  expect_false(any(grepl("^(D3|E1)\\|", attr(new, "pre2dup_coverage")$group)))
})

test_that("j. pre2dup_categories refuses D3, E1, an unknown value and no value", {
  lmed <- fixture_lmed()
  call_with <- function(cats) {
    s <- fixture_skeleton()
    return(mht::add_lmed_v20261206(s, lmed, no_stays(), cats, verbose = FALSE))
  }
  expect_error(call_with("D3"), "must not contain D3")
  expect_error(call_with(c("A3", "E1")), "must not contain E1")
  expect_error(call_with(c("A3", "Z9")), "no category: Z9")
  expect_error(call_with(NA_character_), "character vector with no NA")
  expect_error(
    mht::add_lmed_v20261206(
      fixture_skeleton(),
      lmed,
      no_stays(),
      verbose = FALSE
    ),
    "pre2dup_categories has no default"
  )
  s <- fixture_skeleton()
  expect_error(
    mht::add_lmed_v20261206(s, lmed, no_stays(), "D3", verbose = FALSE)
  )
  expect_identical(names(s), c("id", "isoyearweek"))
})

test_that("k. a C1 product follows the duration code without C1, and PRE2DUP with it", {
  # Utrogestan every 6 weeks under continuous Divigel. The duration code
  # gives each pack more days than PRE2DUP does, so the sets differ at the
  # end of the series.
  lmed <- rbind(
    divigel(1L, FIRST + 91L * (0:4)),
    utrogestan(1L, FIRST + 42L * (0:5))
  )
  without <- run_new(skel(1L, 60L), lmed, cats = "A3")
  with <- run_new(skel(1L, 60L), lmed, cats = c("A3", "C1"))
  expect_identical(
    runs(without$approach3),
    "60 estrogen_progesterone_bioidentical"
  )
  expect_identical(without$approachpre2dup3, without$approach3)
  expect_identical(
    runs(with$approachpre2dup3),
    "38 estrogen_progesterone_bioidentical | 22 estrogen_only"
  )
  expect_identical(with$approach3, without$approach3)
  expect_identical(attr(without, "pre2dup_coverage")$group, character(0))
  expect_identical(
    attr(with, "pre2dup_coverage")$group,
    "C1|G03DA04|Vaginalkapsel, mjuk"
  )
})

test_that("l. a non-split base is one group, and a split base splits by every family", {
  patch <- function(lopnr, produkt) {
    return(disp(
      lopnr,
      produkt,
      "G03CA03",
      paste0(produkt, ", depotplåster 50 mikrogram/24 timmar"),
      "Depotplåster",
      FIRST + 28L * (0:3),
      28
    ))
  }
  # Estradot is a family of the split base in 2026-12-04. Dermestril is not.
  lmed <- rbind(
    vagifem(1L, FIRST + 56L * (0:2)),
    patch(2L, "Estradot"),
    patch(3L, "Dermestril"),
    patch(4L, "Estradot")
  )
  new <- run_new(skel(1:4, 30L), lmed, cats = c("A1", "A3"))
  cov <- attr(new, "pre2dup_coverage")
  expect_identical(
    cov$group,
    c(
      "A1|G03CA03|Depotplåster|dermestril",
      "A1|G03CA03|Depotplåster|estradot",
      "A3|G03CA03|Vaginaltablett"
    )
  )
  expect_identical(cov$n_purchases, c(4L, 8L, 3L))
})

test_that("m. the package coverage of every group is the attribute pre2dup_coverage", {
  lmed <- rbind(
    vagifem(1L, FIRST + 56L * (0:2)),
    # Ovesterin with an lnmn that no design row holds.
    disp(
      2L,
      "Ovesterin",
      "G03CA04",
      "Ovesterin, vagitorium 0,5 mg no such package",
      "Vagitorium",
      FIRST + 56L * (0:1),
      37.5
    ),
    # Femanest with fddd 0: swereg drops both rows, so no purchase is left.
    disp(
      3L,
      "Femanest",
      "G03CA03",
      "Femanest, tablett 2 mg",
      "Tablett",
      FIRST + 28L * (0:1),
      0
    )
  )
  new <- run_new(skel(1:3, 30L), lmed, cats = c("A2", "A3", "A4"))
  cov <- attr(new, "pre2dup_coverage")
  expect_s3_class(cov, "data.table")
  expect_identical(
    names(cov),
    c("group", "product_category", "atc", "n_purchases", "coverage")
  )
  expect_identical(
    cov$group,
    c(
      "A2|G03CA03|Tablett",
      "A3|G03CA03|Vaginaltablett",
      "A4|G03CA04|Vagitorium|ovesterin"
    )
  )
  expect_identical(cov$n_purchases, c(0L, 3L, 2L))
  expect_identical(cov$coverage, c(NA_real_, 1, 0))
})
