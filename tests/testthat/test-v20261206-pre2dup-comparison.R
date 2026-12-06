# pre2dup_comparison_v20261206() compares the category weeks and approach
# levels of add_lmed_v20261206() without and with PRE2DUP, on a grid of every
# ISO week from 2006-W01 to 2024-W52.
#
# Most tests call the internal table step on hand-built category weeks, so
# each count is known. min_cell = 1 shows every count above 0. A count of 0
# is below min_cell, so it is NA.
#
# These tests do not call skip_on_cran(). The discriminator runs them
# non-interactively and without NOT_CRAN, where skip_on_cran() skips them.

WEEKS <- pre2dup_comparison_weeks_v20261206()
CATEGORIES <- lmed_categories_v20261206

# Every category FALSE in every week of the grid, for each person in `ids`.
blank_set <- function(ids) {
  d <- data.table::data.table(
    id = rep(ids, each = nrow(WEEKS)),
    isoyearweek = rep(WEEKS$isoyearweek, length(ids))
  )
  for (categ in CATEGORIES) {
    data.table::set(d, j = categ, value = FALSE)
  }
  return(d)
}

# Set `categ` TRUE for person `id` in the weeks `from` to `to`.
set_run <- function(d, id, categ, from, to) {
  w <- WEEKS$isoyearweek
  span <- w[match(from, w):match(to, w)]
  rows <- which(d$id == id & d$isoyearweek %in% span)
  data.table::set(d, i = rows, j = categ, value = TRUE)
  return(invisible(d))
}

# The approach columns of both sets, every week at level "ref".
blank_grid <- function(ids) {
  d <- data.table::data.table(
    id = rep(ids, each = nrow(WEEKS)),
    isoyearweek = rep(WEEKS$isoyearweek, length(ids))
  )
  for (a in 1:6) {
    data.table::set(d, j = paste0("approach", a), value = "ref")
    data.table::set(d, j = paste0("approachpre2dup", a), value = "ref")
  }
  return(d)
}

no_hosp <- function() {
  return(data.table::data.table(
    lopnr = integer(0),
    indatum = as.Date(character(0)),
    utdatum = as.Date(character(0))
  ))
}

hosp_of <- function(lopnr, indatum, utdatum) {
  return(data.table::data.table(
    lopnr = lopnr,
    indatum = as.Date(indatum),
    utdatum = as.Date(utdatum)
  ))
}

tables <- function(
  without,
  with,
  hosp = no_hosp(),
  min_cell = 1,
  grid = blank_grid(unique(without$id))
) {
  return(pre2dup_comparison_tables_v20261206(
    grid,
    without,
    with,
    pre2dup_stays_v20261204(hosp),
    pre2dup_categories = "A1",
    min_cell = min_cell
  ))
}

row_of <- function(out, categ) {
  return(out$category[out$category$category == categ])
}

# Person 1 has A1 in 2015-W01 to 2015-W10 and again from 2015-W18. The FALSE
# span runs from Monday 2015-03-09 (2015-W11) to Sunday 2015-04-26
# (2015-W17). The return is 8 weeks after the episode end.
false_stop_set <- function() {
  d <- blank_set(1L)
  set_run(d, 1L, "A1", "2015-01", "2015-10")
  set_run(d, 1L, "A1", "2015-18", "2015-20")
  return(d)
}

test_that("the grid holds every ISO week from 2006-W01 to 2024-W52, W53 included", {
  expect_identical(nrow(WEEKS), 991L)
  expect_identical(WEEKS$isoyearweek[1], "2006-01")
  expect_identical(WEEKS$isoyearweek[991], "2024-52")
  w53 <- WEEKS$isoyearweek[endsWith(WEEKS$isoyearweek, "-53")]
  expect_identical(w53, c("2009-53", "2015-53", "2020-53"))
  expect_identical(unique(diff(as.integer(WEEKS$monday))), 7L)
  expect_identical(
    WEEKS$monday[WEEKS$isoyearweek == "2020-53"],
    as.Date("2020-12-28")
  )
  expect_identical(anyDuplicated(WEEKS$isoyearweek), 0L)
})

test_that("a W53 week is a week of an episode and of a stop", {
  without <- blank_set(1L)
  set_run(without, 1L, "A1", "2020-53", "2020-53")
  with <- blank_set(1L)
  # The episode end 2020-50 returns in 2021-05, 8 weeks later with W53.
  set_run(with, 1L, "A1", "2020-48", "2020-50")
  set_run(with, 1L, "A1", "2021-05", "2021-05")
  r <- row_of(tables(without, with), "A1")
  expect_identical(r$person_weeks_without, 1L)
  expect_identical(r$episodes_without, 1L)
  expect_identical(r$stops_without, 1L)
  expect_identical(r$person_weeks_with, 4L)
  expect_identical(r$episodes_with, 2L)
  expect_identical(r$stops_with, 2L)
  expect_identical(r$false_stops_with, 1L)
})

test_that("episodes and stops are counted per run of TRUE weeks", {
  without <- blank_set(1:2)
  # Followed by 4 FALSE weeks: an episode, no stop.
  set_run(without, 1L, "A1", "2010-10", "2010-12")
  # Followed by 5 FALSE weeks, then a return 6 weeks after the end: a stop
  # and a false stop.
  set_run(without, 1L, "A1", "2010-17", "2010-20")
  # One week, never TRUE again: a stop.
  set_run(without, 1L, "A1", "2010-26", "2010-26")
  # Person 2: two adjacent persons do not join into one episode.
  set_run(without, 2L, "A1", "2006-01", "2006-02")
  with <- blank_set(1:2)
  set_run(with, 1L, "A1", "2010-10", "2010-30")
  r <- row_of(tables(without, with), "A1")
  expect_identical(r$persons_without, 2L)
  expect_identical(r$person_weeks_without, 10L)
  expect_identical(r$episodes_without, 4L)
  expect_identical(r$stops_without, 3L)
  expect_identical(r$false_stops_without, 1L)
  expect_identical(r$persons_with, 1L)
  expect_identical(r$person_weeks_with, 21L)
  expect_identical(r$episodes_with, 1L)
  expect_identical(r$stops_with, 1L)
  expect_true(r$pre2dup)
  # A category with no TRUE week: 0 persons, so the set is suppressed.
  b <- row_of(tables(without, with), "B1")
  expect_true(b$suppressed_without)
  expect_identical(b$episodes_without, NA_integer_)
  expect_false(b$pre2dup)
  expect_identical(tables(without, with)$category$category, CATEGORIES)
})

test_that("an episode end with fewer than 5 following weeks is censored", {
  without <- blank_set(1:2)
  # 3 weeks follow 2024-W49 in the grid.
  set_run(without, 1L, "A1", "2024-45", "2024-49")
  # 2024-W52 is the last week of the grid.
  set_run(without, 1L, "A1", "2024-52", "2024-52")
  set_run(without, 2L, "A1", "2023-01", "2023-10")
  r <- row_of(tables(without, blank_set(1:2)), "A1")
  expect_identical(r$episodes_without, 3L)
  expect_identical(r$stops_without, 1L)
})

test_that("the stop cut is 2024-W39", {
  without <- blank_set(1:2)
  # 13 FALSE weeks follow 2024-W39.
  set_run(without, 1L, "A1", "2024-30", "2024-39")
  # 12 FALSE weeks follow 2024-W40.
  set_run(without, 2L, "A1", "2024-30", "2024-40")
  r <- row_of(tables(without, blank_set(1:2)), "A1")
  expect_identical(r$episodes_without, 2L)
  expect_identical(r$stops_without, 1L)
})

test_that("a stop with a return in weeks 6 to 13 and no stay is a false stop", {
  without <- false_stop_set()
  r <- row_of(tables(without, without), "A1")
  expect_identical(r$stops_without, 2L)
  expect_identical(r$false_stops_without, 1L)
  expect_identical(r$false_stop_rate_without, 0.5)
  # A stay of another person does not count.
  r <- row_of(
    tables(without, without, hosp_of(2L, "2015-03-01", "2015-05-01")),
    "A1"
  )
  expect_identical(r$false_stops_without, 1L)
  # A return 14 weeks after the end is no false stop.
  late <- blank_set(1L)
  set_run(late, 1L, "A1", "2015-01", "2015-10")
  set_run(late, 1L, "A1", "2015-24", "2015-24")
  r <- row_of(tables(late, late), "A1")
  expect_identical(r$stops_without, 2L)
  expect_identical(r$false_stops_without, NA_integer_)
  # A stay with no indatum overlaps nothing.
  r <- row_of(
    tables(without, without, hosp_of(1L, NA, "2015-04-01")),
    "A1"
  )
  expect_identical(r$false_stops_without, 1L)
})

test_that("a stay that overlaps the FALSE span stops a false stop", {
  without <- false_stop_set()
  r <- row_of(
    tables(without, without, hosp_of(1L, "2015-04-01", "2015-04-05")),
    "A1"
  )
  expect_identical(r$stops_without, 2L)
  expect_identical(r$false_stops_without, NA_integer_)
})

test_that("a stay with no utdatum that starts before the span end overlaps it", {
  without <- false_stop_set()
  r <- row_of(
    tables(without, without, hosp_of(1L, "2015-03-01", NA)),
    "A1"
  )
  expect_identical(r$false_stops_without, NA_integer_)
})

test_that("a stay discharged on the first day of the span overlaps it", {
  without <- false_stop_set()
  r <- row_of(
    tables(without, without, hosp_of(1L, "2015-02-20", "2015-03-09")),
    "A1"
  )
  expect_identical(r$false_stops_without, NA_integer_)
  # Discharged the day before the span: no overlap.
  r <- row_of(
    tables(without, without, hosp_of(1L, "2015-02-20", "2015-03-08")),
    "A1"
  )
  expect_identical(r$false_stops_without, 1L)
})

test_that("a stay admitted the day after the last day of the span does not overlap", {
  without <- false_stop_set()
  r <- row_of(
    tables(without, without, hosp_of(1L, "2015-04-27", "2015-05-10")),
    "A1"
  )
  expect_identical(r$false_stops_without, 1L)
  # Admitted on the last day of the span: overlap.
  r <- row_of(
    tables(without, without, hosp_of(1L, "2015-04-26", "2015-05-10")),
    "A1"
  )
  expect_identical(r$false_stops_without, NA_integer_)
})

test_that("agreement totals equal the person-weeks of each approach", {
  grid <- blank_grid(1:2)
  data.table::set(grid, i = 1:10, j = "approach1", value = "a")
  data.table::set(grid, i = 6:15, j = "approachpre2dup1", value = "a")
  data.table::set(grid, i = 992:993, j = "approachpre2dup1", value = "clash")
  sets <- blank_set(1:2)
  out <- tables(sets, sets, grid = grid)
  agr <- out$agreement[out$agreement$approach == 1L]
  expect_identical(agr$level_without, c("a", "a", "ref", "ref", "ref"))
  expect_identical(agr$level_with, c("a", "ref", "a", "clash", "ref"))
  expect_identical(agr$person_weeks, c(5L, 5L, 5L, 2L, 1965L))
  expect_identical(agr$persons, c(1L, 1L, 1L, 1L, 2L))
  for (a in 1:6) {
    expect_identical(
      sum(out$agreement$person_weeks[out$agreement$approach == a]),
      nrow(grid)
    )
  }
  app <- out$approach[out$approach$approach == 1L]
  expect_identical(app$level, c("a", "clash", "ref"))
  expect_identical(app$person_weeks_without, c(10L, NA, 1972L))
  expect_identical(app$person_weeks_with, c(10L, 2L, 1970L))
  expect_identical(app$suppressed_without, c(FALSE, TRUE, FALSE))
})

test_that("the agreement assertion stops on a mismatch", {
  grid <- blank_grid(1:2)
  data.table::set(grid, i = 1:10, j = "approach1", value = "a")
  approach <- pre2dup_comparison_approach_v20261206(grid)
  agreement <- pre2dup_comparison_agreement_v20261206(grid)
  expect_true(pre2dup_comparison_assert_v20261206(
    agreement,
    approach,
    nrow(grid)
  ))
  # One person-week moved from one pair to another: the total holds, the
  # sums per level do not.
  moved <- data.table::copy(agreement)
  moved[1, person_weeks := person_weeks - 1L]
  moved[2, person_weeks := person_weeks + 1L]
  expect_error(
    pre2dup_comparison_assert_v20261206(moved, approach, nrow(grid)),
    "agreement table of approach 1 does not sum"
  )
  lost <- data.table::copy(agreement)
  lost[approach == 4L, person_weeks := person_weeks - 1L]
  expect_error(
    pre2dup_comparison_assert_v20261206(lost, approach, nrow(grid)),
    "agreement table of approach 4 does not sum"
  )
})

test_that("every count below min_cell = 10 is NA, and every rate from one", {
  ids <- 1:19
  without <- blank_set(ids)
  for (i in 1:10) {
    # A false stop, then a stop with no return: 10 persons, 20 stops.
    set_run(without, i, "A1", "2010-01", "2010-02")
    set_run(without, i, "A1", "2010-09", "2010-09")
  }
  for (i in 11:19) {
    set_run(without, i, "A2", "2010-01", "2010-02")
  }
  for (i in 1:10) {
    set_run(without, i, "A4", "2010-01", "2010-02")
  }
  for (i in 1:3) {
    set_run(without, i, "A4", "2010-09", "2010-09")
  }
  grid <- blank_grid(ids)
  rows_a <- which(grid$id %in% 1:10 & grid$isoyearweek == "2006-01")
  rows_b <- which(grid$id %in% 11:19 & grid$isoyearweek == "2006-01")
  data.table::set(grid, i = rows_a, j = "approach1", value = "a")
  data.table::set(grid, i = rows_a, j = "approachpre2dup1", value = "a")
  data.table::set(grid, i = rows_b, j = "approach1", value = "b")
  data.table::set(grid, i = rows_b, j = "approachpre2dup1", value = "b")

  out <- tables(without, without, min_cell = 10, grid = grid)
  a1 <- row_of(out, "A1")
  expect_identical(a1$persons_without, 10L)
  expect_identical(a1$person_weeks_without, 30L)
  expect_identical(a1$episodes_without, 20L)
  expect_identical(a1$stops_without, 20L)
  expect_identical(a1$false_stops_without, 10L)
  expect_identical(a1$false_stop_rate_without, 0.5)
  expect_false(a1$suppressed_without)
  # 9 persons: the set is suppressed, also its 18 person-weeks.
  a2 <- row_of(out, "A2")
  expect_true(a2$suppressed_without)
  expect_identical(a2$persons_without, NA_integer_)
  expect_identical(a2$person_weeks_without, NA_integer_)
  expect_identical(a2$episodes_without, NA_integer_)
  # 3 false stops of 13 stops: the count and the rate are NA.
  a4 <- row_of(out, "A4")
  expect_identical(a4$stops_without, 13L)
  expect_identical(a4$false_stops_without, NA_integer_)
  expect_identical(a4$false_stop_rate_without, NA_real_)

  app <- out$approach[out$approach$approach == 1L]
  expect_identical(app$level, c("a", "b", "ref"))
  expect_identical(app$persons_without, c(10L, NA, 19L))
  expect_identical(app$person_weeks_without, c(10L, NA, 19L * 991L - 19L))
  expect_identical(app$suppressed_with, c(FALSE, TRUE, FALSE))
  agr <- out$agreement[out$agreement$approach == 1L]
  expect_identical(agr$persons, c(10L, NA, 19L))
  expect_identical(agr$person_weeks, c(10L, NA, 19L * 991L - 19L))
  expect_identical(agr$suppressed, c(FALSE, TRUE, FALSE))
})

test_that("the provenance masks every count and coverage below min_cell", {
  coverage <- data.table::data.table(
    group = c("A3|G03CA03|Vaginaltablett", "B1|G03CA03|Gel"),
    product_category = c("A3", "B1"),
    atc = c("G03CA03", "G03CA03"),
    n_purchases = c(12L, 9L),
    coverage = c(0.75, 1)
  )
  counts <- c(n_ids_in = 9, n_person_weeks = 8919)
  p <- pre2dup_comparison_provenance_v20261206(counts, coverage, "A3", 10)
  v <- stats::setNames(p$value, p$key)
  expect_identical(v[["n_ids_in"]], NA_character_)
  expect_identical(v[["n_person_weeks"]], "8919")
  expect_identical(v[["n_purchases:A3|G03CA03|Vaginaltablett"]], "12")
  expect_identical(v[["coverage:A3|G03CA03|Vaginaltablett"]], "0.75")
  expect_identical(v[["n_purchases:B1|G03CA03|Gel"]], NA_character_)
  expect_identical(v[["coverage:B1|G03CA03|Gel"]], NA_character_)
  expect_identical(v[["first_week"]], "2006-01")
  expect_identical(v[["last_week"]], "2024-52")
  expect_identical(v[["min_cell"]], "10")
})

test_that("the exported function runs add_lmed_v20261206() on the full grid", {
  lmed <- data.table::data.table(
    lopnr = 1L,
    edatum = as.Date("2020-01-06") + 56L * (0:6),
    atc = "G03CA03",
    produkt = "Vagifem",
    fddd = 15,
    lnmn = "Vagifem, vaginaltablett 25 mikrogram Orifarm AB",
    antal = 1,
    lform = "Vaginaltablett"
  )
  out <- pre2dup_comparison_v20261206(
    lmed,
    no_hosp(),
    ids = 1:2,
    pre2dup_categories = "A3",
    min_cell = 1
  )
  expect_named(out, c("category", "approach", "agreement", "provenance"))
  for (x in out) {
    expect_true(data.table::is.data.table(x))
  }
  expect_identical(out$category$category, CATEGORIES)
  expect_identical(out$category$pre2dup, CATEGORIES == "A3")
  a3 <- row_of(out, "A3")
  # Without PRE2DUP each 8-weekly pack gives 3 weeks, so 6 gaps of 5 weeks.
  expect_identical(a3$person_weeks_without, 21L)
  expect_identical(a3$episodes_without, 7L)
  expect_identical(a3$stops_without, 7L)
  expect_identical(a3$false_stops_without, 6L)
  expect_identical(a3$person_weeks_with, 58L)
  expect_identical(a3$episodes_with, 1L)
  expect_identical(a3$stops_with, 1L)
  expect_identical(sort(unique(out$approach$approach)), 1:6)
  for (a in 1:6) {
    expect_identical(
      sum(out$agreement$person_weeks[out$agreement$approach == a]),
      2L * 991L
    )
  }
  agr6 <- out$agreement[out$agreement$approach == 6L]
  expect_identical(agr6$person_weeks, c(21L, 37L, 1924L))
  v <- stats::setNames(out$provenance$value, out$provenance$key)
  expect_identical(v[["n_person_weeks"]], "1982")
  expect_identical(v[["n_weeks_per_person"]], "991")
  expect_identical(v[["pre2dup_categories"]], "A3")
  expect_identical(v[["n_purchases:A3|G03CA03|Vaginaltablett"]], "7")
  expect_identical(v[["coverage:A3|G03CA03|Vaginaltablett"]], "1")
})

test_that("the provenance carries the package coverage of every PRE2DUP group", {
  # Vagifem matches a design row. Divigel does not, because the design
  # writes its produkt as "Divigel" with a registered-trademark sign.
  lmed <- rbind(
    data.table::data.table(
      lopnr = 1L,
      edatum = as.Date("2020-01-06") + 56L * (0:6),
      atc = "G03CA03",
      produkt = "Vagifem",
      fddd = 15,
      lnmn = "Vagifem, vaginaltablett 25 mikrogram Orifarm AB",
      antal = 1,
      lform = "Vaginaltablett"
    ),
    data.table::data.table(
      lopnr = 2L,
      edatum = as.Date("2020-01-06") + 91L * (0:4),
      atc = "G03CA03",
      produkt = "Divigel",
      fddd = 91,
      lnmn = "Divigel, gel 1 mg",
      antal = 1,
      lform = "Gel"
    )
  )
  out <- pre2dup_comparison_v20261206(
    lmed,
    no_hosp(),
    ids = 1:2,
    pre2dup_categories = setdiff(CATEGORIES, c("D3", "E1")),
    min_cell = 1
  )
  p <- out$provenance
  cov <- p[grepl("^(n_purchases|coverage):", p$key)]
  expect_identical(
    cov$key,
    c(
      "n_purchases:A1|G03CA03|Gel",
      "n_purchases:A3|G03CA03|Vaginaltablett",
      "coverage:A1|G03CA03|Gel",
      "coverage:A3|G03CA03|Vaginaltablett"
    )
  )
  expect_identical(cov$value, c("5", "7", "0", "1"))
})

test_that("the exported function stops on invalid arguments", {
  lmed <- data.table::data.table(lopnr = 1L)
  expect_error(
    pre2dup_comparison_v20261206(lmed, no_hosp(), ids = 1L),
    "pre2dup_categories has no default"
  )
  expect_error(
    pre2dup_comparison_v20261206(lmed, no_hosp(), c(1L, 1L), "A3"),
    "ids must be a vector"
  )
  expect_error(
    pre2dup_comparison_v20261206(lmed, no_hosp(), 1L, "A3", min_cell = 0),
    "min_cell must be one positive number"
  )
  expect_error(
    pre2dup_comparison_v20261206(lmed, no_hosp(), 1L, "D3"),
    "must not contain D3"
  )
})
