# The internal helpers of the 2026-12-18 articles: the method of each
# category, the licence measurement settings and the toy run.

vh_rec <- setdiff(lmed_categories_v20261206, c("D2", "D3", "E1"))
vh_units_path <- system.file(
  "2023-mht",
  "pre2dup_licence_units_20261218.csv",
  package = "mht"
)

test_that("method facts hold the 32 grid categories with products, plus G1", {
  f <- lmed_method_facts_v20261218(vh_rec)
  expect_identical(names(f), c("category", "method", "products"))
  expect_identical(nrow(f), 33L)
  expected <- c(setdiff(lmed_categories_v20261206, "D4"), "G1")
  expect_setequal(f$category, expected)
  expect_false("D4" %in% f$category)
  expect_false(anyDuplicated(f$category) > 0L)
})

test_that("method facts give the method of every category", {
  f <- lmed_method_facts_v20261218(vh_rec)
  got <- stats::setNames(f$method, f$category)
  pre2dup <- intersect(vh_rec, f$category)
  expect_length(pre2dup, 29L)
  expect_identical(unname(got[pre2dup]), rep("PRE2DUP", 29L))
  expect_identical(unname(got["D2"]), "dispensed amount")
  expect_identical(unname(got[c("D3", "E1")]), rep("fixed duration", 2L))
  expect_identical(unname(got["G1"]), "none")
  expect_true(all(
    f$method %in% c("PRE2DUP", "dispensed amount", "fixed duration", "none")
  ))
})

test_that("licence method settings are 2006, 2024, 7, 365, 0.1, 0.5, 0.9", {
  m <- lmed_licence_method_v20261218()
  expect_identical(nrow(m), 1L)
  expect_identical(
    names(m),
    c(
      "year_from",
      "year_to",
      "gap_min_days",
      "gap_max_days",
      "p_min",
      "p_usual",
      "p_max"
    )
  )
  expect_equal(m$year_from, 2006)
  expect_equal(m$year_to, 2024)
  expect_equal(m$gap_min_days, 7)
  expect_equal(m$gap_max_days, 365)
  expect_equal(m$p_min, 0.1)
  expect_equal(m$p_usual, 0.5)
  expect_equal(m$p_max, 0.9)
})

test_that("licence units file has 3 rows with unique atc, produkt, lnmn", {
  u <- data.table::fread(
    vh_units_path,
    colClasses = "character",
    encoding = "UTF-8"
  )
  expect_identical(nrow(u), 3L)
  expect_false(anyDuplicated(u[, c("atc", "produkt", "lnmn")]) > 0L)
})

test_that("each licence row matches one design row", {
  u <- data.table::fread(
    vh_units_path,
    colClasses = "character",
    encoding = "UTF-8"
  )
  d <- lmed_read_pre2dup_design_v20261218()
  for (i in seq_len(nrow(u))) {
    hit <- d$lnmn == u$lnmn[i] &
      as.numeric(d$pack_ddd) == as.numeric(u$unit_ddd[i]) &
      as.numeric(d$dur_min) == as.numeric(u$dur_min[i]) &
      as.numeric(d$dur_usual) == as.numeric(u$dur_usual[i]) &
      as.numeric(d$dur_max) == as.numeric(u$dur_max[i])
    expect_identical(sum(hit, na.rm = TRUE), 1L, label = u$lnmn[i])
  }
})

test_that("toy run on one Divigel dispensing writes the add_lmed columns", {
  lmed <- data.table::data.table(
    lopnr = 1L,
    edatum = as.Date("2020-01-06"),
    atc = "G03CA03",
    produkt = "Divigel",
    fddd = 28,
    lnmn = "Divigel, gel 0,1 %",
    antal = 1,
    lform = "Gel"
  )
  skel <- lmed_toy_run_v20261218(lmed, pre2dup_categories = vh_rec)
  expect_identical(nrow(skel), 40L)
  expect_true(all(
    c(
      "id",
      "isoyearweek",
      "week",
      "approach1",
      "approachpre2dup1",
      "rd_approachpre2dup1_single_prev3y"
    ) %in%
      names(skel)
  ))
  expect_identical(skel$isoyearweek[1], "2020-02")
})
