# The PRE2DUP design of 2026-12-18, the licence table of 2026-12-18, and the
# entry point add_lmed_v20261218(), which gives each oral 100 mg licence
# dispensing of progesterone one licence unit before PRE2DUP.
#
# These tests do not call skip_on_cran(). The discriminator runs them
# non-interactively and without NOT_CRAN, where skip_on_cran() skips them.

p6_dir <- system.file("2023-mht", package = "mht")
p6_design_path <- file.path(p6_dir, "rxpre2dup_design_20261218.xlsx")
p6_old_design_path <- file.path(p6_dir, "rxpre2dup_design_20261207.xlsx")
p6_units_path <- file.path(p6_dir, "pre2dup_licence_units_20261218.csv")
p6_private <- c("ricwh", "/home", "argos", "rudbeck")
p6_units_cols <- c(
  "atc",
  "produkt",
  "lnmn",
  "unit_ddd",
  "dur_min",
  "dur_usual",
  "dur_max",
  "pairs",
  "women",
  "source"
)
p6_utrogest_lnmn <- "Utrogest, kapsel, mjuk 100 mg"

# Every grid category except the implant D2 and the intrauterine devices D3
# and E1.
p6_cats <- setdiff(lmed_categories_v20261206, c("D2", "D3", "E1"))

p6_sheet <- function(path) {
  return(as.data.frame(suppressMessages(readxl::read_excel(
    path,
    sheet = "packages"
  ))))
}

p6_units <- function() {
  return(utils::read.csv(
    p6_units_path,
    colClasses = "character",
    encoding = "UTF-8",
    check.names = FALSE
  ))
}

p6_no_stays <- function() {
  return(data.table::data.table(
    lopnr = integer(0),
    indatum = as.Date(character(0)),
    utdatum = as.Date(character(0))
  ))
}

# One Utrogest licence dispensing on 2020-06-01.
p6_utrogest <- function(lopnr, antal = 1, fddd = NA_real_) {
  return(data.table::data.table(
    lopnr = lopnr,
    edatum = as.Date("2020-06-01"),
    atc = "G03DA04",
    produkt = "Utrogest",
    fddd = fddd,
    lnmn = p6_utrogest_lnmn,
    antal = antal,
    lform = "Kapsel, mjuk"
  ))
}

# The probe woman: Divigel every 28 days from 2020-01-06, 21 dispensings of
# 28 DDD, and one Utrogest licence dispensing.
p6_probe_lmed <- function(lopnr = 1L, antal = 1) {
  divigel <- data.table::data.table(
    lopnr = lopnr,
    edatum = as.Date("2020-01-06") + 28L * (0:20),
    atc = "G03CA03",
    produkt = "Divigel",
    fddd = 28,
    lnmn = "Divigel, gel 0,1 %",
    antal = 1,
    lform = "Gel"
  )
  return(rbind(divigel, p6_utrogest(lopnr, antal = antal)))
}

p6_probe_skeleton <- function(id = 1L) {
  mondays <- seq(as.Date("2019-12-30"), as.Date("2021-12-27"), by = 7L)
  return(data.table::data.table(
    id = id,
    isoyearweek = cstime::date_to_isoyearweek_c(mondays)
  ))
}

# The set without PRE2DUP drops the licence dispensing, which has no fddd, and
# warns. Only that warning is muffled.
p6_run <- function(fun, skeleton, lmed) {
  withCallingHandlers(
    fun(
      skeleton,
      lmed,
      p6_no_stays(),
      pre2dup_categories = p6_cats,
      verbose = FALSE
    ),
    warning = function(w) {
      if (grepl("classified prescriptions dropped", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
  return(skeleton)
}

p6_bioidentical_weeks <- function(skeleton) {
  return(skeleton$isoyearweek[
    skeleton$approachpre2dup3 == "estrogen_progesterone_bioidentical"
  ])
}

# DESIGN ====

test_that("the design of 2026-12-18 is the design of 2026-12-07 plus the licence rows", {
  d <- p6_sheet(p6_design_path)
  old <- p6_sheet(p6_old_design_path)
  u <- p6_units()
  expect_identical(nrow(d), 240L)
  expect_identical(names(d), names(old))
  expect_identical(d[1:237, ], old)

  lic <- d[238:240, ]
  expect_identical(lic$atc, u$atc)
  expect_identical(lic$produkt, u$produkt)
  expect_identical(lic$lnmn, u$lnmn)
  expect_identical(lic$pack_ddd, as.numeric(u$unit_ddd))
  expect_identical(lic$form, rep("Kapsel, mjuk", 3))
  expect_identical(lic$dur_min, as.numeric(u$dur_min))
  expect_identical(lic$dur_usual, as.numeric(u$dur_usual))
  expect_identical(lic$dur_max, as.numeric(u$dur_max))
  expect_identical(lic$status, rep("approved", 3))
  expect_true(all(grepl("licence refill interval", lic$source, fixed = TRUE)))
  expect_true(all(grepl(
    "approved 2026-12-18 by the package maintainer",
    lic$source,
    fixed = TRUE
  )))
  expect_true(all(is.na(lic$note)))

  x <- swereg::rxpre2dup_read_design(p6_design_path)
  expect_identical(nrow(x), 240L)
  expect_true(all(x$status == "approved"))

  dir <- tempfile("pre2dup-design-")
  on.exit(unlink(dir, recursive = TRUE))
  members <- utils::unzip(p6_design_path, list = TRUE)$Name
  utils::unzip(p6_design_path, exdir = dir)
  expect_true("docProps/core.xml" %in% members)
  members <- members[!grepl("/$", members)]
  for (m in members) {
    f <- file.path(dir, m)
    bytes <- readBin(f, "raw", file.size(f))
    bytes[bytes == as.raw(0)] <- as.raw(32)
    text <- tolower(rawToChar(bytes))
    for (p in p6_private) {
      expect_false(
        grepl(p, text, fixed = TRUE),
        label = paste0("zip member ", m, " contains '", p, "'")
      )
    }
  }
})

# LICENCE TABLE ====

test_that("the licence table has its columns, 3 rows, counts of at least 10 and no private string", {
  u <- p6_units()
  expect_identical(names(u), p6_units_cols)
  expect_identical(nrow(u), 3L)
  expect_identical(u$unit_ddd, rep("30", 3))
  expect_true(all(as.integer(u$pairs) >= 10L))
  expect_true(all(as.integer(u$women) >= 10L))
  for (col in names(u)) {
    expect_false(
      any(grepl("@|/home/|/tmp/|lopnr", u[[col]])),
      label = paste0("column ", col, " holds a private string")
    )
  }
})

# THE FILL ====

test_that("lmed_pre2dup_reads_v20261218() gives one Utrogest licence row one unit", {
  x <- lmed_pre2dup_reads_v20261218(
    p6_utrogest(1L),
    "lopnr",
    1L,
    lmed_read_product_table_v20261105(),
    "C1"
  )
  expect_identical(nrow(x), 1L)
  expect_identical(x$product_category, "C1")
  expect_false(is.na(x$group))
  expect_identical(x$antal, 1)
  expect_identical(x$fddd, 30)
})

test_that("the probe woman gets 14 weeks of oestrogen with progesterone under v20261218 and none under v20261207", {
  new <- p6_run(add_lmed_v20261218, p6_probe_skeleton(), p6_probe_lmed())
  old <- p6_run(add_lmed_v20261207, p6_probe_skeleton(), p6_probe_lmed())
  expect_identical(
    p6_bioidentical_weeks(new),
    sprintf("2020-%02d", 23:36)
  )
  expect_identical(length(p6_bioidentical_weeks(old)), 0L)
})

test_that("a licence dispensing of 3 packs gives the approachpre2dup3 of 1 pack", {
  one <- p6_run(add_lmed_v20261218, p6_probe_skeleton(), p6_probe_lmed())
  three <- p6_run(
    add_lmed_v20261218,
    p6_probe_skeleton(),
    p6_probe_lmed(antal = 3)
  )
  expect_identical(three$approachpre2dup3, one$approachpre2dup3)
  expect_identical(length(p6_bioidentical_weeks(three)), 14L)
})

test_that("lmed_pre2dup_reads_v20261218() leaves a licence-name row with fddd unchanged", {
  lmed <- p6_utrogest(1L, antal = 2, fddd = 45)
  tab <- lmed_read_product_table_v20261105()
  new <- lmed_pre2dup_reads_v20261218(lmed, "lopnr", 1L, tab, "C1")
  old <- lmed_pre2dup_reads_v20261206(lmed, "lopnr", 1L, tab, "C1")
  expect_identical(new, old)
  expect_identical(new$antal, 2)
  expect_identical(new$fddd, 45)
})

# THE COLUMNS OUTSIDE PRE2DUP ====

# The ATC code and the dosage form of each product of fake_lmed_2026, from
# the 2026-11-05 product table. Paracetamol is a fixture-only name with no
# row in the table, so the fixture drops it, as test-v20261002-approach5.R
# does.
p6_fake_products <- data.table::data.table(
  produkt = c(
    "Divigel",
    "Progynon",
    "Vagifem",
    "Blissel",
    "Oestriolaspen",
    "Premarina",
    "Neofollin",
    "Estalis",
    "Activelle",
    "Indivina",
    "Femostonconti",
    "Climodien",
    "Angemin",
    "Sequidot",
    "Trisekvens",
    "Trivina",
    "Femoston",
    "Utrogestan",
    "Cerazette",
    "Provera",
    "Livial",
    "Duavive",
    "Nebido",
    "MiniPe",
    "Exlutena",
    "Nexplanon",
    "Jadelle",
    "Mirena",
    "Jaydess"
  ),
  atc = c(
    "G03CA03",
    "G03CA03",
    "G03CA03",
    "G03CA04",
    "G03CA04",
    "G03CA57",
    "G03CA03",
    "G03FA01",
    "G03FA01",
    "G03FA12",
    "G03FA14",
    "G03FA15",
    "G03FA17",
    "G03FB05",
    "G03FB05",
    "G03FB06",
    "G03FB08",
    "G03DA04",
    "G03AC09",
    "G03DA02",
    "G03CX01",
    "G03CC07",
    "G03BA03",
    "G03AC01",
    "G03AC02",
    "G03AC08",
    "G03AC03",
    "G02BA03",
    "G02BA03"
  ),
  lform = c(
    "Gel",
    "Dragerad tablett",
    "Vaginaltablett",
    "Vaginalgel",
    "Tablett",
    "Tablett",
    "Injektionsvätska, lösning",
    "Depotplåster",
    "Filmdragerad tablett",
    "Tablett",
    "Filmdragerad tablett",
    "Tablett",
    "Filmdragerad tablett",
    "Depotplåster",
    "Tablett",
    "Tablett",
    "Filmdragerad tablett",
    "Kapsel, mjuk",
    "Filmdragerad tablett",
    "Tablett",
    "Tablett",
    "Tablett med modifierad frisättning",
    "Injektionsvätska, lösning",
    "Tablett",
    "Tablett",
    "Implantat",
    "Implantat",
    "Intrauterint inlägg",
    "Intrauterint inlägg"
  )
)

# fake_lmed_2026 with atc, lnmn, antal and lform, plus the probe woman as
# person 101. The Utrogestan rows take the oral 100 mg name that the
# 2026-08-28 goldens use.
p6_fixture <- function() {
  lmed <- data.table::setDT(data.table::copy(mht::fake_lmed_2026))
  lmed <- lmed[produkt != "Paracetamol"]
  at <- match(lmed$produkt, p6_fake_products$produkt)
  stopifnot(!anyNA(at))
  lmed[, atc := p6_fake_products$atc[at]]
  lmed[, lform := p6_fake_products$lform[at]]
  lmed[, lnmn := paste0(produkt, ", fixture")]
  lmed[produkt == "Utrogestan", lnmn := "Utrogestan, kapsel, mjuk 100 mg"]
  lmed[, antal := 1]
  lmed <- rbind(
    lmed[, c("lopnr", "edatum", "atc", "produkt", "fddd", "lnmn", "antal", "lform")],
    p6_probe_lmed(101L)
  )
  skeleton <- rbind(
    data.table::copy(mht::fake_skeleton_mht)[, c("id", "isoyearweek")],
    p6_probe_skeleton(101L)
  )
  return(list(lmed = lmed, skeleton = skeleton))
}

test_that("add_lmed_v20261218() equals add_lmed_v20261207() outside the PRE2DUP approach columns", {
  fx <- p6_fixture()
  new <- p6_run(add_lmed_v20261218, data.table::copy(fx$skeleton), fx$lmed)
  old <- p6_run(add_lmed_v20261207, data.table::copy(fx$skeleton), fx$lmed)
  added <- setdiff(names(new), c("id", "isoyearweek"))
  expect_identical(length(added), 103L)
  expect_identical(names(new), names(old))

  pre2dup <- grepl("^(rd_)?approachpre2dup", added)
  expect_identical(sum(pre2dup), 34L)
  for (col in added[!pre2dup]) {
    expect_identical(new[[col]], old[[col]], label = col)
  }
  # The licence dispensing makes the two sets differ.
  expect_false(identical(new$approachpre2dup3, old$approachpre2dup3))

  cov_new <- attr(new, "pre2dup_coverage")
  cov_old <- attr(old, "pre2dup_coverage")
  g <- "C1|G03DA04|Kapsel, mjuk"
  expect_identical(cov_new$group, cov_old$group)
  matched <- function(cov) {
    return(round(cov$n_purchases * cov$coverage)[cov$group == g])
  }
  expect_identical(
    cov_new$n_purchases[cov_new$group == g],
    cov_old$n_purchases[cov_old$group == g] + 1L
  )
  expect_identical(matched(cov_new), matched(cov_old) + 1)
})
