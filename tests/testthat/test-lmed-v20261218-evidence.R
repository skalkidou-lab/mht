# The checks that the old article on add_lmed_v20261218() held and that the
# two new articles do not: agreement with older functions, malformed inputs
# and error messages, the synthetic fixture, and the exhaustive rule checks.
# Each test_that() names the old chunk it comes from.

ev_rec <- setdiff(lmed_categories_v20261206, c("D2", "D3", "E1"))
ev_monday <- as.Date("2020-01-06")
ev_utrogestan <- "Utrogestan, kapsel, mjuk 100 mg"
ev_product_table <- system.file(
  "2023-mht",
  "product_table_20261105.xlsx",
  package = "mht"
)
ev_codebook <- system.file(
  "2023-mht",
  "dataDictionary20261105.xlsx",
  package = "mht"
)
ev_read_rows <- function(path) {
  sheets <- setdiff(readxl::excel_sheets(path), "README")
  return(data.table::rbindlist(
    lapply(sheets, function(s) {
      data.table::setDT(suppressMessages(
        readxl::read_excel(path, sheet = s, col_types = "text")
      ))
    }),
    use.names = TRUE,
    fill = TRUE
  ))
}
ev_ptab <- ev_read_rows(ev_product_table)
ev_groups <- data.table::setDT(readxl::read_excel(
  ev_codebook,
  sheet = "MHT_groups",
  col_types = "text"
))
ev_groups <- ev_groups[!is.na(Preparatnamn)]
ev_cat_order <- function(x) {
  x <- unique(x)
  return(x[order(substr(x, 1, 1), as.integer(substring(x, 2)))])
}
ev_key_of <- function(p) lmed_normalize_product_name_v20260828(p)
ev_cat_of <- function(p) {
  unique(ev_ptab[produkt_clean == ev_key_of(p), classification])
}

# One dispensing for person 1 on the Monday of toy week `start_week`.
ev_rx <- function(
  produkt,
  start_week,
  n_weeks,
  lnmn = NA_character_,
  fddd = 7 * n_weeks
) {
  return(data.table::data.table(
    lopnr = 1L,
    edatum = ev_monday + 7L * (start_week - 1L),
    atc = NA_character_,
    produkt = produkt,
    fddd = fddd,
    lnmn = lnmn,
    antal = 1,
    lform = NA_character_
  ))
}
# add_lmed_v20261218() on a toy skeleton, with no PRE2DUP category, so the
# approach* columns and the approachpre2dup* columns follow the duration rule.
ev_toy <- function(lmed, n_weeks = 40L, categories = character(0)) {
  return(withCallingHandlers(
    lmed_toy_run_v20261218(lmed, n_weeks, categories),
    warning = function(w) {
      if (grepl("classified prescriptions dropped", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  ))
}
# Evaluate `expr`, muffling only the warning about dropped prescriptions.
ev_muffle <- function(expr) {
  return(withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl("classified prescriptions dropped", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  ))
}
ev_skeleton <- function(n_weeks = 40L) {
  return(data.table::data.table(
    id = 1L,
    isoyearweek = cstime::date_to_isoyearweek_c(
      ev_monday + 7L * (seq_len(n_weeks) - 1L)
    ),
    week = seq_len(n_weeks)
  ))
}
ev_no_stays <- data.table::data.table(
  lopnr = integer(0),
  indatum = as.Date(character(0)),
  utdatum = as.Date(character(0))
)
ev_rd_rule <- function(rule) {
  return(c(outer(
    paste0("rd_approach", c(1:6, "3b")),
    paste0(c("_single_", "_multiple_"), rule),
    paste0
  )))
}
ev_rd_cols <- ev_rd_rule("prev3y")
ev_rd_any <- ev_rd_rule("prevany")
ev_runs <- function(levels, n) rep(levels, n)
ev_none <- "local_or_none_mht"

# The synthetic fixture, as the old article prepared it.
ev_lmed <- data.table::copy(mht::fake_lmed_2026)
ev_lmed[, lnmn := NA_character_]
ev_lmed[produkt == "Utrogestan", lnmn := ev_utrogestan]
ev_lmed <- ev_lmed[produkt != "Paracetamol"]
ev_lmed <- rbind(
  ev_lmed,
  data.table::data.table(
    lopnr = 18L,
    produkt = "Estradiol Valerate",
    edatum = as.Date("2016-05-23"),
    fddd = 28,
    lnmn = NA_character_
  )
)
ev_lmed18 <- data.table::copy(ev_lmed)[, `:=`(
  atc = NA_character_,
  antal = 1,
  lform = NA_character_
)]
ev_fixture <- data.table::copy(mht::fake_skeleton_mht)
# One fixture dispensation has no positive duration; the test "the fixture run
# materialises the 33 grid categories" checks the warning.
ev_fixture_warning <- character(0)
withCallingHandlers(
  add_lmed_v20261218(
    ev_fixture,
    ev_lmed18,
    ev_no_stays,
    pre2dup_categories = character(0),
    verbose = FALSE
  ),
  warning = function(w) {
    ev_fixture_warning <<- c(ev_fixture_warning, conditionMessage(w))
    invokeRestart("muffleWarning")
  }
)
ev_categories <- grep("^[A-I][0-9]+$", names(ev_fixture), value = TRUE)

# The approach rules, as the old chunks `unread` and `rule-table` read them.
ev_pg <- data.table::setDT(suppressMessages(readxl::read_excel(
  ev_codebook,
  sheet = "post_grouping",
  col_types = "text"
)))
ev_pg <- ev_pg[!is.na(approach)]
ev_ex_cols <- grep("^doesnotinclude", names(ev_pg), value = TRUE)
ev_pg[,
  excludes := apply(.SD, 1, function(r) {
    paste(ev_cat_order(r[!is.na(r)]), collapse = " ")
  }),
  .SDcols = ev_ex_cols
]
alone_in <- function(a, v) {
  ev_cat_order(ev_pg[
    approach == a & variable == v & !is.na(includes1) & is.na(includes2),
    includes1
  ])
}
pair_in <- function(a, v, col) {
  ev_cat_order(na.omit(ev_pg[
    approach == a & variable == v & !is.na(includes2)
  ][[col]]))
}
excludes_in <- function(a, v) {
  unique(ev_pg[approach == a & variable == v & !is.na(includes1), excludes])
}
ev_b_route <- unique(ev_ptab[
  classification %like% "^B",
  .(category = classification, route)
])
b_oral <- ev_cat_order(ev_b_route[route == "oral", category])
b_patch <- ev_cat_order(ev_b_route[route == "transdermal", category])
partners_all <- setdiff(grep("^[CDEI]", ev_categories, value = TRUE), "D4")
bioidentical <- c("B4", "B11")
progesterone <- pair_in("4", "oral_estrogen_progesterone", "includes2")
other_pg <- pair_in("4", "oral_estrogen_other_progestogen", "includes2")

test_that("the local categories, E1, C1 and C5 have their routes and ATC codes", {
  # from chunk methods-values
  local_cats <- sort(unique(ev_pg[
    approach == "6" & variable == "local_mht",
    includes1
  ]))
  expect_identical(local_cats, c("A3", "A4", "A5"))
  expect_identical(
    unique(ev_ptab[classification %in% c("A3", "A4"), route]),
    "vaginal"
  )
  expect_identical(unique(ev_ptab[classification == "A5", route]), "oral")
  expect_identical(unique(ev_ptab[classification == "A3", atc]), "G03CA03")
  expect_setequal(
    ev_ptab[classification == "A4", atc],
    c("G03CA04", "G03CC06", "G03XX01")
  )
  expect_identical(unique(ev_ptab[classification == "A5", atc]), "G03CA04")
  expect_true(all(ev_ptab[classification == "E1", atc] == "G02BA03"))
  expect_setequal(
    ev_ptab[classification %in% c("C1", "C5"), unique(atc)],
    c("G03DA04", "G03DB01")
  )
  month_days <- lmed_durations_v20261105(
    data.table::data.table(
      lopnr = 1L,
      produkt = "Provera",
      lnmn = NA_character_,
      edatum = ev_monday,
      fddd = 12
    ),
    lmed_read_product_table_v20261105(),
    verbose = FALSE
  )$duration_days /
    3
  expect_equal(month_days, 28)
})

test_that("PRE2DUP periods take the 4-week bridge and both former-use rules", {
  # from chunk pre2dup-methods-values
  pd_rx <- function(produkt, atc, lnmn, lform, week, fddd, antal = 1) {
    return(data.table::data.table(
      lopnr = 1L,
      edatum = ev_monday + 7L * (week - 1L),
      atc = atc,
      produkt = produkt,
      fddd = fddd,
      lnmn = lnmn,
      antal = antal,
      lform = lform
    ))
  }
  pd_divigel <- function(week, fddd = 91) {
    pd_rx("Divigel", "G03CA03", "Divigel, gel 1 mg", "Gel", week, fddd)
  }
  pd_grid <- function(n_weeks) ev_skeleton(n_weeks)[, week := NULL][]
  design <- lmed_read_pre2dup_design_v20261218()
  pd_weeks <- function(lmed, n_weeks, categories) {
    tab <- lmed_read_product_table_v20261105()
    work <- pd_grid(n_weeks)
    work[, .caller_row := seq_len(.N)]
    reads <- lmed_read_set_v20260828(lmed, "lopnr", 1L)
    intervals <- lmed_durations_v20261105(reads, tab, verbose = FALSE)
    apply_lmed_categories_to_skeleton_v20260828(work, intervals, verbose = FALSE)
    p2 <- lmed_pre2dup_table_v20261206(work, ".caller_row")
    without <- data.table::copy(p2)
    pre2dup_reads <- lmed_pre2dup_reads_v20261218(
      lmed,
      "lopnr",
      1L,
      tab,
      categories
    )
    routed <- lmed_pre2dup_route_v20261207(
      p2,
      pre2dup_reads,
      ev_no_stays,
      "lopnr",
      categories,
      FALSE,
      design
    )
    lmed_restore_order_v20261206(without, ".caller_row")
    lmed_restore_order_v20261206(routed$p2, ".caller_row")
    return(list(without = without, with = routed$p2, coverage = routed$coverage))
  }
  inner_gaps <- function(x) {
    covered <- which(x)
    gap <- setdiff(seq(min(covered), max(covered)), covered)
    return(split(gap, cumsum(c(1L, diff(gap) != 1L))))
  }
  bridge_weeks <- 4L
  layouts <- list()
  for (k in 1:40) {
    lmed <- rbind(pd_divigel(1L), pd_divigel(1L + k))
    sets <- pd_weeks(lmed, 120L, ev_rec)
    gaps <- inner_gaps(sets$with$A1)
    w <- as.character(lengths(gaps))
    if (
      length(gaps) == 1L &&
        w %in% as.character(bridge_weeks + 0:1) &&
        is.null(layouts[[w]])
    ) {
      layouts[[w]] <- list(lmed = lmed, gap = gaps[[1]], sets = sets)
    }
    if (length(layouts) == 2L) break
  }
  expect_setequal(names(layouts), as.character(bridge_weeks + 0:1))
  reference_of <- function(n) {
    if (n == 6L) "no_local_or_systemic_mht" else ev_none
  }
  for (w in names(layouts)) {
    gap <- layouts[[w]]$gap
    skel <- ev_toy(layouts[[w]]$lmed, 120L, ev_rec)
    expect_identical(attr(skel, "pre2dup_coverage"), layouts[[w]]$sets$coverage)
    for (n in 1:6) {
      col <- skel[[paste0("approachpre2dup", n)]]
      level <- col[min(gap) - 1L]
      inside <- if (length(gap) == bridge_weeks) level else reference_of(n)
      expect_true(level != reference_of(n))
      expect_identical(col[max(gap) + 1L], level)
      expect_true(all(col[gap] == inside))
    }
  }
  expect_true(all(vapply(
    layouts,
    function(l) "A1" %in% l$sets$coverage$product_category,
    logical(1)
  )))
  expect_true(any(vapply(
    layouts,
    function(l) !identical(l$sets$with$A1, l$sets$without$A1),
    logical(1)
  )))
  no_a1 <- setdiff(ev_rec, "A1")
  former <- vapply(
    150:160,
    function(n) {
      skel <- ev_toy(pd_divigel(1L, 7 * n), n + 4L, no_a1)
      stopifnot(all(skel$approachpre2dup1[seq_len(n)] == "systemic_mht"))
      return(c(
        skel$rd_approachpre2dup1_single_prev3y[n + 1L],
        skel$rd_approachpre2dup1_single_prevany[n + 1L]
      ))
    },
    character(2)
  )
  expect_identical(
    former[1, ],
    ifelse(150:160 >= 156L, "previous3y", "exclude")
  )
  expect_true(all(former[2, ] == "previousany"))
  restart <- ev_toy(
    rbind(pd_divigel(1L, 210), pd_divigel(41L, 210)),
    80L,
    no_a1
  )
  expect_true(all(restart$rd_approachpre2dup1_single_prev3y[41:80] == "exclude"))
  expect_true(all(
    restart$rd_approachpre2dup1_single_prevany[41:80] == "exclude"
  ))
  expect_identical(
    restart$rd_approachpre2dup1_multiple_prevany[41],
    "systemic_mht"
  )
  expect_identical(ev_ptab[classification == "G1", unique(produkt_clean)], "duavive")
  expect_identical(ev_ptab[produkt_clean == "prolutex", unique(classification)], "C2")
  expect_true(all(
    ev_groups[!is.na(minimum_monthly_dose), Subgrupp] %in% ev_rec
  ))
})

test_that("the PRE2DUP columns add to the columns of add_lmed_v20261113()", {
  # from chunk pre2dup-columns
  vagifem <- data.table::data.table(
    lopnr = 1L,
    edatum = ev_monday + 56L * (0:6),
    atc = "G03CA03",
    produkt = "Vagifem",
    fddd = 15,
    lnmn = "Vagifem, vaginaltablett 25 mikrogram Orifarm AB",
    antal = 1,
    lform = "Vaginaltablett"
  )
  rule_cols <- ev_skeleton(60L)
  add_lmed_v20261113(rule_cols, vagifem, verbose = FALSE)
  pre2dup_cols <- ev_skeleton(60L)
  add_lmed_v20261218(
    pre2dup_cols,
    vagifem,
    ev_no_stays,
    pre2dup_categories = "A3",
    verbose = FALSE
  )
  for (n in names(rule_cols)) {
    expect_identical(pre2dup_cols[[n]], rule_cols[[n]])
  }
  new_cols <- setdiff(names(pre2dup_cols), names(rule_cols))
  expect_identical(
    new_cols[!startsWith(new_cols, "rd_")],
    paste0("approachpre2dup", 1:6)
  )
  expect_identical(sum(startsWith(new_cols, "rd_approachpre2dup")), 28L)
  no_rd <- ev_skeleton(60L)
  add_lmed_v20261218(
    no_rd,
    vagifem,
    ev_no_stays,
    pre2dup_categories = "A3",
    create_rd = FALSE,
    verbose = FALSE
  )
  expect_false(any(startsWith(names(no_rd), "rd_")))
  expect_error(
    add_lmed_v20261218(
      ev_skeleton(60L),
      vagifem,
      ev_no_stays,
      pre2dup_categories = "D3",
      verbose = FALSE
    ),
    "must not contain D3",
    fixed = TRUE
  )
  expect_error(
    add_lmed_v20261218(
      ev_skeleton(60L),
      vagifem,
      ev_no_stays,
      pre2dup_categories = "E1",
      verbose = FALSE
    ),
    "must not contain E1",
    fixed = TRUE
  )
  # With no PRE2DUP category, the two families are equal.
  plain <- ev_toy(vagifem, 60L)
  for (n in 1:6) {
    expect_identical(
      plain[[paste0("approachpre2dup", n)]],
      plain[[paste0("approach", n)]]
    )
  }
})

test_that("the licence rows of the design carry the licence table durations", {
  # from chunk licence-units
  units <- data.table::fread(
    system.file(
      "2023-mht",
      "pre2dup_licence_units_20261218.csv",
      package = "mht"
    ),
    colClasses = "character",
    encoding = "UTF-8"
  )
  design <- data.table::as.data.table(lmed_read_pre2dup_design_v20261218())[
    grepl("licence refill interval", source, fixed = TRUE)
  ]
  expect_identical(nrow(units), 3L)
  expect_true(all(units$unit_ddd == "30"))
  expect_identical(design$lnmn, units$lnmn)
  expect_identical(design$pack_ddd, as.numeric(units$unit_ddd))
  expect_identical(design$dur_min, as.numeric(units$dur_min))
  expect_identical(design$dur_usual, as.numeric(units$dur_usual))
  expect_identical(design$dur_max, as.numeric(units$dur_max))
})

test_that("a product name with no row stops the run", {
  # from chunk lookup
  expect_error(
    ev_toy(ev_rx("Estradot Matrix", 1, 10)),
    "^1 delivered products have no row"
  )
})

test_that("unknown products of people outside the skeleton stop the run", {
  # from chunk unknown
  outside <- ev_rx(paste("Unknown product", 1:6), 1, 4)[, lopnr := 99L][]
  skel <- ev_skeleton()
  msg <- tryCatch(
    {
      add_lmed_v20261218(
        skel,
        rbind(ev_rx("Divigel", 1, 10), outside),
        ev_no_stays,
        pre2dup_categories = character(0),
        verbose = FALSE
      )
      NA_character_
    },
    error = conditionMessage
  )
  expect_true(startsWith(msg, "6 delivered products have no row"))
  expect_identical(
    lengths(regmatches(msg, gregexpr("Unknown product", msg))),
    5L
  )
  expect_identical(names(skel), c("id", "isoyearweek", "week"))
})

test_that("the product table validator rejects each broken row", {
  # from chunk validation
  validate <- lmed_validate_product_table_v20260902
  i <- which(ev_ptab$classification == "A1")[1]
  expect_error(
    validate(data.table::copy(ev_ptab)[i, classification := "Al"]),
    "neither a materialised category nor notmht"
  )
  expect_error(
    validate(data.table::copy(ev_ptab)[i, exclude_entire_person := "yes"]),
    "exclude_entire_person column carries YES"
  )
  expect_error(
    validate(data.table::copy(ev_ptab)[i, produkt_clean := "estradot"]),
    "not produkt_raw normalised"
  )
  expect_no_error(validate(data.table::copy(ev_ptab)))
})

test_that("the 2026-11-05 product table is a byte copy of the 2026-10-02 one", {
  # from chunk changed-table
  before <- system.file(
    "2023-mht",
    "product_table_20261002.xlsx",
    package = "mht"
  )
  expect_identical(
    unname(tools::md5sum(ev_product_table)),
    unname(tools::md5sum(before))
  )
})

test_that("the 2026-11-05 codebook adds 19 approach 6 rules and nothing else", {
  # from chunk changed-codebook
  before <- system.file(
    "2023-mht",
    "dataDictionary20261002.xlsx",
    package = "mht"
  )
  expect_identical(
    readxl::excel_sheets(ev_codebook),
    readxl::excel_sheets(before)
  )
  for (s in setdiff(readxl::excel_sheets(ev_codebook), "post_grouping")) {
    expect_identical(
      suppressMessages(readxl::read_excel(ev_codebook, sheet = s, col_types = "text")),
      suppressMessages(readxl::read_excel(before, sheet = s, col_types = "text"))
    )
  }
  rules <- lmed_read_approach_rules_v20261105()
  rules_before <- lmed_read_approach_rules_v20261002()
  approach_of <- vapply(rules, function(r) as.character(r$approach), "")
  raw_pg <- function(path) {
    x <- data.table::setDT(suppressMessages(
      readxl::read_excel(path, sheet = "post_grouping", col_types = "text")
    ))
    return(x[!is.na(approach)])
  }
  pg_now <- raw_pg(ev_codebook)
  pg_old <- raw_pg(before)
  expect_identical(pg_now[seq_len(nrow(pg_old))], pg_old)
  expect_true(all(pg_now[-seq_len(nrow(pg_old)), approach] == "6"))
  expect_length(rules_before, 182L)
  expect_length(rules, 201L)
  expect_identical(sum(approach_of == "6"), 19L)
  expect_identical(rules[approach_of != "6"], rules_before)
})

test_that("the duration layer applies fixed durations and whole months", {
  # from chunk durations
  u <- ev_groups[Preparatnamn == "Utrogestan"]
  expect_identical(nrow(u), 2L)
  expect_identical(nrow(u[is.na(strength_mg_min) & strength_mg_max == "150"]), 1L)
  expect_identical(nrow(u[strength_mg_min == "150" & is.na(strength_mg_max)]), 1L)
  cases <- data.table::data.table(
    produkt = c(
      "Divigel", "Cerazette", "Provera", "Provera", "Utrogestan",
      "Utrogestan", "Utrogestan", "Utrogestan 100mg Capsules", "Utrogest",
      "Gepretix", "Mirena", "Jaydess", "Divigel", "Divigel", "Mirena"
    ),
    lnmn = c(
      NA, NA, NA, NA, "Utrogestan, kapsel, mjuk 100 mg",
      "Utrogestan, kapsel, mjuk 150 mg", "Utrogestan, kapsel, mjuk 200 mg",
      "Utrogestan, kapsel, mjuk 100 mg", "Utrogest, kapsel, mjuk 100 mg",
      "Gepretix, kapsel, mjuk 100 mg", NA, NA, NA, NA, NA
    ),
    edatum = ev_monday,
    fddd = c(90, 28, 28, 8, 30, 30, 30, 30, 30, 30, 1, 1, NA, 90, NA)
  )
  cases[, lopnr := seq_len(.N)]
  cases[14, edatum := NA]
  warned <- character(0)
  intervals <- withCallingHandlers(
    lmed_durations_v20261105(
      cases,
      lmed_read_product_table_v20261105(),
      verbose = FALSE
    ),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  days <- intervals[match(seq_len(nrow(cases)), lopnr), duration_days]
  expect_identical(
    as.numeric(days),
    c(90, 196, 196, NA, 28, 56, 56, 28, 28, 28, 1680, 1008, NA, NA, 1680)
  )
  expect_identical(
    warned,
    paste(
      "3 of 15 classified prescriptions dropped: 1 with no duration,",
      "1 with a duration that is no positive number of days, 1 with no dispensing date"
    )
  )
})

test_that("a skeleton with a missing week stops the run", {
  # from chunk gapped
  gapped <- ev_skeleton()[-5]
  expect_error(
    add_lmed_v20261218(
      gapped,
      ev_rx("Divigel", 1, 10),
      ev_no_stays,
      pre2dup_categories = character(0),
      verbose = FALSE
    ),
    "id 1 has 39 rows, 39 distinct weeks, spanning 40 weeks",
    fixed = TRUE
  )
  expect_identical(names(gapped), c("id", "isoyearweek", "week"))
})

test_that("an annual skeleton row stops the run", {
  # from chunk annual
  annual <- rbind(
    data.table::data.table(id = 1L, isoyearweek = "1946-**", week = 0L),
    ev_skeleton()
  )
  expect_error(
    add_lmed_v20261218(
      annual,
      ev_rx("Divigel", 1, 10),
      ev_no_stays,
      pre2dup_categories = character(0),
      verbose = FALSE
    ),
    "no ISO week: 1946-**",
    fixed = TRUE
  )
  expect_identical(names(annual), c("id", "isoyearweek", "week"))
})

test_that("the fixture run materialises the 33 grid categories", {
  # from chunk fixture
  expect_length(ev_categories, 33L)
  expect_identical(
    ev_fixture_warning,
    paste(
      "1 of 128 classified prescriptions dropped: 0 with no duration,",
      "1 with a duration that is no positive number of days, 0 with no dispensing date"
    )
  )
  expect_true(all(c("A1", "C1") %in% ev_categories))
  used <- ev_fixture[, lapply(.SD, sum), .SDcols = ev_categories]
  expect_true(used$A1 > 0L)
})

test_that("the fixture columns agree with add_lmed_v20261113() and add_lmed_v20261112()", {
  # from chunk agree
  newer <- data.table::copy(mht::fake_skeleton_mht)
  ev_muffle(add_lmed_v20261113(newer, ev_lmed, verbose = FALSE))
  shared <- ev_fixture[, names(newer), with = FALSE]
  data.table::setattr(shared, "pre2dup_coverage", NULL)
  expect_identical(shared, newer)
  older <- data.table::copy(mht::fake_skeleton_mht)
  ev_muffle(add_lmed_v20261112(older, ev_lmed, verbose = FALSE))
  value_of <- c(prev3y = "previous3y", prevany = "previousany")
  mapped <- data.table::copy(older)
  for (col in c(ev_rd_cols, ev_rd_any)) {
    value <- value_of[[sub("^.*_", "", col)]]
    data.table::set(
      mapped,
      i = which(mapped[[col]] == "previous"),
      j = col,
      value = value
    )
  }
  expect_identical(names(newer), names(older))
  expect_true(all(vapply(
    c(ev_rd_cols, ev_rd_any),
    function(col) any(older[[col]] == "previous"),
    logical(1)
  )))
  expect_identical(newer, mapped)
  expect_false(any(vapply(
    newer,
    function(x) isTRUE(any(x == "previous")),
    logical(1)
  )))
})

test_that("approach 1 rules: systemic MHT and tibolone", {
  # from chunk approach-1
  expect_identical(
    alone_in("1", "systemic_mht"),
    ev_cat_order(c("A1", "A2", "A6", b_oral, b_patch))
  )
  expect_true(all(is.na(ev_pg[approach == "1", includes2])))
  expect_identical(alone_in("1", "tibolone"), "F1")
  expect_setequal(c(b_oral, b_patch), ev_b_route$category)
  expect_length(b_patch, 2L)
  expect_length(b_oral, 10L)
})

test_that("approach 2 rules: route of the oestrogen", {
  # from chunk approach-2
  expect_identical(
    alone_in("2", "transdermal_estrogen"),
    ev_cat_order(c("A1", b_patch))
  )
  expect_identical(
    alone_in("2", "peroral_estrogen"),
    ev_cat_order(c("A2", "A6", b_oral))
  )
  expect_true(all(is.na(ev_pg[approach == "2", includes2])))
  expect_identical(alone_in("2", "tibolone"), "F1")
})

test_that("approach 3 rules: the progestogen", {
  # from chunk approach-3
  expect_identical(alone_in("3", "estrogen_only"), c("A1", "A2", "A6"))
  expect_identical(
    excludes_in("3", "estrogen_only"),
    paste(ev_cat_order(c(b_oral, b_patch, partners_all)), collapse = " ")
  )
  v <- "estrogen_progesterone_bioidentical"
  expect_identical(alone_in("3", v), bioidentical)
  expect_identical(pair_in("3", v, "includes1"), c("A1", "A2", "A6"))
  expect_identical(pair_in("3", v, "includes2"), c("C1", "C5"))
  expect_identical(
    alone_in("3", "estrogen_progesterone_synthetic"),
    setdiff(ev_cat_order(c(b_oral, b_patch)), bioidentical)
  )
  expect_identical(
    pair_in("3", "estrogen_progesterone_synthetic", "includes2"),
    setdiff(partners_all, c("C1", "C5"))
  )
  expect_identical(alone_in("3", "tibolone"), "F1")
})

test_that("approach 4 rules: route by type of progestogen", {
  # from chunk approach-4
  expect_identical(progesterone, c("C1", "C5"))
  expect_identical(other_pg, setdiff(partners_all, c("C1", "C2", "C5")))
  expect_identical(
    pair_in("4", "transdermal_estrogen_progesterone", "includes2"),
    progesterone
  )
  expect_identical(
    pair_in("4", "transdermal_estrogen_other_progestogen", "includes2"),
    other_pg
  )
  for (v in c("oral_estrogen_progesterone", "oral_estrogen_other_progestogen")) {
    expect_identical(pair_in("4", v, "includes1"), c("A2", "A6"))
  }
  for (v in c(
    "transdermal_estrogen_progesterone",
    "transdermal_estrogen_other_progestogen"
  )) {
    expect_identical(pair_in("4", v, "includes1"), "A1")
  }
  expect_identical(alone_in("4", "oral_estrogen_progesterone"), bioidentical)
  expect_identical(
    alone_in("4", "oral_estrogen_other_progestogen"),
    setdiff(b_oral, bioidentical)
  )
  expect_identical(alone_in("4", "transdermal_estrogen_other_progestogen"), b_patch)
  expect_length(alone_in("4", "transdermal_estrogen_progesterone"), 0L)
  expect_identical(alone_in("4", "estrogen_only"), c("A1", "A2", "A6"))
  expect_identical(
    excludes_in("4", "estrogen_only"),
    excludes_in("3", "estrogen_only")
  )
  expect_identical(alone_in("4", "tibolone"), "F1")
  expect_identical(
    ev_pg[approach == "4" & is.na(includes1), variable],
    "local_or_none_mht"
  )
  expect_identical(
    setdiff(
      ev_cat_order(na.omit(ev_pg[approach == "3", includes2])),
      c(progesterone, other_pg)
    ),
    "C2"
  )
})

test_that("the categories that approach 4 reads have the stated routes", {
  # from chunk approach-4-categories
  four <- ev_pg[approach == "4" & !is.na(includes1)]
  read4 <- ev_cat_order(c(four$includes1, na.omit(four$includes2)))
  expect_length(read4, 26L)
  route_of <- function(cats) unique(ev_ptab[classification %in% cats, route])
  expect_identical(
    route_of(c("A2", "A6", "B2", "B3", "B4", "B5", "B6", "B8", "B9", "B10", "B11", "B12")),
    "oral"
  )
  expect_identical(route_of(c("A1", "B1", "B7")), "transdermal")
  expect_identical(route_of("C2"), "injection")
  products <- c(
    "Femoston", "Femostonconti", "Cerazette", "Slinda", "Provera",
    "Primolut-Nor", "Depo-Provera", "Nexplanon", "Jadelle", "Prolutex"
  )
  expect_identical(
    vapply(products, ev_cat_of, ""),
    c(
      Femoston = "B11", Femostonconti = "B4", Cerazette = "C3", Slinda = "C3",
      Provera = "C4", `Primolut-Nor` = "C4", `Depo-Provera` = "D1",
      Nexplanon = "D2", Jadelle = "D3", Prolutex = "C2"
    )
  )
})

test_that("approach 5 rules: oestrogen with an IUD against another progestogen", {
  # from chunk approach-5
  five <- ev_pg[approach == "5"]
  oestrogens <- c("A1", "A2", "A6")
  expect_identical(nrow(five), 47L)
  expect_identical(alone_in("5", "estrogen_progesterone"), bioidentical)
  expect_identical(pair_in("5", "estrogen_progesterone", "includes1"), oestrogens)
  expect_identical(pair_in("5", "estrogen_progesterone", "includes2"), progesterone)
  expect_identical(
    alone_in("5", "estrogen_other_progestogen"),
    setdiff(ev_cat_order(c(b_oral, b_patch)), bioidentical)
  )
  expect_identical(pair_in("5", "estrogen_other_progestogen", "includes1"), oestrogens)
  expect_identical(
    pair_in("5", "estrogen_other_progestogen", "includes2"),
    setdiff(other_pg, "E1")
  )
  expect_length(alone_in("5", "estrogen_iud"), 0L)
  expect_identical(pair_in("5", "estrogen_iud", "includes1"), oestrogens)
  expect_identical(pair_in("5", "estrogen_iud", "includes2"), "E1")
})

test_that("approach 5 rules are approach 4 rules, regrouped", {
  # from chunk approach-5-sets
  four <- ev_pg[approach == "4" & !is.na(includes1)]
  five <- ev_pg[approach == "5"]
  rule_key <- function(x) paste(x$includes1, x$includes2, x$excludes)
  rules_of <- function(a, v) rule_key(ev_pg[approach == a & variable %chin% v])
  progesterone4 <- c("oral_estrogen_progesterone", "transdermal_estrogen_progesterone")
  other4 <- c("oral_estrogen_other_progestogen", "transdermal_estrogen_other_progestogen")
  iud4 <- four[
    variable %chin% other4 & (includes1 %chin% "E1" | includes2 %chin% "E1")
  ]
  copied <- c("estrogen_only", "tibolone", "local_or_none_mht")
  expect_identical(anyDuplicated(rule_key(five)), 0L)
  expect_setequal(
    rules_of("5", "estrogen_progesterone"),
    rules_of("4", progesterone4)
  )
  expect_length(rules_of("5", "estrogen_progesterone"), 8L)
  pooled <- rules_of("5", c("estrogen_other_progestogen", "estrogen_iud"))
  expect_setequal(pooled, rules_of("4", other4))
  expect_length(pooled, 34L)
  expect_setequal(rules_of("5", "estrogen_iud"), rule_key(iud4))
  expect_identical(nrow(iud4), 3L)
  expect_false(any(
    c("A3", "A4", "A5", "A7", "C2", "G1", "H1") %chin%
      c(five$includes1, five$includes2)
  ))
  expect_identical(
    five[variable %chin% copied, !"approach"],
    ev_pg[approach == "4" & variable %chin% copied, !"approach"]
  )
})

test_that("the approach 5 example products have their categories", {
  # from chunk approach-5-products
  expected <- c(
    Divigel = "A1", Progynon = "A2", Mirena = "E1", Jaydess = "E1",
    Provera = "C4", `Mini-Pe` = "I1", Activelle = "B2", Estalis = "B1",
    Utrogestan = "C1", Femoston = "B11", Femostonconti = "B4", Prolutex = "C2"
  )
  expect_identical(vapply(names(expected), ev_cat_of, ""), expected)
  expect_identical(nrow(ev_ptab[classification == "C2"]), 2L)
  expect_true(all(ev_ptab[classification == "C2", exclude_entire_person] == "TRUE"))
})

test_that("approach 6 rules: approach 1 with local treatment as a level", {
  # from chunk approach-6
  six <- ev_pg[approach == "6"]
  one <- ev_pg[approach == "1"]
  systemic <- ev_cat_order(c("A1", "A2", "A6", b_oral, b_patch))
  expect_identical(nrow(six), 19L)
  expect_identical(alone_in("6", "systemic_mht"), systemic)
  expect_identical(alone_in("6", "local_mht"), c("A3", "A4", "A5"))
  expect_identical(
    excludes_in("6", "local_mht"),
    paste(c(systemic, "F1"), collapse = " ")
  )
  expect_identical(alone_in("6", "tibolone"), "F1")
  expect_true(all(is.na(six$includes2)))
  expect_false("no_local_or_systemic_mht" %chin% six$variable)
  expect_identical(
    excludes_in("1", "local_or_none_mht"),
    paste(systemic, collapse = " ")
  )
  expect_identical(
    six[variable != "local_mht", !"approach"],
    one[variable != "local_or_none_mht", !"approach"]
  )
  expect_identical(
    six[variable == "local_mht", includes1],
    one[variable == "local_or_none_mht", includes1]
  )
})

test_that("the approach 6 reference level holds the approach 1 reference weeks", {
  # from chunk reference-levels
  expect_identical(
    ev_fixture$approach6 == "no_local_or_systemic_mht",
    ev_fixture$approach1 == ev_none & ev_fixture$approach6 != "local_mht"
  )
})

test_that("fixture persons 1 and 2 become a former user and excluded", {
  # from chunk former
  last_value <- function(id_, col) tail(ev_fixture[id == id_][[col]], 1L)
  for (col in c("rd_approach3_single_prev3y", "rd_approach4_single_prev3y")) {
    expect_identical(last_value(1L, col), "previous3y")
    expect_identical(last_value(2L, col), "exclude")
  }
})

test_that("a local episode in approach 6 matches an approach 1 episode", {
  # from chunk cutoff-local
  short <- ev_toy(ev_rx("Divigel", 5, 155), 200L)
  long <- ev_toy(ev_rx("Divigel", 5, 156), 200L)
  short_local <- ev_toy(ev_rx("Vagifem", 5, 155), 200L)
  long_local <- ev_toy(ev_rx("Vagifem", 5, 156), 200L)
  as6 <- function(x) sub("local_or_none_mht", "no_local_or_systemic_mht", x)
  expect_identical(
    sub("local_mht", "systemic_mht", short_local$rd_approach6_single_prev3y),
    as6(short$rd_approach1_single_prev3y)
  )
  expect_identical(
    sub("local_mht", "systemic_mht", long_local$rd_approach6_single_prev3y),
    as6(long$rd_approach1_single_prev3y)
  )
})

test_that("on the fixture the two former-use rules differ only by exclude", {
  # from chunk two-rules-fixture
  pairs <- data.table::CJ(
    approach = paste0("approach", c(1:6, "3b")),
    variant = c("single", "multiple"),
    sorted = FALSE
  )
  rule_diff <- data.table::rbindlist(Map(
    function(approach, variant) {
      col <- paste0("rd_", approach, "_", variant, c("_prev3y", "_prevany"))
      same <- ev_fixture[[col[1]]] == "previous3y" &
        ev_fixture[[col[2]]] == "previousany"
      x <- ev_fixture[
        ev_fixture[[col[1]]] != ev_fixture[[col[2]]] & !same,
        .(prev3y = get(col[1]), prevany = get(col[2]))
      ]
      return(x[, .(person_weeks = .N), by = .(prev3y, prevany)])
    },
    pairs$approach,
    pairs$variant
  ))
  multiple_any <- grep("_multiple_prevany$", ev_rd_any, value = TRUE)
  expect_gt(nrow(rule_diff), 0L)
  expect_true(all(rule_diff$prev3y == "exclude"))
  expect_true(all(rule_diff$prevany == "previousany"))
  expect_length(multiple_any, 7L)
  expect_false(any(unlist(ev_fixture[, ..multiple_any]) == "exclude"))
})

test_that("fixture person 6 restarts: single excludes, multiple re-enters", {
  # from chunk reinitiation
  p6 <- ev_fixture[id == 6L]
  single <- rle(p6$rd_approach3_single_prev3y)$values
  multiple <- rle(p6$rd_approach3_multiple_prev3y)$values
  expect_identical(tail(single, 2L), c("previous3y", "exclude"))
  expect_identical(
    tail(multiple, 3L),
    c("previous3y", "estrogen_only", "exclude")
  )
})

test_that("the route-switch cases give the stated Provera weeks and rd_ values", {
  # from chunk route-gap
  provera_weeks <- function(start_week, fddd) {
    which(ev_toy(ev_rx("Provera", start_week, fddd = fddd), 52L)$C4)
  }
  expect_identical(provera_weeks(1, 12), 1:12)
  expect_identical(provera_weeks(16, 16), 16:31)
  expect_identical(provera_weeks(29, 12), 29:40)
  route_gap <- ev_toy(
    rbind(
      ev_rx("Progynon", 1, 12),
      ev_rx("Provera", 1, fddd = 12),
      ev_rx("Divigel", 16, 25),
      ev_rx("Provera", 16, fddd = 16),
      ev_rx("Provera", 29, fddd = 12)
    ),
    52L
  )
  expect_identical(which(route_gap$A2), 1:12)
  expect_identical(which(route_gap$A1), 16:40)
  expect_identical(
    route_gap$rd_approach3_single_prev3y,
    ev_runs(c("estrogen_progesterone_synthetic", "exclude"), c(40L, 12L))
  )
  expect_identical(
    route_gap$rd_approach2_single_prev3y,
    ev_runs(c("peroral_estrogen", "exclude"), c(12L, 40L))
  )
  expect_identical(
    route_gap$rd_approach2_multiple_prev3y,
    ev_runs(
      c("peroral_estrogen", "exclude", "transdermal_estrogen", "exclude"),
      c(12L, 3L, 25L, 12L)
    )
  )
})

ev_long_switch <- function(gap) {
  restart <- 161L + gap
  return(ev_toy(
    rbind(
      ev_rx("Progynon", 1, 160),
      ev_rx("Provera", 1, fddd = 40),
      ev_rx("Provera", 41, fddd = 40),
      ev_rx("Provera", 81, fddd = 40),
      ev_rx("Provera", 121, fddd = 40),
      ev_rx("Divigel", restart, 24),
      ev_rx("Provera", restart, fddd = 24)
    ),
    220L
  ))
}

test_that("a route switch after a 160-week episode gives previous3y", {
  # from chunk route-gap-long
  oral4 <- "oral_estrogen_other_progestogen"
  td4 <- "transdermal_estrogen_other_progestogen"
  syn3 <- "estrogen_progesterone_synthetic"
  provera_weeks <- function(start_week, fddd) {
    which(ev_toy(ev_rx("Provera", start_week, fddd = fddd), 220L)$C4)
  }
  expect_identical(provera_weeks(1, 40), 1:40)
  expect_identical(provera_weeks(41, 40), 41:80)
  expect_identical(provera_weeks(81, 40), 81:120)
  expect_identical(provera_weeks(121, 40), 121:160)
  expect_identical(provera_weeks(164, 24), 164:187)
  long3 <- ev_long_switch(3L)
  expect_identical(which(long3$A2), 1:160)
  expect_identical(which(long3$A1), 164:187)
  expect_identical(which(long3$C4), c(1:160, 164:187))
  expect_identical(
    long3$approach4,
    ev_runs(c(oral4, ev_none, td4, ev_none), c(160L, 3L, 24L, 33L))
  )
  expect_identical(
    long3$approach2,
    ev_runs(
      c("peroral_estrogen", ev_none, "transdermal_estrogen", ev_none),
      c(160L, 3L, 24L, 33L)
    )
  )
  expect_identical(long3$approach3, ev_runs(c(syn3, ev_none), c(187L, 33L)))
  expect_identical(
    long3$rd_approach3_single_prev3y,
    ev_runs(c(syn3, "previous3y"), c(187L, 33L))
  )
  expect_identical(
    long3$rd_approach4_single_prev3y,
    ev_runs(c(oral4, "previous3y", "exclude"), c(160L, 3L, 57L))
  )
  expect_identical(
    long3$rd_approach2_single_prev3y,
    ev_runs(c("peroral_estrogen", "previous3y", "exclude"), c(160L, 3L, 57L))
  )
  expect_identical(
    long3$rd_approach4_multiple_prev3y,
    ev_runs(c(oral4, "previous3y", td4, "exclude"), c(160L, 3L, 24L, 33L))
  )
  expect_identical(
    long3$rd_approach2_multiple_prev3y,
    ev_runs(
      c("peroral_estrogen", "previous3y", "transdermal_estrogen", "exclude"),
      c(160L, 3L, 24L, 33L)
    )
  )
})

test_that("the old gap table: 4 and 5 weeks, within and across levels", {
  # from chunk gap-table
  oral4 <- "oral_estrogen_other_progestogen"
  td4 <- "transdermal_estrogen_other_progestogen"
  syn3 <- "estrogen_progesterone_synthetic"
  gap4 <- ev_toy(rbind(ev_rx("Divigel", 1, 10), ev_rx("Divigel", 15, 6)))
  gap5 <- ev_toy(rbind(ev_rx("Divigel", 1, 10), ev_rx("Divigel", 16, 5)))
  long3 <- ev_long_switch(3L)
  long5 <- ev_long_switch(5L)
  expect_true(all(gap4$approach1[11:14] == "systemic_mht"))
  expect_true(all(long3$approach3[161:163] == syn3))
  expect_true(all(long3$rd_approach4_multiple_prev3y[161:163] == "previous3y"))
  expect_identical(
    which(ev_toy(ev_rx("Provera", 166, fddd = 24), 220L)$C4),
    166:189
  )
  expect_true(all(gap5$rd_approach1_single_prev3y[11:15] == "exclude"))
  expect_identical(
    long5$approach3,
    ev_runs(c(syn3, ev_none, syn3, ev_none), c(160L, 5L, 24L, 31L))
  )
  expect_identical(
    long5$rd_approach3_multiple_prev3y,
    ev_runs(c(syn3, "previous3y", syn3, "exclude"), c(160L, 5L, 24L, 31L))
  )
  short5 <- ev_toy(
    rbind(
      ev_rx("Progynon", 1, 12),
      ev_rx("Provera", 1, fddd = 12),
      ev_rx("Divigel", 18, 12),
      ev_rx("Provera", 18, fddd = 12)
    ),
    52L
  )
  expect_identical(
    short5$rd_approach4_multiple_prev3y,
    ev_runs(c(oral4, "exclude", td4, "exclude"), c(12L, 5L, 12L, 23L))
  )
  expect_identical(
    long5$rd_approach4_multiple_prev3y,
    ev_runs(c(oral4, "previous3y", td4, "exclude"), c(160L, 5L, 24L, 31L))
  )
  overlap <- ev_toy(rbind(ev_rx("Progynon", 1, 30), ev_rx("Divigel", 11, 20)))
  expect_identical(
    overlap$rd_approach2_multiple_prev3y,
    ev_runs(
      c("peroral_estrogen", "transdermal_estrogen", "exclude"),
      c(10L, 20L, 10L)
    )
  )
})

ev_second_pass <- function(skel) {
  collapsed <- setdiff(
    unique(skel$rd_approach3b_single_prev3y),
    unique(skel$rd_approach3_single_prev3y)
  )
  x <- data.table::copy(skel)
  x[approach3 %like% "^estrogen_progesterone", approach3 := collapsed]
  create_exposure_variables_v20261113(x)
  pass3 <- grep("^rd_approach3_", c(ev_rd_cols, ev_rd_any), value = TRUE)
  stopifnot(length(pass3) == 4L)
  return(identical(
    x[, pass3, with = FALSE],
    data.table::setnames(
      skel[, sub("approach3_", "approach3b_", pass3), with = FALSE],
      pass3
    )
  ))
}

test_that("fixture person 16 has approach 3b joined levels", {
  # from chunk approach-3b
  p16 <- ev_fixture[id == 16L]
  joined <- sub(
    "^estrogen_progesterone_.*",
    "estrogen_progesterone",
    p16$rd_approach3_single_prev3y
  )
  expect_true(any(grepl("^estrogen_progesterone_", p16$rd_approach3_single_prev3y)))
  expect_identical(p16$rd_approach3b_single_prev3y, joined)
})

test_that("a second exposure pass on the joined levels gives the 3b columns", {
  # from chunk approach-3b-pass
  switcher <- ev_toy(rbind(
    ev_rx("Femoston", 1, 10),
    ev_rx("Cyclabil", 11, 10)
  ))
  expect_true(ev_second_pass(switcher))
  expect_true(ev_second_pass(ev_fixture))
})

test_that("fixture persons 8 and 18 are flagged in every week", {
  # from chunk flags
  flagged <- ev_fixture[ri_mht_excluded_product == TRUE, unique(id)]
  expect_identical(flagged, c(8L, 18L))
  expect_identical(nrow(ev_fixture[id %in% flagged]), 2L * 312L)
  expect_true(ev_fixture[id %in% flagged, all(ri_mht_excluded_product)])
  expect_true(ev_fixture[
    id %in% flagged,
    all(ri_mht_excluded_reason == "possible gender-affirming therapy")
  ])
  expect_true(ev_fixture[id == 8L, any(approach1 == "systemic_mht")])
  expect_true(all(
    unlist(ev_fixture[id == 18L, .(approach1, approach2, approach3, approach4, approach5)]) ==
      ev_none
  ))
  expect_true(all(ev_fixture[id == 18L, approach6] == "no_local_or_systemic_mht"))
})

test_that("the fixture without A7 rows has the same exposure columns", {
  # from chunk no-a7
  no_a7 <- data.table::copy(mht::fake_skeleton_mht)
  a7 <- ev_ptab[classification == "A7", produkt_clean]
  suppressWarnings(add_lmed_v20261218(
    no_a7,
    ev_lmed18[!ev_key_of(produkt) %chin% a7],
    ev_no_stays,
    pre2dup_categories = character(0),
    verbose = FALSE
  ))
  exposure <- grep("^(rd_)?approach[0-9]", names(ev_fixture), value = TRUE)
  expect_length(exposure, 34L)
  expect_identical(ev_fixture[, ..exposure], no_a7[, ..exposure])
})

test_that("add_lmed_v20261113() reads four sheets of two workbooks", {
  # from chunk sheets-read
  calls <- new.env()
  calls$seen <- character(0)
  suppressMessages(trace(
    "read_excel",
    where = asNamespace("readxl"),
    print = FALSE,
    tracer = bquote(assign(
      "seen",
      c(get("seen", envir = .(calls)), paste(basename(path), sheet)),
      envir = .(calls)
    ))
  ))
  skel <- ev_skeleton()
  add_lmed_v20261113(
    skel,
    ev_rx("Divigel", 1, 10)[, .(lopnr, produkt, edatum, fddd, lnmn)],
    verbose = FALSE
  )
  suppressMessages(untrace("read_excel", where = asNamespace("readxl")))
  expect_setequal(
    unique(calls$seen),
    c(
      "dataDictionary20261105.xlsx MHT_groups",
      "dataDictionary20261105.xlsx post_grouping",
      "product_table_20261105.xlsx G",
      "product_table_20261105.xlsx other"
    )
  )
})
