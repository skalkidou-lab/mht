# pre2dup_evidence_v20261204() returns five tables of duration evidence. Each
# test builds synthetic dispensings with a known answer. No row holds real
# person data. Vagifem, Vagirux and Vagidonna are category A3, Ovesterin A4,
# Provera C4 and Jadelle D3 in the 2026-11-05 product table.

# Dispensings with the ten lmed rawbatch columns. Each argument recycles.
disp <- function(
  lopnr,
  edatum,
  produkt = "Vagifem",
  atc = "G03CA03",
  fddd = 15,
  lnmn = "Vagifem 10 mikrogram",
  antal = 1,
  forpddd = 15,
  lform = "Vaginaltablett",
  startfp = 0L
) {
  return(data.table::data.table(
    lopnr = lopnr,
    edatum = as.Date(edatum),
    atc = atc,
    produkt = produkt,
    fddd = fddd,
    lnmn = lnmn,
    antal = antal,
    forpddd = forpddd,
    lform = lform,
    startfp = startfp
  ))
}

# A person who fills `n` times, `every` days apart, from `first`.
refills <- function(lopnr, n, every, first = "2015-01-05", ...) {
  return(disp(
    lopnr = lopnr,
    edatum = as.Date(first) + every * (seq_len(n) - 1L),
    ...
  ))
}

# Several persons, each filling as `refills()` does.
persons_filling <- function(ids, n, every, ...) {
  return(data.table::rbindlist(lapply(ids, function(id) {
    return(refills(id, n, every, ...))
  })))
}

no_stays <- function() {
  return(data.table::data.table(
    lopnr = integer(),
    indatum = as.Date(character()),
    utdatum = data.table::as.IDate(character())
  ))
}

provenance_value <- function(res, key) {
  return(res$provenance$value[res$provenance$key == key])
}

test_that("1: observed days per DDD is the refill gap over the dispensed fddd", {
  lmed <- persons_filling(1:10, n = 4L, every = 84L)
  res <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 10)

  expect_named(
    res,
    c("days_per_ddd", "false_stops", "packages", "groups", "provenance")
  )
  for (tbl in res) {
    expect_true(data.table::is.data.table(tbl))
  }
  expect_identical(
    names(res$days_per_ddd),
    c(
      "product_category",
      "atc",
      "form",
      "family",
      "persons",
      "refill_pairs",
      "observed_days_per_ddd",
      "dispensings_without_pre2dup",
      "days_per_ddd_without_pre2dup",
      "suppressed"
    )
  )
  row <- res$days_per_ddd
  expect_identical(nrow(row), 1L)
  expect_identical(row$family, "vagifem")
  expect_identical(row$persons, 10L)
  expect_identical(row$refill_pairs, 30L)
  expect_equal(row$observed_days_per_ddd, 5.6)
  # Vagifem has no codebook rule, so its duration is the dispensed fddd.
  expect_identical(row$dispensings_without_pre2dup, 40L)
  expect_equal(row$days_per_ddd_without_pre2dup, 1)
  expect_false(row$suppressed)
})

test_that("1b: a Latin-1 product name joins the family of its plain spelling", {
  lmed <- persons_filling(1:10, n = 4L, every = 84L)
  marked <- "Vagifem\xae"
  Encoding(marked) <- "latin1"
  lmed[lopnr <= 5L, produkt := marked]
  res <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 10)

  expect_identical(res$days_per_ddd$family, "vagifem")
  expect_identical(res$days_per_ddd$refill_pairs, 30L)
})

test_that("2: a stop is false when a dispensing follows within 90 days and no stay overlaps the gap", {
  # Episode 1 covers 2015-01-01 to 2015-01-30. The gap runs 60 days, from
  # 2015-01-31 to 2015-03-31, and the restart on 2015-04-01 is episode 2,
  # which ends 2015-04-30. The 2024-10-03 dispensing starts an episode that
  # ends 2024-11-01, after 2024-10-02, so it is no stop.
  lmed <- disp(
    lopnr = 1L,
    edatum = c("2015-01-01", "2015-04-01", "2024-10-03"),
    fddd = 30
  )
  base <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 1)$false_stops
  expect_identical(
    names(base),
    c(
      "product_category",
      "persons",
      "stops",
      "false_stops",
      "false_stop_rate",
      "suppressed"
    )
  )
  expect_identical(base$stops, 2L)
  expect_identical(base$false_stops, 1L)
  expect_equal(base$false_stop_rate, 0.5)

  # A stay whose last day is the first day of the gap overlaps it by one day.
  stay <- data.table::data.table(
    lopnr = 1L,
    indatum = as.Date("2015-01-20"),
    utdatum = data.table::as.IDate("2015-01-31")
  )
  with_stay <- pre2dup_evidence_v20261204(lmed, stay, min_cell = 1)$false_stops
  # Zero false stops is a count below min_cell = 1, so the table masks it and
  # the rate computed from it.
  expect_identical(with_stay$stops, 2L)
  expect_true(is.na(with_stay$false_stops))
  expect_true(is.na(with_stay$false_stop_rate))

  # A stay that ends the day before the gap does not overlap it.
  before <- data.table::copy(stay)[,
    utdatum := data.table::as.IDate("2015-01-30")
  ]
  res_before <- pre2dup_evidence_v20261204(lmed, before, min_cell = 1)
  expect_identical(res_before$false_stops$false_stops, 1L)

  # A stay with no discharge date lasts to the end of the gap.
  open <- data.table::copy(stay)[, utdatum := data.table::as.IDate(NA)]
  res_open <- pre2dup_evidence_v20261204(lmed, open, min_cell = 1)
  expect_true(is.na(res_open$false_stops$false_stops))
})

test_that("2c: an empty gap overlaps no stay, so the stop is false", {
  # The episode ends 2015-01-30. The duration code drops the fddd = 0
  # dispensing on 2015-01-31, but it is still the new dispensing, so the gap
  # is empty. The stay covers 2015-01-31 and must not count.
  lmed <- disp(
    lopnr = 1L,
    edatum = c("2015-01-01", "2015-01-31"),
    fddd = c(30, 0)
  )
  stay <- data.table::data.table(
    lopnr = 1L,
    indatum = as.Date("2015-01-25"),
    utdatum = data.table::as.IDate("2015-02-05")
  )
  res <- pre2dup_evidence_v20261204(lmed, stay, min_cell = 1)
  expect_identical(provenance_value(res, "n_dropped_no_duration"), "1")
  expect_identical(res$false_stops$stops, 1L)
  expect_identical(res$false_stops$false_stops, 1L)
  expect_equal(res$false_stops$false_stop_rate, 1)
})

test_that("2b: an episode ending 2024-10-02 is a stop and one ending 2024-11-01 is not", {
  last <- disp(lopnr = 1L, edatum = "2024-09-03", fddd = 30)
  res_last <- pre2dup_evidence_v20261204(last, no_stays(), min_cell = 1)
  expect_identical(res_last$false_stops$stops, 1L)

  late <- disp(lopnr = 1L, edatum = "2024-10-03", fddd = 30)
  res_late <- pre2dup_evidence_v20261204(late, no_stays(), min_cell = 1)
  expect_true(res_late$false_stops$suppressed)
  expect_true(is.na(res_late$false_stops$stops))
})

test_that("3: a family with fewer than min_cell persons is suppressed", {
  nine <- persons_filling(1:9, n = 2L, every = 84L)
  res9 <- pre2dup_evidence_v20261204(nine, no_stays(), min_cell = 10)
  row9 <- res9$days_per_ddd
  expect_true(row9$suppressed)
  expect_identical(row9$family, "vagifem")
  expect_true(is.na(row9$persons))
  expect_true(is.na(row9$refill_pairs))
  expect_true(is.na(row9$observed_days_per_ddd))
  expect_true(is.na(row9$dispensings_without_pre2dup))
  expect_true(is.na(row9$days_per_ddd_without_pre2dup))
  expect_true(res9$groups$suppressed)
  expect_true(is.na(res9$groups$families))

  ten <- persons_filling(1:10, n = 2L, every = 84L)
  row10 <- pre2dup_evidence_v20261204(
    ten,
    no_stays(),
    min_cell = 10
  )$days_per_ddd
  expect_false(row10$suppressed)
  expect_identical(row10$persons, 10L)
  expect_equal(row10$observed_days_per_ddd, 5.6)
})

test_that("4: a group is inconsistent when its largest family median exceeds 1.5 times the smallest", {
  fam <- function(ids, every, produkt) {
    return(persons_filling(
      ids,
      n = 3L,
      every = every,
      produkt = produkt,
      fddd = 10
    ))
  }
  # One person of Vagidonna: a suppressed family, which the group must not
  # list or count.
  lone <- fam(9L, 20L, "Vagidonna")

  wide <- rbind(fam(1:2, 20L, "Vagifem"), fam(3:4, 35L, "Vagirux"), lone)
  g <- pre2dup_evidence_v20261204(wide, no_stays(), min_cell = 2)$groups
  expect_identical(
    names(g),
    c(
      "product_category",
      "atc",
      "form",
      "persons",
      "refill_pairs",
      "families",
      "max_min_ratio",
      "inconsistent",
      "suppressed"
    )
  )
  expect_identical(g$families, "vagifem;vagirux")
  expect_identical(g$persons, 4L)
  expect_identical(g$refill_pairs, 8L)
  expect_equal(g$max_min_ratio, 1.75)
  expect_true(g$inconsistent)
  expect_false(g$suppressed)

  close <- rbind(fam(1:2, 20L, "Vagifem"), fam(3:4, 28L, "Vagirux"))
  g2 <- pre2dup_evidence_v20261204(close, no_stays(), min_cell = 2)$groups
  expect_equal(g2$max_min_ratio, 1.4)
  expect_false(g2$inconsistent)

  one <- rbind(fam(1:2, 20L, "Vagifem"), lone)
  g1 <- pre2dup_evidence_v20261204(one, no_stays(), min_cell = 2)$groups
  expect_identical(g1$families, "vagifem")
  expect_true(is.na(g1$max_min_ratio))
  expect_true(is.na(g1$inconsistent))
})

test_that("5: a return is dropped and counted, and an IUD with no fddd stays out of days_per_ddd", {
  vagifem <- disp(lopnr = 1L, edatum = c("2015-01-05", "2015-03-30"))
  ret <- disp(lopnr = 1L, edatum = "2015-02-01", antal = -1)
  jadelle <- disp(
    lopnr = 2L,
    edatum = "2015-01-05",
    produkt = "Jadelle",
    atc = "G03AC03",
    fddd = NA_real_,
    lnmn = "Jadelle 75 mg implantat",
    forpddd = NA_real_,
    lform = "Implantat"
  )
  lmed <- rbind(vagifem, ret, jadelle)
  res <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 1)

  expect_identical(provenance_value(res, "n_dropped_returns"), "1")
  expect_identical(provenance_value(res, "n_dispensings_in"), "4")
  expect_identical(res$days_per_ddd$refill_pairs, 1L)
  expect_equal(res$days_per_ddd$observed_days_per_ddd, 84 / 15)

  expect_false("D3" %in% res$days_per_ddd$product_category)
  expect_false("D3" %in% res$groups$product_category)
  d3 <- res$false_stops[product_category == "D3"]
  expect_identical(nrow(d3), 1L)
  expect_identical(d3$stops, 1L)
  pack <- res$packages[produkt == "Jadelle"]
  expect_identical(nrow(pack), 1L)
  expect_identical(pack$product_category, "D3")
  expect_identical(pack$dispensings, 1L)
})

test_that("6: the join ignores fddd, and two rows that share a key each get a duration", {
  # Provera has a minimum-dose rule: 40 days of supply over 4 per month gives
  # 10 months of 28 days, so the duration code changes fddd to 280.
  provera <- disp(
    lopnr = 1L,
    edatum = c("2015-01-05", "2015-03-30"),
    produkt = "Provera",
    atc = "G03DA02",
    fddd = 40,
    lnmn = "Provera 10 mg tablett",
    forpddd = 40,
    lform = "Tablett"
  )
  # Ovesterin cream and pessary on one date share lopnr, edatum, produkt and
  # lnmn. Each form fills again 84 days later.
  ovesterin <- disp(
    lopnr = 2L,
    edatum = c("2015-01-05", "2015-01-05", "2015-03-30", "2015-03-30"),
    produkt = "Ovesterin",
    atc = "G03CA04",
    fddd = 30,
    lnmn = c(
      "Ovesterin",
      "Ovesterin",
      "Ovesterin kram",
      "Ovesterin vagitorium"
    ),
    forpddd = c(75, 37.5, 75, 37.5),
    lform = c("Vaginalkräm", "Vagitorium", "Vaginalkräm", "Vagitorium")
  )
  res <- pre2dup_evidence_v20261204(rbind(provera, ovesterin), no_stays(), 1)

  pro <- res$days_per_ddd[family == "provera"]
  expect_identical(pro$dispensings_without_pre2dup, 2L)
  expect_equal(pro$days_per_ddd_without_pre2dup, 7)

  ove <- res$days_per_ddd[family == "ovesterin"]
  expect_identical(nrow(ove), 2L)
  expect_identical(ove$refill_pairs, c(1L, 1L))
  # Each of the two rows that share lopnr, edatum, produkt and lnmn gets its
  # own duration, so each form counts 2 dispensings.
  expect_identical(ove$dispensings_without_pre2dup, c(2L, 2L))
  expect_equal(ove$days_per_ddd_without_pre2dup, c(1, 1))
  expect_identical(provenance_value(res, "n_dropped_no_duration"), "0")
  shared <- res$packages[produkt == "Ovesterin" & lnmn == "Ovesterin"]
  expect_identical(shared$dispensings, c(1L, 1L))
})

test_that("7: a package with too few refill pairs keeps its row and drops its refill quantiles", {
  pairs <- persons_filling(1:3, n = 2L, every = 84L)
  singles <- persons_filling(4:9, n = 1L, every = 84L)
  lmed <- rbind(pairs, singles)
  res <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 5)
  p <- res$packages
  expect_identical(
    names(p),
    c(
      "atc",
      "produkt",
      "lnmn",
      "form",
      "pack_ddd",
      "product_category",
      "dispensings",
      "persons",
      "pack_ddd_match_share",
      "starter_pack_share",
      "refill_pairs",
      "refill_days_p10",
      "refill_days_p50",
      "refill_days_p90",
      "refill_suppressed",
      "suppressed"
    )
  )
  expect_identical(p$dispensings, 12L)
  expect_identical(p$persons, 9L)
  # 3 refill pairs is below min_cell = 5, so the count is masked.
  expect_true(is.na(p$refill_pairs))
  expect_true(p$refill_suppressed)
  expect_false(p$suppressed)
  expect_true(is.na(p$refill_days_p10))
  expect_true(is.na(p$refill_days_p50))
  expect_true(is.na(p$refill_days_p90))

  # One person with 6 refill pairs and 9 persons with one dispensing: the 6
  # pairs reach min_cell = 5, but they come from 1 person, so the quantiles
  # are suppressed and the count stays.
  one <- persons_filling(1L, n = 7L, every = 84L)
  rest <- persons_filling(2:10, n = 1L, every = 84L)
  p1 <- pre2dup_evidence_v20261204(rbind(one, rest), no_stays(), 5)$packages
  expect_false(p1$suppressed)
  expect_identical(p1$refill_pairs, 6L)
  expect_true(p1$refill_suppressed)
  expect_true(is.na(p1$refill_days_p50))
})

test_that("7b: refill quantiles divide the gap by the antal of the first dispensing", {
  lmed <- persons_filling(1:3, n = 2L, every = 84L)
  lmed[lopnr == 3L, antal := 2]
  p <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 3)$packages
  expect_false(p$refill_suppressed)
  expect_equal(p$refill_days_p10, 42 + 0.2 * 42)
  expect_equal(p$refill_days_p50, 84)
  expect_equal(p$refill_days_p90, 84)
})

test_that("8: pack_ddd_match_share counts a dispensing within 0.005 of forpddd", {
  lmed <- disp(
    lopnr = 1L,
    edatum = c("2015-01-05", "2015-03-30"),
    fddd = c(15, 15.01),
    startfp = c(1L, 0L)
  )
  p <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 1)$packages
  expect_identical(p$dispensings, 2L)
  expect_equal(p$pack_ddd_match_share, 0.5)
  expect_equal(p$starter_pack_share, 0.5)
})

test_that("9: a missing column stops with its name, and provenance holds no path", {
  lmed <- persons_filling(1:2, n = 2L, every = 84L)
  # The message of the error, so that each check below fails on its own
  # instead of stopping the test at the first mismatch.
  message_of <- function(expr) {
    return(tryCatch(
      {
        expr
        return("no error")
      },
      error = function(e) return(conditionMessage(e))
    ))
  }
  no_lform <- message_of(pre2dup_evidence_v20261204(
    lmed[, !"lform"],
    no_stays()
  ))
  expect_match(no_lform, "lform", fixed = TRUE)
  two <- message_of(
    pre2dup_evidence_v20261204(lmed[, !c("lform", "startfp")], no_stays())
  )
  expect_match(two, "lmed has no column lform, startfp", fixed = TRUE)
  no_utdatum <- message_of(
    pre2dup_evidence_v20261204(lmed, no_stays()[, !"utdatum"])
  )
  expect_match(no_utdatum, "utdatum", fixed = TRUE)
  res <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 1)
  needed <- c(
    "mht_version",
    "function",
    "min_cell",
    "n_dispensings_in",
    "n_dropped_returns",
    "n_dropped_no_duration",
    "n_persons_in",
    "date_min",
    "date_max"
  )
  expect_true(all(needed %in% res$provenance$key))
  expect_false("n_join_ambiguous" %in% res$provenance$key)
  expect_false(any(grepl("/", res$provenance$value, fixed = TRUE)))
  expect_identical(provenance_value(res, "date_min"), "2015-01-05")
  expect_identical(
    provenance_value(res, "mht_version"),
    as.character(utils::packageVersion("mht"))
  )
})

test_that("10: a package row with 3 refill pairs shows refill_pairs as NA", {
  pairs <- persons_filling(1:3, n = 2L, every = 84L)
  singles <- persons_filling(4:12, n = 1L, every = 84L)
  p <- pre2dup_evidence_v20261204(
    rbind(pairs, singles),
    no_stays(),
    min_cell = 10
  )$packages
  expect_false(p$suppressed)
  expect_identical(p$dispensings, 15L)
  expect_identical(p$persons, 12L)
  expect_true(is.na(p$refill_pairs))
  expect_true(p$refill_suppressed)
  expect_true(is.na(p$refill_days_p50))
})

test_that("11: 3 false stops of 20 stops show false_stops and false_stop_rate as NA", {
  # Persons 1 to 3 stop on 2015-01-30 and restart on 2015-04-01, within 90
  # days: one false stop each, and a second stop when episode 2 ends. Persons
  # 4 to 17 stop once and never restart. That gives 20 stops from 17 persons.
  restart <- data.table::rbindlist(lapply(1:3, function(id) {
    return(disp(lopnr = id, edatum = c("2015-01-01", "2015-04-01"), fddd = 30))
  }))
  once <- disp(lopnr = 4:17, edatum = "2015-01-01", fddd = 30)
  f <- pre2dup_evidence_v20261204(
    rbind(restart, once),
    no_stays(),
    min_cell = 10
  )$false_stops
  expect_false(f$suppressed)
  expect_identical(f$persons, 17L)
  expect_identical(f$stops, 20L)
  expect_true(is.na(f$false_stops))
  expect_true(is.na(f$false_stop_rate))

  # The same data with min_cell = 3 shows the 3 false stops.
  f3 <- pre2dup_evidence_v20261204(
    rbind(restart, once),
    no_stays(),
    min_cell = 3
  )$false_stops
  expect_identical(f3$false_stops, 3L)
  expect_equal(f3$false_stop_rate, 0.15)
})

test_that("12: a row whose atc is not MHT is dropped and counted", {
  # Person 1 fills Vagifem (G03CA03) 84 days apart. Between the two fills,
  # person 1 has a Vagifem row with the atc N05BA04. The product table
  # classifies Vagifem as MHT, so only the atc filter keeps that row out. If
  # it entered, it would split the 84 days into two pairs of 42 days. Person 2
  # has one N05BA04 row and one Mirena row, whose atc G02BA03 is MHT.
  vagifem <- disp(lopnr = 1L, edatum = c("2015-01-05", "2015-03-30"))
  wrong_atc <- disp(lopnr = 1L, edatum = "2015-02-16", atc = "N05BA04")
  other <- disp(
    lopnr = 2L,
    edatum = "2015-01-05",
    produkt = "Oxascand",
    atc = "N05BA04",
    lnmn = "Oxascand 10 mg tablett",
    lform = "Tablett"
  )
  mirena <- disp(
    lopnr = 2L,
    edatum = "2015-02-02",
    produkt = "Mirena",
    atc = "G02BA03",
    fddd = NA_real_,
    lnmn = "Mirena 20 mikrogram/24 timmar",
    forpddd = NA_real_,
    lform = "Intrauterint inlägg"
  )
  res <- pre2dup_evidence_v20261204(
    rbind(vagifem, wrong_atc, other, mirena),
    no_stays(),
    1
  )

  vag <- res$days_per_ddd[family == "vagifem"]
  expect_identical(nrow(vag), 1L)
  expect_identical(vag$atc, "G03CA03")
  expect_identical(vag$refill_pairs, 1L)
  expect_equal(vag$observed_days_per_ddd, 84 / 15)
  vag_pack <- res$packages[produkt == "Vagifem"]
  expect_identical(nrow(vag_pack), 1L)
  expect_identical(vag_pack$dispensings, 2L)
  expect_identical(provenance_value(res, "n_dropped_not_mht_atc"), "2")
  expect_identical(provenance_value(res, "n_dispensings_used"), "3")
  expect_false("N05BA04" %in% res$days_per_ddd$atc)
  expect_false("N05BA04" %in% res$packages$atc)
  expect_false("N05BA04" %in% res$groups$atc)
  expect_false("Oxascand" %in% res$packages$produkt)
  expect_true("Mirena" %in% res$packages$produkt)
})

test_that("13: a gap of 28 days is bridged and a gap of 29 days is a stop", {
  # The first supply covers 2015-01-01 to 2015-01-30. A refill on 2015-02-28
  # leaves the 28 days 2015-01-31 to 2015-02-27 uncovered. A refill on
  # 2015-03-01 leaves 29 days.
  bridged <- disp(lopnr = 1L, edatum = c("2015-01-01", "2015-02-28"), fddd = 30)
  f28 <- pre2dup_evidence_v20261204(
    bridged,
    no_stays(),
    min_cell = 1
  )$false_stops
  expect_identical(f28$stops, 1L)

  split <- disp(lopnr = 1L, edatum = c("2015-01-01", "2015-03-01"), fddd = 30)
  f29 <- pre2dup_evidence_v20261204(split, no_stays(), min_cell = 1)$false_stops
  expect_identical(f29$stops, 2L)
  expect_identical(f29$false_stops, 1L)
})

test_that("14: an E1 row is in false_stops and packages, not in days_per_ddd or groups", {
  # Mirena is E1 with the fixed 1680-day duration. Two fills 84 days apart
  # with a dispensed fddd would make a refill pair if E1 were not excluded.
  mirena <- disp(
    lopnr = 1L,
    edatum = c("2015-01-05", "2015-03-30"),
    produkt = "Mirena",
    atc = "G02BA03",
    fddd = 15,
    lnmn = "Mirena 20 mikrogram/24 timmar",
    forpddd = 15,
    lform = "Intrauterint inlägg"
  )
  res <- pre2dup_evidence_v20261204(mirena, no_stays(), min_cell = 1)

  expect_false("E1" %in% res$days_per_ddd$product_category)
  expect_false("E1" %in% res$groups$product_category)
  e1 <- res$false_stops[product_category == "E1"]
  expect_identical(nrow(e1), 1L)
  expect_identical(e1$stops, 1L)
  pack <- res$packages[produkt == "Mirena"]
  expect_identical(pack$product_category, "E1")
  expect_identical(pack$dispensings, 2L)
})

test_that("15: pre2dup_evidence_v20261204 is exported", {
  expect_true("pre2dup_evidence_v20261204" %in% getNamespaceExports("mht"))
})

test_that("16: lmed_durations_v20261105() computes each row from that row alone", {
  # pre2dup_evidence_v20261204() passes a row number in place of lopnr. That
  # is exact only while the duration code reads no other row of a person.
  tab <- lmed_read_product_table_v20261105()
  x <- data.table::data.table(
    lopnr = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L, 3L, 3L, 4L),
    produkt = c(
      "Vagifem",
      "Vagifem",
      "Provera",
      "Provera",
      "Utrogestan",
      "Utrogestan",
      "Jadelle",
      "Mirena",
      "Ovesterin",
      "Ovesterin",
      "Provera",
      "Vagifem"
    ),
    edatum = as.Date("2015-01-05") + c(0, 0, 10, 40, 0, 30, 60, 0, 5, 5, 70, 0),
    fddd = c(15, 15, 40, 8, 30, 90, NA, NA, 30, 0, 12, 15),
    lnmn = c(
      "V",
      "V",
      "Provera 10 mg",
      "Provera 10 mg",
      "Utrogestan 100 mg",
      "Utrogestan 200 mg",
      "J",
      "M",
      "O",
      "O",
      "Provera 10 mg",
      "V"
    )
  )
  real <- suppressWarnings(lmed_durations_v20261105(x, tab, verbose = FALSE))
  by_row <- data.table::copy(x)[, lopnr := seq_len(nrow(x))]
  ided <- suppressWarnings(lmed_durations_v20261105(
    by_row,
    tab,
    verbose = FALSE
  ))
  expect_identical(nrow(ided), nrow(real))
  expect_identical(x$lopnr[ided$lopnr], real$lopnr)
  cols <- setdiff(names(real), "lopnr")
  expect_equal(ided[, cols, with = FALSE], real[, cols, with = FALSE])
})

test_that("17: a family pair with a different forpddd or lnmn is no package refill pair", {
  # Each person fills Vagifem twice, 84 days apart, in one form. The two fills
  # differ in forpddd (person 1) or in lnmn (person 2). Each is a family
  # refill pair, but no package refill pair.
  by_pack <- disp(
    lopnr = 1L,
    edatum = c("2015-01-05", "2015-03-30"),
    forpddd = c(15, 30)
  )
  by_lnmn <- disp(
    lopnr = 2L,
    edatum = c("2015-01-05", "2015-03-30"),
    lnmn = c("Vagifem 10 mikrogram", "Vagifem 25 mikrogram")
  )
  res <- pre2dup_evidence_v20261204(rbind(by_pack, by_lnmn), no_stays(), 1)

  expect_identical(res$days_per_ddd$refill_pairs, 2L)
  p <- res$packages
  expect_identical(nrow(p), 3L)
  # Every package has 0 package refill pairs, below min_cell = 1, so each
  # count is masked.
  expect_true(all(is.na(p$refill_pairs)))
  expect_true(all(p$refill_suppressed))
})

test_that("18: Latin-1 text gives no duplicate key and exact person counts", {
  # Two forms marked latin1, each with refill pairs from several persons.
  cream <- persons_filling(1:4, n = 3L, every = 84L)
  cream[, lform := iconv("Vaginalkr\u00e4m", "UTF-8", "latin1")]
  pessary <- persons_filling(3:7, n = 2L, every = 84L, forpddd = 30)
  pessary[,
    lform := iconv("Vaginalkr\u00e4m, f\u00f6rpackning", "UTF-8", "latin1")
  ]
  lmed <- rbind(cream, pessary)
  res <- pre2dup_evidence_v20261204(lmed, no_stays(), min_cell = 1)

  group <- c("product_category", "atc", "form")
  table_keys <- list(
    days_per_ddd = c(group, "family"),
    false_stops = "product_category",
    packages = c("atc", "produkt", "lnmn", "form", "pack_ddd"),
    groups = group,
    provenance = "key"
  )
  for (tbl in names(table_keys)) {
    expect_identical(anyDuplicated(res[[tbl]], by = table_keys[[tbl]]), 0L)
  }
  expect_null(data.table::key(res$days_per_ddd))
  expect_identical(nrow(res$groups), 2L)
  persons <- c(
    cream = length(unique(cream$lopnr)),
    pessary = length(unique(pessary$lopnr))
  )
  forms <- enc2utf8(res$groups$form)
  expect_identical(
    res$groups$persons[forms == enc2utf8(cream$lform[1L])],
    persons[["cream"]]
  )
  expect_identical(
    res$groups$persons[forms == enc2utf8(pessary$lform[1L])],
    persons[["pessary"]]
  )
})
