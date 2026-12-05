# ========================================= duration evidence, 2026-12-04 ====
#
# One exported function returns five tables of evidence about the durations
# that LMED records for MHT dispensings. The tables show how many days a woman
# waits between refills per dispensed DDD, how often the duration code of
# `lmed_durations_v20261105()` gives a false stop, and which packages share
# one pack DDD. Every table suppresses its small cells before it leaves the
# function. The function writes nothing and reads no file except the product
# table and the dictionary of the 2026-11-05 codebook.

# The last episode end that can be a stop. The 90-day window after it ends on
# 2024-12-31, the last day of the register extract.
pre2dup_last_stop_v20261204 <- as.Date("2024-10-02")

# The two categories with a fixed 1680-day duration. They carry no dispensed
# quantity, so they enter no per-DDD statistic.
pre2dup_iud_categories_v20261204 <- c("D3", "E1")

#' Evidence on LMED durations for MHT, without PRE2DUP, 2026-12-04
#'
#' @description
#' Takes MHT dispensings and hospital stays and returns five tables of evidence
#' about dispensed durations. Each table suppresses every cell with fewer than
#' `min_cell` persons or observations.
#'
#' @details
#' The function drops returns first. A return is a row with `antal < 0` or
#' `fddd < 0`. It then keeps an MHT dispensing, a row whose `atc` starts `G03`
#' or equals `G02BA03`. It classifies `produkt` with the 2026-11-05 product
#' table, and drops a product that the table classifies `notmht`. A row with
#' `fddd` missing or 0 stays, and it enters no per-DDD statistic.
#'
#' The function uses these definitions:
#' \itemize{
#'   \item A product family is `produkt` in lower case with every non-letter
#'     removed. `Vagifem` and `Vagifem` with a registered-trademark sign are the
#'     one family `vagifem`.
#'   \item A refill pair is two dispensings of the same person, family and
#'     `lform`. They are consecutive in date among the dispensings of that
#'     person, family and form, 7 to 365 days apart, and both have `fddd > 0`.
#'     A same-day pair is 0 days apart, so it is no pair.
#'   \item The observed days per DDD of a refill pair is the days between the
#'     two dates divided by the dispensed `fddd` of the first. The table gives
#'     the median over pairs.
#'   \item The days per DDD without PRE2DUP of a dispensing is the
#'     `duration_days` of `lmed_durations_v20261105()` divided by the dispensed
#'     `fddd`. The table gives the median over dispensings with `fddd > 0`.
#'     Every such dispensing gets its own duration. The function passes a
#'     unique row number in place of `lopnr` and joins the output back on that
#'     number. This is exact because `lmed_durations_v20261105()` computes each
#'     row from that row alone: no rule reads another row of the person.
#'   \item An episode is the union of the intervals of
#'     `lmed_durations_v20261105()` per person and product category. A gap of
#'     28 days or less is bridged.
#'   \item A stop is the end of an episode on or before 2024-10-02. An episode
#'     that ends later is censored.
#'   \item A false stop is a stop with a new dispensing of the same product
#'     category within 90 days after the episode end. Also, no hospital stay
#'     overlaps the gap. The gap runs from the day after the episode end to the
#'     day before that dispensing. A stay overlaps the gap when
#'     `indatum <= gap end` and `utdatum >= gap start`. A stay with no
#'     `utdatum` lasts to the gap end, and a stay with no `indatum` overlaps
#'     nothing. An empty gap, where the new dispensing is on the day after
#'     the episode end, overlaps no stay. The new dispensing is any dispensing of the input of that
#'     category, also one that `lmed_durations_v20261105()` drops.
#'   \item A dispensing matches its pack DDD when
#'     `abs(fddd / antal - forpddd) < 0.005`. A dispensing with a missing
#'     `fddd`, `antal` or `forpddd` does not match.
#'   \item A dispensing is a starter pack when `startfp` is `1` or `"J"`. A
#'     missing `startfp` is no starter pack.
#' }
#'
#' Each table has one row per key, and a row with too few cells has
#' `suppressed = TRUE`. A suppressed row keeps its keys and carries `NA` in
#' every count and statistic.
#' \itemize{
#'   \item `days_per_ddd` has one row per `product_category`, `atc`, `form`
#'     and `family`. It omits categories `D3` and `E1`. A row needs `persons`
#'     and `refill_pairs` of at least `min_cell`. Its
#'     `days_per_ddd_without_pre2dup` also needs `min_cell` dispensings and
#'     `min_cell` persons with such a dispensing, or it is `NA`. A row takes
#'     the `atc` of the first dispensing of each pair.
#'   \item `false_stops` has one row per `product_category`. A row needs
#'     `persons` and `stops` of at least `min_cell`. `persons` counts the
#'     persons with a stop.
#'   \item `packages` has one row per `atc`, `produkt`, `lnmn`, `form` and
#'     `pack_ddd`, which is `forpddd`. A row needs `persons` and
#'     `dispensings` of at least `min_cell`. A package refill pair is a refill
#'     pair with the same `atc`, `lnmn` and `forpddd`, and `antal > 0` on the
#'     first dispensing. It belongs to the package of the first dispensing.
#'     `refill_days_p10`, `refill_days_p50` and `refill_days_p90` are type 7
#'     quantiles of the days between the two dates divided by the `antal` of
#'     the first. They need `min_cell` package refill pairs and `min_cell`
#'     persons with such a pair, or they are `NA` and
#'     `refill_suppressed = TRUE`.
#'   \item `groups` has one row per `product_category`, `atc` and `form` of
#'     `days_per_ddd`. It lists only the unsuppressed families of the group,
#'     and its `persons` and `refill_pairs` count only those families. A group
#'     with two or more such families is `inconsistent` when the largest median
#'     observed days per DDD is more than 1.5 times the smallest. The flag is a
#'     screen and does not prove that a group is homogeneous. A group with no
#'     unsuppressed family is suppressed.
#'   \item `provenance` has one row per count of the run. No value holds a
#'     file path.
#' }
#'
#' No table releases a count below `min_cell`, also in a row that is not
#' suppressed. Every count below `min_cell` is `NA`, and so is every statistic
#' computed from it. The count columns are `persons`, `refill_pairs`,
#' `dispensings`, `dispensings_without_pre2dup`, `stops` and `false_stops`.
#' With `min_cell` 10, a category with 3 false stops of 20 stops shows `stops`
#' 20, and `false_stops` and `false_stop_rate` as `NA`. A count
#' of 0 is below `min_cell`, so it is `NA` too. A package with a masked
#' `refill_pairs` has `refill_suppressed = TRUE`.
#'
#' The function suppresses the warning of `lmed_durations_v20261105()` about
#' dropped rows. `provenance` counts those rows as `n_dropped_no_duration`.
#'
#' @param lmed A data frame of dispensings with the columns `lopnr`, `edatum`,
#'   `atc`, `produkt`, `fddd`, `lnmn`, `antal`, `forpddd`, `lform` and
#'   `startfp`. `edatum` is a `Date` or an `IDate`. The function does not
#'   change `lmed`.
#' @param hosp A data frame of inpatient stays with the columns `lopnr`,
#'   `indatum` and `utdatum`, each date a `Date` or an `IDate`.
#' @param min_cell The smallest count of persons or observations that a
#'   released statistic needs. One positive number.
#' @return A named list of five `data.table`s: `days_per_ddd`, `false_stops`,
#'   `packages`, `groups` and `provenance`.
#' @examples
#' \dontrun{
#' evidence <- pre2dup_evidence_v20261204(lmed, hosp, min_cell = 10)
#' evidence$days_per_ddd
#' }
#' @export
pre2dup_evidence_v20261204 <- function(lmed, hosp, min_cell = 10) {
  pre2dup_check_input_v20261204(lmed, hosp, min_cell)

  tab <- lmed_read_product_table_v20261105()
  prep <- pre2dup_prepare_v20261204(lmed, tab)
  x <- prep$x

  out <- pre2dup_durations_v20261204(x, tab)
  join <- pre2dup_join_durations_v20261204(x, out)

  pairs <- pre2dup_refill_pairs_v20261204(x)
  days_per_ddd <- pre2dup_days_per_ddd_v20261204(x, pairs, min_cell)
  stays <- pre2dup_stays_v20261204(hosp)
  false_stops <- pre2dup_false_stops_v20261204(out, x, stays, min_cell)
  packages <- pre2dup_packages_v20261204(x, pairs, min_cell)
  groups <- pre2dup_groups_v20261204(days_per_ddd, pairs, min_cell)

  counts <- c(
    prep$counts,
    n_dropped_no_duration = join$n_dropped_no_duration,
    n_hosp_stays_in = nrow(hosp)
  )
  provenance <- pre2dup_provenance_v20261204(counts, prep$dates, min_cell)

  return(list(
    days_per_ddd = days_per_ddd,
    false_stops = false_stops,
    packages = packages,
    groups = groups,
    provenance = provenance
  ))
}

#' Stop unless the inputs carry every column and `min_cell` is valid
#' @noRd
pre2dup_check_input_v20261204 <- function(lmed, hosp, min_cell) {
  need <- list(
    lmed = c(
      "lopnr",
      "edatum",
      "atc",
      "produkt",
      "fddd",
      "lnmn",
      "antal",
      "forpddd",
      "lform",
      "startfp"
    ),
    hosp = c("lopnr", "indatum", "utdatum")
  )
  given <- list(lmed = lmed, hosp = hosp)
  for (what in names(need)) {
    if (!is.data.frame(given[[what]])) {
      stop(what, " must be a data frame", call. = FALSE)
    }
    missing <- setdiff(need[[what]], names(given[[what]]))
    if (length(missing) > 0L) {
      stop(
        what,
        " has no column ",
        paste(missing, collapse = ", "),
        call. = FALSE
      )
    }
  }
  ok <- is.numeric(min_cell) &&
    length(min_cell) == 1L &&
    !is.na(min_cell) &&
    min_cell > 0
  if (!ok) {
    stop("min_cell must be one positive number", call. = FALSE)
  }
  return(invisible(TRUE))
}

#' The product family: lower case, every non-letter removed
#' @noRd
pre2dup_family_v20261204 <- function(produkt) {
  return(gsub("\\P{L}", "", tolower(enc2utf8(produkt)), perl = TRUE))
}

#' Copy the read columns, drop returns and non-MHT rows, and classify
#'
#' @return A list: `x`, the dispensings used, `counts` and `dates`.
#' @noRd
pre2dup_prepare_v20261204 <- function(lmed, tab) {
  lopnr <- edatum <- atc <- produkt <- fddd <- lnmn <- antal <- NULL
  forpddd <- lform <- startfp <- product_category <- row_id <- family <- NULL

  x <- data.table::data.table(
    lopnr = lmed$lopnr,
    edatum = as.Date(lmed$edatum),
    atc = as.character(lmed$atc),
    produkt = as.character(lmed$produkt),
    fddd = as.numeric(lmed$fddd),
    lnmn = as.character(lmed$lnmn),
    antal = as.numeric(lmed$antal),
    forpddd = as.numeric(lmed$forpddd),
    form = as.character(lmed$lform),
    starter = as.character(lmed$startfp) %chin% c("1", "J")
  )
  x[, row_id := .I]
  n_in <- nrow(x)
  counts <- c(
    n_dispensings_in = n_in,
    n_persons_in = data.table::uniqueN(x$lopnr)
  )
  dates <- c(
    date_min = format(min(x$edatum, na.rm = TRUE)),
    date_max = format(max(x$edatum, na.rm = TRUE))
  )

  is_return <- data.table::fcoalesce(x$antal < 0, FALSE) |
    data.table::fcoalesce(x$fddd < 0, FALSE)
  x <- x[!is_return]
  is_mht <- data.table::fcoalesce(
    startsWith(x$atc, "G03") | x$atc == "G02BA03",
    FALSE
  )
  n_not_mht <- sum(!is_mht)
  x <- x[is_mht]
  lmed_categorize_product_names_v20260922(x, tab)
  n_notmht <- sum(is.na(x$product_category))
  x <- x[!is.na(product_category)]
  x[, family := pre2dup_family_v20261204(produkt)]

  counts <- c(
    counts,
    n_dropped_returns = sum(is_return),
    n_dropped_not_mht_atc = n_not_mht,
    n_dropped_notmht_product = n_notmht,
    n_dispensings_used = nrow(x)
  )
  return(list(x = x, counts = counts, dates = dates))
}

#' Run `lmed_durations_v20261105()` on the dispensings used
#'
#' Its warning about dropped rows is muffled, because `provenance` counts them.
#' @noRd
pre2dup_durations_v20261204 <- function(x, tab) {
  lopnr <- NULL

  muffle <- function(w) {
    if (grepl("classified prescriptions dropped", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
    return(invisible(NULL))
  }
  # The row number goes in as `lopnr`, so each output row names its input
  # row. The duration of a row depends on that row alone, so the person
  # identifier changes no duration.
  read <- data.table::data.table(
    lopnr = x$row_id,
    produkt = x$produkt,
    edatum = x$edatum,
    fddd = x$fddd,
    lnmn = x$lnmn
  )
  out <- withCallingHandlers(
    lmed_durations_v20261105(read, tab, verbose = FALSE),
    warning = muffle
  )
  data.table::setnames(out, "lopnr", "row_id")
  out[, lopnr := x$lopnr[match(out$row_id, x$row_id)]]
  return(out)
}

#' Join `duration_days` back on the row number, by reference
#'
#' @return A list with the count for `provenance`.
#' @noRd
pre2dup_join_durations_v20261204 <- function(x, out) {
  duration_days <- i.duration_days <- NULL

  x[, duration_days := NA_real_]
  x[out, on = "row_id", duration_days := as.numeric(i.duration_days)]
  return(list(n_dropped_no_duration = sum(is.na(x$duration_days))))
}

#' TRUE where `a` equals `b`, or where both are missing
#' @noRd
pre2dup_same_v20261204 <- function(a, b) {
  return(data.table::fcoalesce(a == b, is.na(a) & is.na(b)))
}

#' Every refill pair, one row per pair, carrying the first dispensing
#'
#' `days` is the days from the first to the second dispensing. `same_pack` is
#' TRUE where the two share `atc`, `lnmn` and `forpddd`.
#' @noRd
pre2dup_refill_pairs_v20261204 <- function(x) {
  lopnr <- family <- form <- edatum <- row_id <- days <- fddd <- NULL
  next_date <- next_fddd <- next_atc <- next_lnmn <- next_forpddd <- NULL
  atc <- lnmn <- forpddd <- same_pack <- NULL

  y <- data.table::copy(x)
  data.table::setorder(y, lopnr, family, form, edatum, row_id)
  by <- c("lopnr", "family", "form")
  y[, next_date := data.table::shift(edatum, type = "lead"), by = by]
  y[, next_fddd := data.table::shift(fddd, type = "lead"), by = by]
  y[, next_atc := data.table::shift(atc, type = "lead"), by = by]
  y[, next_lnmn := data.table::shift(lnmn, type = "lead"), by = by]
  y[, next_forpddd := data.table::shift(forpddd, type = "lead"), by = by]
  y[, days := as.numeric(next_date - edatum)]

  is_pair <- data.table::fcoalesce(
    y$days >= 7 & y$days <= 365 & y$fddd > 0 & y$next_fddd > 0,
    FALSE
  )
  pairs <- y[is_pair]
  pairs[,
    same_pack := pre2dup_same_v20261204(atc, next_atc) &
      pre2dup_same_v20261204(lnmn, next_lnmn) &
      pre2dup_same_v20261204(forpddd, next_forpddd)
  ]
  return(pairs[])
}

#' Set every count and statistic of a suppressed row to NA, by reference
#' @noRd
pre2dup_blank_v20261204 <- function(d, cols) {
  for (col in cols) {
    data.table::set(d, which(d$suppressed), col, d[[col]][NA_integer_])
  }
  return(invisible(d))
}

#' Mask every count below `min_cell`, by reference
#'
#' A count in `counts` below `min_cell` becomes NA. Each statistic in `stats`
#' becomes NA where any count in `counts` is NA, because it is computed from
#' that count.
#' @noRd
pre2dup_mask_v20261204 <- function(d, counts, min_cell, stats = character()) {
  for (col in counts) {
    data.table::set(d, which(d[[col]] < min_cell), col, d[[col]][NA_integer_])
  }
  masked <- Reduce(`|`, lapply(counts, function(col) return(is.na(d[[col]]))))
  for (col in stats) {
    data.table::set(d, which(masked), col, d[[col]][NA_integer_])
  }
  return(invisible(d))
}

#' The `days_per_ddd` table
#' @noRd
pre2dup_days_per_ddd_v20261204 <- function(x, pairs, min_cell) {
  product_category <- lopnr <- days <- fddd <- duration_days <- NULL
  persons <- refill_pairs <- observed_days_per_ddd <- NULL
  dispensings_without_pre2dup <- days_per_ddd_without_pre2dup <- NULL
  persons_without <- suppressed <- NULL

  iud <- pre2dup_iud_categories_v20261204
  keys <- c("product_category", "atc", "form", "family")
  rows <- unique(x[!product_category %chin% iud, keys, with = FALSE])

  observed <- pairs[
    !product_category %chin% iud,
    list(
      persons = data.table::uniqueN(lopnr),
      refill_pairs = .N,
      observed_days_per_ddd = stats::median(days / fddd)
    ),
    by = keys
  ]
  without <- x[
    !product_category %chin% iud &
      !is.na(duration_days) &
      data.table::fcoalesce(fddd > 0, FALSE),
    list(
      dispensings_without_pre2dup = .N,
      persons_without = data.table::uniqueN(lopnr),
      days_per_ddd_without_pre2dup = stats::median(duration_days / fddd)
    ),
    by = keys
  ]
  d <- merge(rows, observed, by = keys, all.x = TRUE)
  d <- merge(d, without, by = keys, all.x = TRUE)
  for (col in c("persons", "refill_pairs", "dispensings_without_pre2dup")) {
    data.table::set(d, which(is.na(d[[col]])), col, 0L)
  }
  d[, persons_without := data.table::fcoalesce(persons_without, 0L)]

  d[
    dispensings_without_pre2dup < min_cell | persons_without < min_cell,
    days_per_ddd_without_pre2dup := NA_real_
  ]
  d[, suppressed := persons < min_cell | refill_pairs < min_cell]
  pre2dup_blank_v20261204(
    d,
    c(
      "persons",
      "refill_pairs",
      "observed_days_per_ddd",
      "dispensings_without_pre2dup",
      "days_per_ddd_without_pre2dup"
    )
  )
  pre2dup_mask_v20261204(
    d,
    c("persons", "refill_pairs"),
    min_cell,
    "observed_days_per_ddd"
  )
  pre2dup_mask_v20261204(
    d,
    "dispensings_without_pre2dup",
    min_cell,
    "days_per_ddd_without_pre2dup"
  )
  d[, persons_without := NULL]
  data.table::setcolorder(d, c(keys, "persons", "refill_pairs"))
  data.table::setorderv(d, keys)
  # The merges above key `d`. Grouping on a merge()-keyed table with
  # latin1-marked text can split a group (data.table 1.18.4, observed), so
  # the table leaves without a key and `medians` in the groups step groups an
  # unkeyed table.
  data.table::setkey(d, NULL)
  return(d[])
}

#' Hospital stays as Date intervals, one row per stay with an admission date
#' @noRd
pre2dup_stays_v20261204 <- function(hosp) {
  indatum <- NULL
  stays <- data.table::data.table(
    lopnr = hosp$lopnr,
    indatum = as.Date(hosp$indatum),
    utdatum = as.Date(hosp$utdatum)
  )
  return(stays[!is.na(indatum)])
}

#' Episodes per person and product category, gaps of 28 days or less bridged
#' @noRd
pre2dup_episodes_v20261204 <- function(out) {
  lopnr <- product_category <- start <- stop <- reach <- prev_reach <- NULL
  new_episode <- episode <- NULL

  e <- data.table::data.table(
    lopnr = out$lopnr,
    product_category = out$product_category,
    start = as.integer(out$start_date),
    stop = as.integer(out$stop_date)
  )
  data.table::setorder(e, lopnr, product_category, start, stop)
  by <- c("lopnr", "product_category")
  e[, reach := cummax(stop), by = by]
  e[, prev_reach := data.table::shift(reach), by = by]
  # The gap is the days that no interval covers: start - prev_reach - 1.
  e[, new_episode := is.na(prev_reach) | start - prev_reach - 1L > 28L]
  e[, episode := cumsum(new_episode), by = by]
  episodes <- e[,
    list(end = max(stop)),
    by = c(by, "episode")
  ]
  return(episodes[])
}

#' Every stop, with its next dispensing and whether a stay overlaps the gap
#' @noRd
pre2dup_stops_v20261204 <- function(out, x, stays) {
  end <- look <- next_date <- edatum <- stop_id <- gap_start <- NULL
  gap_end <- indatum <- utdatum <- within <- overlap <- false_stop <- NULL
  lopnr <- product_category <- x.next_date <- NULL

  episodes <- pre2dup_episodes_v20261204(out)
  stops <- episodes[end <= as.integer(pre2dup_last_stop_v20261204)]
  stops[, stop_id := .I]
  stops[, look := end + 1L]

  disp <- x[, list(lopnr, product_category, look = as.integer(edatum))]
  disp[, next_date := look]
  data.table::setkeyv(disp, c("lopnr", "product_category", "look"))
  stops[,
    next_date := disp[
      stops,
      on = c("lopnr", "product_category", "look"),
      roll = -Inf,
      x.next_date
    ]
  ]
  stops[, within := data.table::fcoalesce(next_date - end <= 90L, FALSE)]
  stops[, gap_start := end + 1L]
  stops[, gap_end := next_date - 1L]

  cand <- merge(
    stops[within == TRUE, list(stop_id, lopnr, gap_start, gap_end)],
    stays,
    by = "lopnr",
    allow.cartesian = TRUE
  )
  # A new dispensing on the day after the episode end leaves an empty gap,
  # and an empty gap overlaps no stay.
  cand[,
    overlap := gap_end >= gap_start &
      as.integer(indatum) <= gap_end &
      (is.na(utdatum) | as.integer(utdatum) >= gap_start)
  ]
  overlapped <- unique(cand[overlap == TRUE, stop_id])
  stops[, false_stop := within & !stop_id %in% overlapped]
  return(stops[])
}

#' The `false_stops` table
#' @noRd
pre2dup_false_stops_v20261204 <- function(out, x, stays, min_cell) {
  lopnr <- false_stop <- stops <- false_stops <- persons <- NULL
  false_stop_rate <- suppressed <- product_category <- NULL

  s <- pre2dup_stops_v20261204(out, x, stays)
  counted <- s[,
    list(
      persons = data.table::uniqueN(lopnr),
      stops = .N,
      false_stops = sum(false_stop)
    ),
    by = "product_category"
  ]
  rows <- data.table::data.table(
    product_category = sort(unique(out$product_category))
  )
  d <- merge(rows, counted, by = "product_category", all.x = TRUE)
  for (col in c("persons", "stops", "false_stops")) {
    data.table::set(d, which(is.na(d[[col]])), col, 0L)
  }
  d[, false_stop_rate := false_stops / stops]
  d[, suppressed := persons < min_cell | stops < min_cell]
  pre2dup_blank_v20261204(
    d,
    c("persons", "stops", "false_stops", "false_stop_rate")
  )
  pre2dup_mask_v20261204(d, c("persons", "stops"), min_cell)
  pre2dup_mask_v20261204(
    d,
    c("stops", "false_stops"),
    min_cell,
    "false_stop_rate"
  )
  return(d[])
}

#' The `packages` table
#' @noRd
pre2dup_packages_v20261204 <- function(x, pairs, min_cell) {
  lopnr <- fddd <- antal <- forpddd <- starter <- days <- same_pack <- NULL
  persons <- dispensings <- refill_pairs <- refill_persons <- NULL
  refill_suppressed <- suppressed <- product_category <- pack_ddd <- NULL

  keys <- c("atc", "produkt", "lnmn", "form", "pack_ddd", "product_category")
  y <- data.table::copy(x)
  data.table::setnames(y, "forpddd", "pack_ddd")
  counted <- y[,
    list(
      dispensings = .N,
      persons = data.table::uniqueN(lopnr),
      pack_ddd_match_share = mean(data.table::fcoalesce(
        abs(fddd / antal - pack_ddd) < 0.005,
        FALSE
      )),
      starter_pack_share = mean(starter)
    ),
    by = keys
  ]

  p <- data.table::copy(pairs)
  data.table::setnames(p, "forpddd", "pack_ddd")
  refills <- p[
    same_pack & data.table::fcoalesce(antal > 0, FALSE),
    pre2dup_refill_quantiles_v20261204(days / antal, lopnr),
    by = keys
  ]
  d <- merge(counted, refills, by = keys, all.x = TRUE)
  d[, refill_pairs := data.table::fcoalesce(refill_pairs, 0L)]
  d[, refill_persons := data.table::fcoalesce(refill_persons, 0L)]

  d[, refill_suppressed := refill_pairs < min_cell | refill_persons < min_cell]
  refill_cols <- c("refill_days_p10", "refill_days_p50", "refill_days_p90")
  for (col in refill_cols) {
    data.table::set(d, which(d$refill_suppressed), col, NA_real_)
  }
  d[, suppressed := persons < min_cell | dispensings < min_cell]
  d[suppressed == TRUE, refill_suppressed := TRUE]
  pre2dup_blank_v20261204(
    d,
    c(
      "dispensings",
      "persons",
      "pack_ddd_match_share",
      "starter_pack_share",
      "refill_pairs",
      refill_cols
    )
  )
  pre2dup_mask_v20261204(
    d,
    c("dispensings", "persons"),
    min_cell,
    c("pack_ddd_match_share", "starter_pack_share")
  )
  pre2dup_mask_v20261204(d, "refill_pairs", min_cell, refill_cols)
  d[is.na(refill_pairs), refill_suppressed := TRUE]
  d[, refill_persons := NULL]
  data.table::setcolorder(
    d,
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
      refill_cols,
      "refill_suppressed",
      "suppressed"
    )
  )
  data.table::setorderv(d, keys[1:5])
  return(d[])
}

#' Pair count, person count and the 10th, 50th and 90th percentile
#' @noRd
pre2dup_refill_quantiles_v20261204 <- function(refill_days, lopnr) {
  q <- stats::quantile(
    refill_days,
    probs = c(0.1, 0.5, 0.9),
    names = FALSE,
    type = 7
  )
  return(list(
    refill_pairs = length(refill_days),
    refill_persons = data.table::uniqueN(lopnr),
    refill_days_p10 = q[1L],
    refill_days_p50 = q[2L],
    refill_days_p90 = q[3L]
  ))
}

#' The `groups` table, from the unsuppressed families of `days_per_ddd`
#' @noRd
pre2dup_groups_v20261204 <- function(days_per_ddd, pairs, min_cell) {
  suppressed <- family <- lopnr <- observed_days_per_ddd <- NULL
  refill_pairs <- max_min_ratio <- inconsistent <- n_families <- NULL

  group <- c("product_category", "atc", "form")
  keys <- c(group, "family")
  rows <- unique(days_per_ddd[, group, with = FALSE])
  kept <- days_per_ddd[suppressed == FALSE]

  medians <- kept[,
    list(
      refill_pairs = sum(refill_pairs),
      families = paste(sort(family), collapse = ";"),
      n_families = .N,
      max_min_ratio = if (.N >= 2L) {
        max(observed_days_per_ddd) / min(observed_days_per_ddd)
      } else {
        NA_real_
      }
    ),
    by = group
  ]
  # sort = FALSE leaves the result without a key. Grouping on a
  # merge()-keyed table with latin1-marked text can split a group
  # (data.table 1.18.4, observed), and the count of persons then splits too.
  kept_pairs <- merge(
    pairs,
    kept[, keys, with = FALSE],
    by = keys,
    sort = FALSE
  )
  persons <- kept_pairs[,
    list(persons = data.table::uniqueN(lopnr)),
    by = group
  ]
  d <- merge(rows, persons, by = group, all.x = TRUE)
  d <- merge(d, medians, by = group, all.x = TRUE)
  d[, inconsistent := max_min_ratio > 1.5]
  d[, suppressed := is.na(n_families)]
  d[, n_families := NULL]
  # Each listed family has min_cell persons and pairs, so this mask does not
  # change a value today. It keeps the rule true if the listing changes.
  pre2dup_mask_v20261204(d, c("persons", "refill_pairs"), min_cell)
  data.table::setcolorder(
    d,
    c(
      group,
      "persons",
      "refill_pairs",
      "families",
      "max_min_ratio",
      "inconsistent",
      "suppressed"
    )
  )
  data.table::setorderv(d, group)
  return(d[])
}

#' The `provenance` table: one key and one character value per row
#' @noRd
pre2dup_provenance_v20261204 <- function(counts, dates, min_cell) {
  values <- c(
    mht_version = getNamespaceVersion("mht")[[1L]],
    `function` = "pre2dup_evidence_v20261204",
    min_cell = format(min_cell),
    vapply(counts, format, character(1)),
    dates
  )
  # `key` is an argument of data.table(), so the column is named after.
  out <- data.table::data.table(names(values), unname(values))
  data.table::setnames(out, c("key", "value"))
  return(out)
}
