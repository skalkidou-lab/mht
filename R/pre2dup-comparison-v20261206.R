# ================================= PRE2DUP comparison, 2026-12-06 ====
#
# One exported function compares the category weeks and the approach levels
# of `add_lmed_v20261206()` without and with PRE2DUP, on a weekly grid that
# covers every ISO week from 2006-W01 to 2024-W52. Every table masks its small
# cells before it leaves the function. The function writes nothing.

# The Monday of the first and of the last ISO week of the grid: 2006-W01 and
# 2024-W52. 30 and 31 December 2024 fall in 2025-W01, outside the grid.
pre2dup_comparison_first_monday_v20261206 <- as.Date("2006-01-02")
pre2dup_comparison_last_monday_v20261206 <- as.Date("2024-12-23")

# The last episode end that can be a stop. 13 weeks follow it in the grid.
pre2dup_comparison_last_stop_week_v20261206 <- "2024-39"

#' Compare MHT category weeks and approaches without and with PRE2DUP
#'
#' @description
#' Builds a weekly grid for `ids` and runs `add_lmed_v20261206()` on it. It
#' returns four tables that compare the weeks without PRE2DUP to the weeks
#' with PRE2DUP, with every count below `min_cell` masked.
#'
#' @details
#' The grid holds one row per person in `ids` and per ISO week from 2006-W01
#' to 2024-W52, 991 weeks per person. It includes the week 53 of 2009, 2015
#' and 2020. The function calls `add_lmed_v20261206()` on the grid with
#' `id_name = "lopnr"` and `create_rd = FALSE`. The tables use
#' `approach1` to `approach6` and `approachpre2dup1` to `approachpre2dup6`
#' only.
#'
#' The category weeks are the 33 category columns as built, before the
#' approach step. The function builds them again with the helpers of
#' `add_lmed_v20261206()`, in the same order and on the same input. The set
#' without PRE2DUP takes every category from the duration code. The set with
#' PRE2DUP takes each category in `pre2dup_categories` from
#' `swereg::add_rxpre2dup()`. The second build muffles its warnings, because
#' `add_lmed_v20261206()` gave the same warnings on the same input.
#'
#' The function uses these definitions, for each person, category and set:
#' \itemize{
#'   \item An episode is a run of consecutive `TRUE` weeks.
#'   \item A stop is an episode end in 2024-W39 or before, followed by 5 or
#'     more `FALSE` weeks. 13 weeks follow 2024-W39 in the grid. An episode
#'     end after 2024-W39 is no stop. This includes an episode end that fewer
#'     than 5 weeks follow, which is censored.
#'   \item A false stop is a stop where the category is `TRUE` again in week 6
#'     to week 13 after the episode end. Also, no hospital stay overlaps the
#'     `FALSE` span. The span runs from the Monday of the first `FALSE` week
#'     to the Sunday of the last `FALSE` week before the return. A stay
#'     overlaps the span when `indatum <= span end` and
#'     `utdatum >= span start`, or when `indatum <= span end` and `utdatum` is
#'     missing. A stay with no `indatum` overlaps nothing. The function uses
#'     this rule only for false stops. `swereg::add_rxpre2dup()` uses the
#'     stays in `hosp` by its own rules.
#' }
#'
#' The function returns these tables:
#' \itemize{
#'   \item `category` has one row for each of the 33 categories. `pre2dup` is
#'     `TRUE` for a category in `pre2dup_categories`. For each set, with the
#'     suffix `_without` or `_with`, it gives `persons`, `person_weeks`,
#'     `episodes`, `stops`, `false_stops` and `false_stop_rate`, which is
#'     `false_stops / stops`. `persons` counts the persons with one or more
#'     `TRUE` weeks of the category in that set.
#'   \item `approach` has one row per approach, 1 to 6, and per level that
#'     occurs in one set or both. For each set it gives `persons`, the
#'     persons with one or more weeks at that level, and `person_weeks`.
#'   \item `agreement` has one row per approach and per pair of
#'     `level_without` and `level_with` that occurs in the same person-week.
#'     It gives `persons` and `person_weeks`. Pairs that do not occur have no
#'     row. The reference level and the clash levels are levels like any
#'     other.
#'   \item `provenance` has one row per key, with a character `value`. It
#'     gives the version, the arguments, the grid, the counts in, and for
#'     each PRE2DUP group `n_purchases:<group>` and `coverage:<group>`.
#'     These come from the attribute `pre2dup_coverage` of
#'     `add_lmed_v20261206()`.
#' }
#'
#' Before it masks any cell, the function checks the agreement table. For
#' each approach, the sum of `person_weeks` MUST equal the rows of the grid.
#' The sum per `level_without` MUST equal `person_weeks_without` of that
#' level, and the sum per `level_with` MUST equal `person_weeks_with`. The
#' function stops when one of them does not hold.
#'
#' The function masks small cells by these rules:
#' \itemize{
#'   \item In `category` and `approach`, a set is suppressed in a row when
#'     its `persons` is below `min_cell`. `suppressed_without` and
#'     `suppressed_with` show this. A suppressed set carries `NA` in every
#'     count and statistic of that set. The row keeps its keys.
#'   \item In `agreement`, a row with `persons` below `min_cell` has
#'     `suppressed = TRUE` and carries `NA` in `persons` and `person_weeks`.
#'   \item Every count below `min_cell` is `NA`, also in a row that is not
#'     suppressed. A count of 0 is below `min_cell`. `false_stop_rate` is
#'     `NA` when `stops` or `false_stops` of its set is `NA`.
#'   \item In `provenance`, every count below `min_cell` is `NA`, and so is
#'     the `coverage` of a group whose `n_purchases` is `NA`.
#' }
#'
#' @param lmed A `data.table` of dispensed prescriptions, as for
#'   `add_lmed_v20261206()`, with the person identifier in `lopnr`. The
#'   function does not change `lmed`.
#' @param hosp A data frame of hospital stays with the columns `lopnr`,
#'   `indatum` and `utdatum`, each of class `Date`. It MAY have no rows.
#' @param ids The person identifiers of the grid. A vector with one or more
#'   values, no `NA` and no value twice.
#' @param pre2dup_categories A character vector of the categories that take
#'   PRE2DUP, as for `add_lmed_v20261206()`. It has no default.
#' @param min_cell The smallest count that a released cell needs. One
#'   positive number.
#' @return A named list of four `data.table`s: `category`, `approach`,
#'   `agreement` and `provenance`.
#' @seealso \code{\link{add_lmed_v20261206}}, which builds the two sets.
#' @examples
#' \donttest{
#' library(data.table)
#'
#' # One woman with a Vagifem pack every 8 weeks in 2020.
#' lmed <- data.table(
#'   lopnr = 1L,
#'   edatum = as.Date("2020-01-06") + 56L * (0:6),
#'   atc = "G03CA03",
#'   produkt = "Vagifem",
#'   fddd = 15,
#'   lnmn = "Vagifem, vaginaltablett 25 mikrogram Orifarm AB",
#'   antal = 1,
#'   lform = "Vaginaltablett"
#' )
#' hosp <- data.table(
#'   lopnr = integer(0),
#'   indatum = as.Date(character(0)),
#'   utdatum = as.Date(character(0))
#' )
#' # min_cell = 1 shows the counts of this toy example.
#' out <- pre2dup_comparison_v20261206(
#'   lmed,
#'   hosp,
#'   ids = 1L,
#'   pre2dup_categories = "A3",
#'   min_cell = 1
#' )
#' out$category[category == "A3"]
#' out$agreement[approach == 6L]
#' }
#' @export
pre2dup_comparison_v20261206 <- function(
  lmed,
  hosp,
  ids,
  pre2dup_categories,
  min_cell = 10
) {
  pre2dup_categories <- lmed_check_pre2dup_categories_v20261206(
    pre2dup_categories,
    is_missing = missing(pre2dup_categories)
  )
  pre2dup_comparison_check_v20261206(ids, min_cell)

  weeks <- pre2dup_comparison_weeks_v20261206()
  grid <- data.table::data.table(
    id = rep(ids, each = nrow(weeks)),
    isoyearweek = rep(weeks$isoyearweek, length(ids))
  )
  add_lmed_v20261206(
    grid,
    lmed,
    hosp,
    pre2dup_categories = pre2dup_categories,
    id_name = "lopnr",
    create_rd = FALSE,
    verbose = FALSE
  )
  sets <- suppressWarnings(pre2dup_comparison_sets_v20261206(
    grid,
    lmed,
    hosp,
    ids,
    pre2dup_categories
  ))
  stays <- pre2dup_stays_v20261204(hosp)

  tables <- pre2dup_comparison_tables_v20261206(
    grid,
    sets$without,
    sets$with,
    stays,
    pre2dup_categories,
    min_cell
  )
  counts <- c(
    n_ids_in = length(ids),
    n_person_weeks = nrow(grid),
    n_lmed_rows_in = nrow(lmed),
    n_hosp_rows_in = nrow(hosp),
    n_hosp_stays_used = nrow(stays)
  )
  tables$provenance <- pre2dup_comparison_provenance_v20261206(
    counts,
    attr(grid, "pre2dup_coverage"),
    pre2dup_categories,
    min_cell
  )
  return(tables)
}

#' Stop unless `ids` and `min_cell` are valid
#' @noRd
pre2dup_comparison_check_v20261206 <- function(ids, min_cell) {
  ok_ids <- is.atomic(ids) &&
    length(ids) > 0L &&
    !anyNA(ids) &&
    !anyDuplicated(ids)
  if (!ok_ids) {
    stop(
      "ids must be a vector with one or more values, no NA and no ",
      "value twice",
      call. = FALSE
    )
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

#' The ISO weeks of the grid, one row each, with the Monday of each
#'
#' @return A `data.table`: `isoyearweek` and `monday`, 991 rows from 2006-W01
#'   to 2024-W52.
#' @noRd
pre2dup_comparison_weeks_v20261206 <- function() {
  monday <- seq(
    pre2dup_comparison_first_monday_v20261206,
    pre2dup_comparison_last_monday_v20261206,
    by = 7L
  )
  return(data.table::data.table(
    isoyearweek = cstime::date_to_isoyearweek_c(monday),
    monday = monday
  ))
}

#' The 33 category columns of both sets, before the approach step
#'
#' Calls the helpers of `add_lmed_v20261206()` in its order, on the person
#' weeks of `grid`.
#'
#' @return A list of two `data.table`s, `without` and `with`, each with `id`,
#'   `isoyearweek` and the 33 category columns, sorted by `id` and
#'   `isoyearweek`.
#' @noRd
pre2dup_comparison_sets_v20261206 <- function(
  grid,
  lmed,
  hosp,
  ids,
  pre2dup_categories
) {
  row_col <- ".caller_row"
  cols <- c("id", "isoyearweek", lmed_categories_v20261206)

  tab <- lmed_read_product_table_v20261105()
  reads <- lmed_read_set_v20260828(lmed, "lopnr", ids)
  intervals <- lmed_durations_v20261105(reads, tab, verbose = FALSE)

  work <- data.table::data.table(
    id = grid[["id"]],
    isoyearweek = grid[["isoyearweek"]]
  )
  data.table::set(work, j = row_col, value = seq_len(nrow(work)))
  apply_lmed_categories_to_skeleton_v20260828(work, intervals, verbose = FALSE)
  p2 <- lmed_pre2dup_table_v20261206(work, row_col)
  without <- p2[, cols, with = FALSE]

  pre2dup_reads <- lmed_pre2dup_reads_v20261206(
    lmed,
    "lopnr",
    ids,
    tab,
    pre2dup_categories
  )
  routed <- lmed_pre2dup_route_v20261206(
    p2,
    pre2dup_reads,
    hosp,
    "lopnr",
    pre2dup_categories,
    verbose = FALSE
  )
  with <- routed$p2[, cols, with = FALSE]
  return(list(without = without, with = with))
}

#' The `category`, `approach` and `agreement` tables
#'
#' @param grid The grid after `add_lmed_v20261206()`, with `id` and the
#'   approach columns of both sets.
#' @param without,with The category weeks of each set, sorted by `id` and
#'   `isoyearweek`, with the weeks of the grid only.
#' @param stays The table from `pre2dup_stays_v20261204()`.
#' @param pre2dup_categories The categories that take PRE2DUP.
#' @param min_cell The smallest count that a released cell needs.
#' @return A list of three `data.table`s.
#' @noRd
pre2dup_comparison_tables_v20261206 <- function(
  grid,
  without,
  with,
  stays,
  pre2dup_categories,
  min_cell
) {
  suppressed <- persons <- NULL

  category <- pre2dup_comparison_category_v20261206(
    without,
    with,
    stays,
    pre2dup_categories
  )
  approach <- pre2dup_comparison_approach_v20261206(grid)
  agreement <- pre2dup_comparison_agreement_v20261206(grid)
  pre2dup_comparison_assert_v20261206(agreement, approach, nrow(grid))

  pre2dup_comparison_mask_sets_v20261206(
    category,
    c("persons", "person_weeks", "episodes", "stops", "false_stops"),
    "false_stop_rate",
    min_cell
  )
  pre2dup_comparison_mask_sets_v20261206(
    approach,
    c("persons", "person_weeks"),
    character(),
    min_cell
  )
  agreement[, suppressed := persons < min_cell]
  for (col in c("persons", "person_weeks")) {
    data.table::set(agreement, which(agreement$suppressed), col, NA_integer_)
  }
  pre2dup_mask_v20261204(agreement, c("persons", "person_weeks"), min_cell)
  return(list(category = category, approach = approach, agreement = agreement))
}

#' Episodes, stops and false-stop candidates of one category in one set
#'
#' @param id,widx,v The person, the week number in the grid and the category
#'   week, one element per person-week, sorted by `id` and `widx`.
#' @param last_stop The week number of 2024-W39.
#' @return A list: `persons`, `person_weeks`, `episodes`, `stops`, and
#'   `candidates`, one row per stop with a return in week 6 to week 13. Each
#'   candidate gives `id` and the week numbers `first` and `last` of its
#'   `FALSE` span.
#' @noRd
pre2dup_comparison_runs_v20261206 <- function(id, widx, v, last_stop) {
  n <- length(v)
  same_prev <- c(FALSE, id[-1L] == id[-n])
  same_next <- c(id[-n] == id[-1L], FALSE)
  start <- v & !(c(FALSE, v[-n]) & same_prev)
  end <- v & !(c(v[-1L], FALSE) & same_next)
  s <- which(start)
  e <- which(end)

  # The return of an episode is the start of the next episode of the person.
  nxt <- c(s[-1L], NA_integer_)
  has_return <- data.table::fcoalesce(id[nxt] == id[e], FALSE)
  back <- ifelse(has_return, widx[nxt] - widx[e], NA_integer_)
  is_stop <- widx[e] <= last_stop & (!has_return | back >= 6L)
  is_candidate <- is_stop & has_return & back <= 13L

  return(list(
    persons = data.table::uniqueN(id[v]),
    person_weeks = sum(v),
    episodes = length(s),
    stops = sum(is_stop),
    candidates = data.table::data.table(
      id = id[e][is_candidate],
      first = widx[e][is_candidate] + 1L,
      last = widx[e][is_candidate] + back[is_candidate] - 1L
    )
  ))
}

#' The `category` table, before masking
#' @noRd
pre2dup_comparison_category_v20261206 <- function(
  without,
  with,
  stays,
  pre2dup_categories
) {
  false_stop_rate <- false_stops <- stops <- NULL

  weeks <- pre2dup_comparison_weeks_v20261206()
  last_stop <- match(
    pre2dup_comparison_last_stop_week_v20261206,
    weeks$isoyearweek
  )
  sets <- list(without = without, with = with)

  rows <- list()
  candidates <- list()
  for (set_name in names(sets)) {
    tbl <- sets[[set_name]]
    widx <- match(tbl[["isoyearweek"]], weeks$isoyearweek)
    for (categ in lmed_categories_v20261206) {
      r <- pre2dup_comparison_runs_v20261206(
        tbl[["id"]],
        widx,
        tbl[[categ]],
        last_stop
      )
      key <- paste(set_name, categ)
      rows[[key]] <- data.table::data.table(
        set = set_name,
        category = categ,
        persons = r$persons,
        person_weeks = r$person_weeks,
        episodes = r$episodes,
        stops = r$stops
      )
      candidates[[key]] <- r$candidates[, `:=`(
        set = set_name,
        category = categ
      )]
    }
  }
  long <- data.table::rbindlist(rows)
  false_stops <- pre2dup_comparison_false_stops_v20261206(
    data.table::rbindlist(candidates),
    stays,
    weeks$monday
  )
  long <- merge(long, false_stops, by = c("set", "category"), all.x = TRUE)
  data.table::set(
    long,
    which(is.na(long$false_stops)),
    "false_stops",
    0L
  )
  long[, false_stop_rate := false_stops / stops]
  return(pre2dup_comparison_wide_v20261206(long, pre2dup_categories))
}

#' The false stops per set and category: candidates with no overlapping stay
#'
#' @param candidates The stacked `candidates` of
#'   `pre2dup_comparison_runs_v20261206()`, with `set` and `category`.
#' @param stays The table from `pre2dup_stays_v20261204()`.
#' @param monday The Monday of each week of the grid, by week number.
#' @return A `data.table`: `set`, `category` and `false_stops`, for each set
#'   and category with one or more candidates.
#' @noRd
pre2dup_comparison_false_stops_v20261206 <- function(
  candidates,
  stays,
  monday
) {
  span_start <- span_end <- indatum <- utdatum <- overlap <- cand <- NULL
  id <- first <- last <- NULL

  if (nrow(candidates) == 0L) {
    return(data.table::data.table(
      set = character(),
      category = character(),
      false_stops = integer()
    ))
  }
  candidates[, cand := .I]
  candidates[, span_start := monday[first]]
  candidates[, span_end := monday[last] + 6L]
  hits <- merge(
    candidates[, list(cand, lopnr = id, span_start, span_end)],
    stays,
    by = "lopnr",
    allow.cartesian = TRUE
  )
  hits[,
    overlap := indatum <= span_end & (is.na(utdatum) | utdatum >= span_start)
  ]
  overlapped <- unique(hits[overlap == TRUE, cand])
  out <- candidates[
    !cand %in% overlapped,
    list(false_stops = .N),
    by = c("set", "category")
  ]
  return(out[])
}

#' One row per category, with one column per count and set
#' @noRd
pre2dup_comparison_wide_v20261206 <- function(long, pre2dup_categories) {
  measures <- c(
    "persons",
    "person_weeks",
    "episodes",
    "stops",
    "false_stops",
    "false_stop_rate"
  )
  d <- data.table::data.table(
    category = lmed_categories_v20261206,
    pre2dup = lmed_categories_v20261206 %chin% pre2dup_categories
  )
  for (set_name in c("without", "with")) {
    rows <- which(long[["set"]] == set_name)
    part <- long[rows]
    at <- match(d$category, part$category)
    for (m in measures) {
      data.table::set(d, j = paste0(m, "_", set_name), value = part[[m]][at])
    }
  }
  data.table::setcolorder(
    d,
    c(
      "category",
      "pre2dup",
      c(outer(c("_without", "_with"), measures, function(s, m) {
        return(paste0(m, s))
      }))
    )
  )
  return(d[])
}

#' The `approach` table, before masking
#' @noRd
pre2dup_comparison_approach_v20261206 <- function(grid) {
  id <- NULL

  out <- vector("list", 6L)
  for (a in seq_len(6L)) {
    parts <- list()
    for (set in c("without", "with")) {
      col <- if (set == "without") "approach" else "approachpre2dup"
      x <- data.table::data.table(
        id = grid[["id"]],
        level = grid[[paste0(col, a)]]
      )
      part <- x[,
        list(persons = data.table::uniqueN(id), person_weeks = .N),
        by = "level"
      ]
      data.table::setnames(
        part,
        c("persons", "person_weeks"),
        paste0(c("persons_", "person_weeks_"), set)
      )
      parts[[set]] <- part
    }
    d <- merge(parts$without, parts$with, by = "level", all = TRUE)
    for (col in setdiff(names(d), "level")) {
      data.table::set(d, which(is.na(d[[col]])), col, 0L)
    }
    d <- cbind(data.table::data.table(approach = a), d)
    out[[a]] <- d
  }
  d <- data.table::rbindlist(out)
  data.table::setcolorder(
    d,
    c(
      "approach",
      "level",
      "persons_without",
      "persons_with",
      "person_weeks_without",
      "person_weeks_with"
    )
  )
  data.table::setkey(d, NULL)
  return(d[])
}

#' The `agreement` table, before masking
#' @noRd
pre2dup_comparison_agreement_v20261206 <- function(grid) {
  id <- NULL

  out <- vector("list", 6L)
  for (a in seq_len(6L)) {
    x <- data.table::data.table(
      id = grid[["id"]],
      level_without = grid[[paste0("approach", a)]],
      level_with = grid[[paste0("approachpre2dup", a)]]
    )
    d <- x[,
      list(persons = data.table::uniqueN(id), person_weeks = .N),
      keyby = c("level_without", "level_with")
    ]
    out[[a]] <- cbind(data.table::data.table(approach = a), d)
  }
  d <- data.table::rbindlist(out)
  data.table::setkey(d, NULL)
  return(d[])
}

#' Stop unless the agreement totals equal the person-weeks of each approach
#'
#' For each approach, the sum of `person_weeks` MUST equal `n_person_weeks`.
#' The sum per `level_without` MUST equal `person_weeks_without` of the
#' `approach` table, and the sum per `level_with` MUST equal
#' `person_weeks_with`. Both tables are unmasked.
#' @noRd
pre2dup_comparison_assert_v20261206 <- function(
  agreement,
  approach,
  n_person_weeks
) {
  person_weeks <- NULL

  for (a in seq_len(6L)) {
    rows_agr <- which(agreement[["approach"]] == a)
    rows_app <- which(approach[["approach"]] == a)
    agr <- agreement[rows_agr]
    app <- approach[rows_app]
    by_without <- agr[, list(n = sum(person_weeks)), by = "level_without"]
    by_with <- agr[, list(n = sum(person_weeks)), by = "level_with"]
    sum_without <- by_without$n[match(app$level, by_without$level_without)]
    sum_with <- by_with$n[match(app$level, by_with$level_with)]
    ok <- sum(agr$person_weeks) == n_person_weeks &&
      sum(app$person_weeks_without) == n_person_weeks &&
      sum(app$person_weeks_with) == n_person_weeks &&
      identical(
        as.numeric(data.table::fcoalesce(sum_without, 0L)),
        as.numeric(app$person_weeks_without)
      ) &&
      identical(
        as.numeric(data.table::fcoalesce(sum_with, 0L)),
        as.numeric(app$person_weeks_with)
      )
    if (!ok) {
      stop(
        "the agreement table of approach ",
        a,
        " does not sum to its person-weeks without and with PRE2DUP",
        call. = FALSE
      )
    }
  }
  return(invisible(TRUE))
}

#' Suppress and mask the `_without` and `_with` cells of a table, by reference
#'
#' A set with `persons` below `min_cell` is suppressed: every count and
#' statistic of that set becomes NA. Then every count below `min_cell`
#' becomes NA, and each statistic becomes NA where a count of its set is NA.
#' @noRd
pre2dup_comparison_mask_sets_v20261206 <- function(d, counts, stats, min_cell) {
  for (set in c("without", "with")) {
    flag <- paste0("suppressed_", set)
    cols <- paste0(c(counts, stats), "_", set)
    data.table::set(
      d,
      j = flag,
      value = d[[paste0("persons_", set)]] < min_cell
    )
    for (col in cols) {
      data.table::set(d, which(d[[flag]]), col, d[[col]][NA_integer_])
    }
    pre2dup_mask_v20261204(
      d,
      paste0(counts, "_", set),
      min_cell,
      paste0(stats, "_", set, recycle0 = TRUE)
    )
  }
  return(invisible(d))
}

#' The `provenance` table: one key and one character value per row
#' @noRd
pre2dup_comparison_provenance_v20261206 <- function(
  counts,
  coverage,
  pre2dup_categories,
  min_cell
) {
  weeks <- pre2dup_comparison_weeks_v20261206()
  n_purchases <- coverage$n_purchases
  share <- coverage$coverage
  share[n_purchases < min_cell] <- NA_real_
  n_purchases[n_purchases < min_cell] <- NA_integer_
  counts[counts < min_cell] <- NA

  values <- c(
    mht_version = getNamespaceVersion("mht")[[1L]],
    `function` = "pre2dup_comparison_v20261206",
    min_cell = format(min_cell),
    pre2dup_categories = paste(pre2dup_categories, collapse = ","),
    first_week = weeks$isoyearweek[1L],
    last_week = weeks$isoyearweek[nrow(weeks)],
    last_stop_week = pre2dup_comparison_last_stop_week_v20261206,
    n_weeks_per_person = format(nrow(weeks)),
    vapply(counts, function(x) return(as.character(x)), character(1)),
    stats::setNames(
      as.character(n_purchases),
      paste0("n_purchases:", coverage$group, recycle0 = TRUE)
    ),
    stats::setNames(
      as.character(share),
      paste0("coverage:", coverage$group, recycle0 = TRUE)
    )
  )
  # `key` is an argument of data.table(), so the column is named after.
  out <- data.table::data.table(names(values), unname(values))
  data.table::setnames(out, c("key", "value"))
  return(out)
}
