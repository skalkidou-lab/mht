# ================================= the 2026-12-07 PRE2DUP entry points ====
#
# `add_lmed_v20261207()` and `pre2dup_comparison_v20261207()` take the
# arguments of their 2026-12-06 versions. They read the PRE2DUP design of
# 2026-12-07, which holds the package rows measured on all 2,194 LMED batches.
# The group map stays `pre2dup_groups_20261206.csv`. The functions below take
# the design as an argument where the 2026-12-06 helpers read their own file.
# Every other step calls the 2026-12-06 helpers unchanged.

#' Read the approved PRE2DUP design, 2026-12-07
#'
#' @return The table of `swereg::rxpre2dup_read_design()`.
#' @noRd
lmed_read_pre2dup_design_v20261207 <- function() {
  path <- system.file(
    "2023-mht",
    "rxpre2dup_design_20261207.xlsx",
    package = "mht"
  )
  if (!nzchar(path)) {
    stop("rxpre2dup_design_20261207.xlsx is not installed", call. = FALSE)
  }
  return(swereg::rxpre2dup_read_design(path))
}

#' The purchases of each PRE2DUP group that match no design row
#'
#' @param found One `package_coverage` table of `swereg::add_rxpre2dup()` per
#'   group. An element is `NULL` for a group with no purchase.
#' @return An integer vector, one element per element of `found`.
#' @noRd
lmed_pre2dup_unmatched_v20261207 <- function(found) {
  n <- integer(length(found))
  for (i in seq_along(found)) {
    f <- found[[i]]
    if (!is.null(f) && nrow(f) > 0L) {
      n[i] <- as.integer(sum(round(f$n_purchases * f$share_without_package)))
    }
  }
  return(n)
}

#' Set the PRE2DUP categories of the temporary table from PRE2DUP
#'
#' The steps of `lmed_pre2dup_route_v20261206()`, with the design as an
#' argument.
#'
#' @param p2 The temporary table from `lmed_pre2dup_table_v20261206()`.
#' @param reads The table from `lmed_pre2dup_reads_v20261206()`.
#' @param hosp The caller's hospital stays.
#' @param id_name The person identifier column of `hosp`.
#' @param pre2dup_categories The categories that take PRE2DUP.
#' @param verbose Logical. If `FALSE`, the messages of `swereg` are muffled.
#' @param design The table of `swereg::rxpre2dup_read_design()`.
#' @return A list of three elements. `p2` is the temporary table, and the
#'   caller MUST use this `p2`. `coverage` is the package coverage, one row
#'   per group. `unmatched` gives the purchases of each group that match no
#'   design row, in the order of `coverage`.
#' @noRd
lmed_pre2dup_route_v20261207 <- function(
  p2,
  reads,
  hosp,
  id_name,
  pre2dup_categories,
  verbose,
  design
) {
  group <- NULL

  for (categ in pre2dup_categories) {
    data.table::set(p2, j = categ, value = FALSE)
  }
  groups <- unique(reads[, c("group", "product_category", "atc"), with = FALSE])
  data.table::setorderv(groups, "group")
  if (nrow(groups) == 0L) {
    return(list(
      p2 = p2,
      coverage = lmed_pre2dup_coverage_v20261206(groups),
      unmatched = integer()
    ))
  }

  stays <- data.table::data.table(
    lopnr = hosp[[id_name]],
    indatum = hosp[["indatum"]],
    utdatum = hosp[["utdatum"]]
  )
  # swereg warns on a date column with no value, which an empty table has.
  if (nrow(stays) == 0L) {
    stays <- NULL
  }
  run <- if (verbose) identity else suppressMessages

  found <- vector("list", nrow(groups))
  for (i in seq_len(nrow(groups))) {
    name <- lmed_pre2dup_code_name_v20261206(groups$group[i])
    sub <- reads[group == groups$group[i]]
    p2 <- run(swereg::add_rxpre2dup(
      p2,
      sub,
      hosp = stays,
      id_name = "lopnr",
      codes = stats::setNames(list(groups$atc[i]), name),
      design = design
    ))
    categ <- groups$product_category[i]
    data.table::set(p2, j = categ, value = p2[[categ]] | p2[[name]])
    data.table::set(p2, j = name, value = NULL)
    # `[<-` with list() keeps the slot when the attribute is NULL.
    found[i] <- list(attr(p2, "package_coverage"))
  }
  data.table::setattr(p2, "package_coverage", NULL)
  return(list(
    p2 = p2,
    coverage = lmed_pre2dup_coverage_v20261206(groups, found),
    unmatched = lmed_pre2dup_unmatched_v20261207(found)
  ))
}

#' The steps of `add_lmed_v20261206()`, with the design as an argument
#'
#' @param pre2dup_categories The checked categories that take PRE2DUP.
#' @param design The table of `swereg::rxpre2dup_read_design()`.
#' @inheritParams add_lmed_v20261206
#' @return `invisible(skeleton)`, with the attribute `pre2dup_coverage`.
#' @noRd
lmed_add_pre2dup_v20261207 <- function(
  skeleton,
  lmed,
  hosp,
  pre2dup_categories,
  id_name,
  create_rd,
  verbose,
  design
) {
  # Declare variables for data.table non-standard evaluation
  ri_mht_excluded_product <- ri_mht_excluded_reason <- NULL
  i.ri_mht_excluded_product <- i.ri_mht_excluded_reason <- NULL

  row_col <- ".caller_row"

  lmed_assert_entry_arguments_v20260828(skeleton, lmed, id_name)
  lmed_check_pre2dup_inputs_v20261206(lmed, hosp, id_name)
  assert_person_weeks_v20260828(skeleton)

  if (verbose) {
    message(Sys.time(), " LMED restricting")
  }
  tab <- lmed_read_product_table_v20261105()
  lmed_assert_products_known_v20260922(lmed, tab)

  reads <- lmed_read_set_v20260828(lmed, id_name, unique(skeleton[["id"]]))
  intervals <- lmed_durations_v20261105(reads, tab, verbose = verbose)
  excluded <- lmed_person_exclusions_v20260922(reads, tab)

  work <- data.table::data.table(
    id = skeleton[["id"]],
    isoyearweek = skeleton[["isoyearweek"]]
  )
  data.table::set(work, j = row_col, value = seq_len(nrow(work)))

  if (verbose) {
    message(Sys.time(), " LMED apply categories to skeleton ")
  }
  apply_lmed_categories_to_skeleton_v20260828(
    work,
    intervals,
    verbose = verbose
  )
  # The PRE2DUP table takes the category weeks here, before the approach step
  # adds its working columns to `work`.
  p2 <- lmed_pre2dup_table_v20261206(work, row_col)

  if (verbose) {
    message(Sys.time(), " LMED apply approaches ")
  }
  apply_lmed_approaches_to_skeleton_v20261105(work)
  if (verbose) {
    message(Sys.time(), " LMED create exposure variables ")
  }
  create_exposure_variables_v20261113(work, create_rd = create_rd)

  work[, ri_mht_excluded_product := FALSE]
  work[, ri_mht_excluded_reason := NA_character_]
  work[
    excluded,
    on = "id",
    `:=`(
      ri_mht_excluded_product = i.ri_mht_excluded_product,
      ri_mht_excluded_reason = i.ri_mht_excluded_reason
    )
  ]

  if (verbose) {
    message(Sys.time(), " LMED PRE2DUP categories ")
  }
  pre2dup_reads <- lmed_pre2dup_reads_v20261206(
    lmed,
    id_name,
    unique(skeleton[["id"]]),
    tab,
    pre2dup_categories
  )
  routed <- lmed_pre2dup_route_v20261207(
    p2,
    pre2dup_reads,
    hosp,
    id_name,
    pre2dup_categories,
    verbose,
    design
  )
  p2 <- routed$p2
  if (verbose) {
    message(Sys.time(), " LMED PRE2DUP approaches ")
  }
  apply_lmed_approaches_to_skeleton_v20261105(p2)
  create_exposure_variables_v20261113(p2, create_rd = create_rd)
  new_cols <- lmed_pre2dup_rename_v20261206(p2)

  lmed_restore_order_v20261206(work, row_col)
  lmed_restore_order_v20261206(p2, row_col)

  out_cols <- setdiff(names(work), c("id", "isoyearweek", row_col))
  skeleton[, (out_cols) := work[, out_cols, with = FALSE]]
  skeleton[, (new_cols) := p2[, new_cols, with = FALSE]]

  # This drops the unsuffixed columns of an earlier entry point too.
  stale <- setdiff(
    rd_approach_columns_v20260828(skeleton),
    c(out_cols, new_cols)
  )
  if (length(stale) > 0L) {
    skeleton[, (stale) := NULL]
  }
  data.table::setattr(skeleton, "pre2dup_coverage", routed$coverage)

  if (verbose) {
    message(Sys.time(), " LMED finished ")
  }
  return(invisible(skeleton))
}

#' Add 2026-12-07 MHT exposure, with and without PRE2DUP, to a skeleton
#'
#' @description
#' Writes the columns of `add_lmed_v20261206()` with the same rules. The
#' PRE2DUP set reads the design of 2026-12-07 in place of the design of
#' 2026-12-06.
#'
#' @details
#' The design is `inst/2023-mht/rxpre2dup_design_20261207.xlsx`. It holds 237
#' package rows, which come from the refill intervals of all 2,194 LMED
#' batches. The design of 2026-12-06 holds 215 rows from 500 batches. The 237
#' rows include a row for each of the 215 packages of 2026-12-06, mostly with
#' other durations. The evidence of 2026-12-07 ships in
#' `inst/2023-mht/pre2dup_evidence_20261207/`.
#'
#' The group map, the steps, the columns and the attribute `pre2dup_coverage`
#' are those of `add_lmed_v20261206()`. On the same input, the two functions
#' write the same values when the PRE2DUP purchases match the same design rows
#' with the same durations.
#'
#' @inheritParams add_lmed_v20261206
#' @return `invisible(skeleton)`, with the attribute `pre2dup_coverage`.
#'   Mutation is in place.
#' @seealso \code{\link{add_lmed_v20261206}}, which gives every rule.
#'   \code{\link{pre2dup_comparison_v20261207}}, which compares the two sets.
#' @examples
#' library(data.table)
#'
#' # One woman with a Vagifem pack every 8 weeks.
#' skeleton <- data.table(
#'   id = 1L,
#'   isoyearweek = cstime::date_to_isoyearweek_c(
#'     as.Date("2020-01-06") + 7L * (0:59)
#'   )
#' )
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
#' add_lmed_v20261207(
#'   skeleton,
#'   lmed,
#'   hosp,
#'   pre2dup_categories = "A3",
#'   verbose = FALSE
#' )
#' skeleton[, .N, keyby = .(approach6, approachpre2dup6)]
#' attr(skeleton, "pre2dup_coverage")
#' @export
add_lmed_v20261207 <- function(
  skeleton,
  lmed,
  hosp,
  pre2dup_categories,
  id_name = "lopnr",
  create_rd = TRUE,
  verbose = TRUE
) {
  pre2dup_categories <- lmed_check_pre2dup_categories_v20261206(
    pre2dup_categories,
    is_missing = missing(pre2dup_categories)
  )
  return(lmed_add_pre2dup_v20261207(
    skeleton,
    lmed,
    hosp,
    pre2dup_categories = pre2dup_categories,
    id_name = id_name,
    create_rd = create_rd,
    verbose = verbose,
    design = lmed_read_pre2dup_design_v20261207()
  ))
}

#' The 33 category columns of both sets, with the design as an argument
#'
#' The steps of `pre2dup_comparison_sets_v20261206()`.
#'
#' @param design The table of `swereg::rxpre2dup_read_design()`.
#' @return A list: `without` and `with`, as from
#'   `pre2dup_comparison_sets_v20261206()`, and `coverage` and `unmatched`,
#'   as from `lmed_pre2dup_route_v20261207()`.
#' @noRd
pre2dup_comparison_sets_v20261207 <- function(
  grid,
  lmed,
  hosp,
  ids,
  pre2dup_categories,
  design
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
  routed <- lmed_pre2dup_route_v20261207(
    p2,
    pre2dup_reads,
    hosp,
    "lopnr",
    pre2dup_categories,
    verbose = FALSE,
    design = design
  )
  with <- routed$p2[, cols, with = FALSE]
  return(list(
    without = without,
    with = with,
    coverage = routed$coverage,
    unmatched = routed$unmatched
  ))
}

#' The `provenance` table of 2026-12-07
#'
#' The table of `pre2dup_comparison_provenance_v20261206()`, with the
#' function name of 2026-12-07. `n_purchases_all` and `n_unmatched_all`
#' follow `n_hosp_stays_used`. Each total is masked below `min_cell`, like
#' every count.
#'
#' @param totals A named vector: `n_purchases_all` and `n_unmatched_all`.
#' @noRd
pre2dup_comparison_provenance_v20261207 <- function(
  counts,
  coverage,
  totals,
  pre2dup_categories,
  min_cell
) {
  out <- pre2dup_comparison_provenance_v20261206(
    counts,
    coverage,
    pre2dup_categories,
    min_cell
  )
  out$value[out$key == "function"] <- "pre2dup_comparison_v20261207"
  totals[totals < min_cell] <- NA
  # `key` is an argument of data.table(), so the column is named after.
  add <- data.table::data.table(
    names(totals),
    vapply(totals, function(x) return(as.character(x)), character(1))
  )
  data.table::setnames(add, c("key", "value"))
  at <- match("n_hosp_stays_used", out$key)
  out <- data.table::rbindlist(list(
    out[seq_len(at)],
    add,
    out[setdiff(seq_len(nrow(out)), seq_len(at))]
  ))
  return(out[])
}

#' Compare MHT category weeks and approaches without and with PRE2DUP, 2026-12-07
#'
#' @description
#' Returns the four tables of `pre2dup_comparison_v20261206()`, from
#' `add_lmed_v20261207()` and the design of 2026-12-07. The `provenance` table
#' also gives the purchases of all PRE2DUP groups, and the purchases of all
#' groups that match no design row.
#'
#' @details
#' The grid, the definitions, the checks and the rules that mask small cells
#' are those of `pre2dup_comparison_v20261206()`. The function calls
#' `add_lmed_v20261207()` on the grid, with `id_name = "lopnr"` and
#' `create_rd = FALSE`.
#'
#' `provenance` gives two more keys, after `n_hosp_stays_used`:
#' \itemize{
#'   \item `n_purchases_all` is the sum of `n_purchases` over every PRE2DUP
#'     group. It counts the purchases of `swereg::add_rxpre2dup()`. `swereg`
#'     counts them after it drops each row with an invalid `fddd` or `antal`
#'     and adds the same-day purchases of a package together.
#'   \item `n_unmatched_all` is the number of those purchases that match no
#'     row of the design. `swereg::add_rxpre2dup()` gives them the duration
#'     of its ATC-level rule.
#' }
#' The function sums both totals over the counts of each group before it
#' masks them. Then each total is masked below `min_cell`, like every count.
#' `1 - n_unmatched_all / n_purchases_all` is the package coverage of all
#' groups together.
#'
#' @inheritParams pre2dup_comparison_v20261206
#' @return A named list of four `data.table`s: `category`, `approach`,
#'   `agreement` and `provenance`.
#' @seealso \code{\link{pre2dup_comparison_v20261206}}, which gives every
#'   rule. \code{\link{add_lmed_v20261207}}, which builds the two sets.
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
#' out <- pre2dup_comparison_v20261207(
#'   lmed,
#'   hosp,
#'   ids = 1L,
#'   pre2dup_categories = "A3",
#'   min_cell = 1
#' )
#' out$provenance[key %in% c("n_purchases_all", "n_unmatched_all")]
#' }
#' @export
pre2dup_comparison_v20261207 <- function(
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
  add_lmed_v20261207(
    grid,
    lmed,
    hosp,
    pre2dup_categories = pre2dup_categories,
    id_name = "lopnr",
    create_rd = FALSE,
    verbose = FALSE
  )
  sets <- suppressWarnings(pre2dup_comparison_sets_v20261207(
    grid,
    lmed,
    hosp,
    ids,
    pre2dup_categories,
    lmed_read_pre2dup_design_v20261207()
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
  totals <- c(
    n_purchases_all = sum(sets$coverage$n_purchases),
    n_unmatched_all = sum(sets$unmatched)
  )
  tables$provenance <- pre2dup_comparison_provenance_v20261207(
    counts,
    attr(grid, "pre2dup_coverage"),
    totals,
    pre2dup_categories,
    min_cell
  )
  return(tables)
}
