# ================================= the 2026-12-18 PRE2DUP entry point ====
#
# `add_lmed_v20261218()` takes the arguments of `add_lmed_v20261207()`. It
# reads the PRE2DUP design of 2026-12-18, which adds one row per oral 100 mg
# licence product of progesterone to the 237 rows of 2026-12-07. Before
# PRE2DUP, it gives each licence dispensing of these products one unit of
# `unit_ddd` from `pre2dup_licence_units_20261218.csv`. Every other step calls
# the 2026-12-06 and 2026-12-07 helpers unchanged.

#' Read the approved PRE2DUP design, 2026-12-18
#'
#' @return The table of `swereg::rxpre2dup_read_design()`.
#' @noRd
lmed_read_pre2dup_design_v20261218 <- function() {
  path <- system.file(
    "2023-mht",
    "rxpre2dup_design_20261218.xlsx",
    package = "mht"
  )
  if (!nzchar(path)) {
    stop("rxpre2dup_design_20261218.xlsx is not installed", call. = FALSE)
  }
  return(swereg::rxpre2dup_read_design(path))
}

#' Read the licence units of the oral 100 mg progesterone products, 2026-12-18
#'
#' @return A `data.table` with one row per licence product: `atc`, `produkt`
#'   and `lnmn` as text, and `unit_ddd` as a number.
#' @noRd
lmed_read_licence_units_v20261218 <- function() {
  path <- system.file(
    "2023-mht",
    "pre2dup_licence_units_20261218.csv",
    package = "mht"
  )
  if (!nzchar(path)) {
    stop("pre2dup_licence_units_20261218.csv is not installed", call. = FALSE)
  }
  u <- data.table::fread(path, colClasses = "character", encoding = "UTF-8")
  return(data.table::data.table(
    atc = u$atc,
    produkt = u$produkt,
    lnmn = u$lnmn,
    unit_ddd = as.numeric(u$unit_ddd)
  ))
}

#' The PRE2DUP dispensings, with one unit for each licence dispensing
#'
#' The table of `lmed_pre2dup_reads_v20261206()`. A licence dispensing has no
#' `fddd`. A row takes `antal = 1` and `fddd = unit_ddd` when all three hold:
#' \itemize{
#'   \item it has no `fddd`;
#'   \item its `antal` is above 0;
#'   \item its `atc`, `produkt` and `lnmn` are those of a row of the licence
#'     table.
#' }
#' The function compares `lnmn` in lower case, without leading or trailing
#' white space. Every other row stays unchanged.
#'
#' @inheritParams lmed_pre2dup_reads_v20261206
#' @return A `data.table`, as from `lmed_pre2dup_reads_v20261206()`.
#' @noRd
lmed_pre2dup_reads_v20261218 <- function(
  lmed,
  id_name,
  ids,
  tab,
  pre2dup_categories
) {
  x <- lmed_pre2dup_reads_v20261206(
    lmed,
    id_name,
    ids,
    tab,
    pre2dup_categories
  )
  units <- lmed_read_licence_units_v20261218()
  key <- function(atc, produkt, lnmn) {
    return(paste(
      atc,
      produkt,
      tolower(trimws(as.character(lnmn))),
      sep = "\x1f"
    ))
  }
  at <- match(
    key(x$atc, x$produkt, x$lnmn),
    key(units$atc, units$produkt, units$lnmn)
  )
  fill <- which(is.na(x$fddd) & x$antal > 0 & !is.na(at))
  if (length(fill) > 0L) {
    data.table::set(x, i = fill, j = "antal", value = 1)
    data.table::set(x, i = fill, j = "fddd", value = units$unit_ddd[at[fill]])
  }
  return(x[])
}

#' The steps of `add_lmed_v20261207()`, with the licence units
#'
#' The body of `lmed_add_pre2dup_v20261207()`, which calls
#' `lmed_pre2dup_reads_v20261218()` in place of
#' `lmed_pre2dup_reads_v20261206()`.
#'
#' @param pre2dup_categories The checked categories that take PRE2DUP.
#' @param design The table of `swereg::rxpre2dup_read_design()`.
#' @inheritParams add_lmed_v20261206
#' @return `invisible(skeleton)`, with the attribute `pre2dup_coverage`.
#' @noRd
lmed_add_pre2dup_v20261218 <- function(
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
  pre2dup_reads <- lmed_pre2dup_reads_v20261218(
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

#' Add 2026-12-18 MHT exposure, with and without PRE2DUP, to a skeleton
#'
#' @description
#' Writes the columns of `add_lmed_v20261207()` with the same rules. The
#' PRE2DUP set reads the design of 2026-12-18, and gives each oral 100 mg
#' licence dispensing of progesterone one licence unit.
#'
#' @details
#' A licence dispensing of Utrogest, Utrogestan or Utrogestan 100mg Capsules
#' has no `fddd`. `swereg::add_rxpre2dup()` drops a dispensing with no `fddd`,
#' so `add_lmed_v20261207()` gives these dispensings no PRE2DUP period.
#'
#' `add_lmed_v20261218()` reads the licence table
#' `inst/2023-mht/pre2dup_licence_units_20261218.csv`. A PRE2DUP dispensing
#' takes `antal = 1` and `fddd = unit_ddd`, which is 30, when all three hold:
#' \itemize{
#'   \item it has no `fddd`;
#'   \item its `antal` is above 0;
#'   \item its `atc`, `produkt` and `lnmn` are those of a row of the licence
#'     table.
#' }
#' The function compares `lnmn` in lower case, without leading or trailing
#' white space. One dispensing therefore counts as one pack, whatever its
#' `antal`.
#'
#' The design is `inst/2023-mht/rxpre2dup_design_20261218.xlsx`. It holds the
#' 237 rows of the design of 2026-12-07 unchanged, then one row per row of the
#' licence table. A licence row has `pack_ddd = unit_ddd` and the durations of
#' the licence table. These durations are the 10th, 50th and 90th percentiles
#' of the refill interval in LMED from 2006 to 2024. The refill interval is the
#' days from a licence dispensing of one pack to the next dispensing of the
#' same product by the same person. Only intervals of 7 to 365 days count.
#'
#' The group map, the steps, the columns and the attribute `pre2dup_coverage`
#' are those of `add_lmed_v20261207()`. The columns outside `approachpre2dup*`
#' and `rd_approachpre2dup*` do not read the design or the licence table, so
#' they equal those of `add_lmed_v20261207()`.
#'
#' @inheritParams add_lmed_v20261206
#' @return `invisible(skeleton)`, with the attribute `pre2dup_coverage`.
#'   Mutation is in place.
#' @seealso \code{\link{add_lmed_v20261207}}, the classifier without the
#'   licence units. \code{\link{add_lmed_v20261206}}, which gives every rule.
#'   \code{\link{lmed_category_table_v20261218}}, the category table.
#' @examples
#' library(data.table)
#'
#' # One woman with Divigel every 4 weeks and one licence pack of Utrogest.
#' skeleton <- data.table(
#'   id = 1L,
#'   isoyearweek = cstime::date_to_isoyearweek_c(
#'     as.Date("2020-01-06") + 7L * (0:51)
#'   )
#' )
#' lmed <- data.table(
#'   lopnr = 1L,
#'   edatum = c(as.Date("2020-01-06") + 28L * (0:11), as.Date("2020-06-01")),
#'   atc = c(rep("G03CA03", 12), "G03DA04"),
#'   produkt = c(rep("Divigel", 12), "Utrogest"),
#'   fddd = c(rep(28, 12), NA),
#'   lnmn = c(rep("Divigel, gel 0,1 %", 12), "Utrogest, kapsel, mjuk 100 mg"),
#'   antal = 1,
#'   lform = c(rep("Gel", 12), "Kapsel, mjuk")
#' )
#' hosp <- data.table(
#'   lopnr = integer(0),
#'   indatum = as.Date(character(0)),
#'   utdatum = as.Date(character(0))
#' )
#' # The set without PRE2DUP drops the licence dispensing, which has no fddd,
#' # and warns.
#' add_lmed_v20261218(
#'   skeleton,
#'   lmed,
#'   hosp,
#'   pre2dup_categories = c("A1", "C1"),
#'   verbose = FALSE
#' )
#' skeleton[, .N, keyby = .(approach3, approachpre2dup3)]
#' @export
add_lmed_v20261218 <- function(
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
  return(lmed_add_pre2dup_v20261218(
    skeleton,
    lmed,
    hosp,
    pre2dup_categories = pre2dup_categories,
    id_name = id_name,
    create_rd = create_rd,
    verbose = verbose,
    design = lmed_read_pre2dup_design_v20261218()
  ))
}

#' The category table of add_lmed_v20261218()
#'
#' Returns the value of [lmed_category_table_v20261207()] for the same
#' arguments. [add_lmed_v20261218()] reads the product table and the approach
#' rules of [add_lmed_v20261207()], so the categories, the products and the
#' levels are the same.
#'
#' @inheritParams lmed_category_table_v20261207
#' @return The `data.table` of [lmed_category_table_v20261207()].
#' @examples
#' # The recommended pre2dup_categories: every grid category except D2, D3 and E1.
#' grid <- c(
#'   paste0("A", 1:7), paste0("B", 1:12), paste0("C", 1:5), paste0("D", 1:4),
#'   "E1", "F1", "H1", "I1", "I2"
#' )
#' rec <- setdiff(grid, c("D2", "D3", "E1"))
#' tab <- lmed_category_table_v20261218(rec)
#' tab[category %in% c("A1", "C1", "G1")]
#' @export
lmed_category_table_v20261218 <- function(
  pre2dup_categories,
  approaches = c("1", "3b")
) {
  return(lmed_category_table_v20261207(pre2dup_categories, approaches))
}
