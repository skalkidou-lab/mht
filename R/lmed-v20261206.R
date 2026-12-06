# ======================================= the 2026-12-06 PRE2DUP entry point ====
#
# This entry point writes every column of `add_lmed_v20261113()` with the same
# values, and adds a second set of approach columns whose category weeks come
# from PRE2DUP. It calls the dated helpers of `add_lmed_v20261113()` in the
# same order, and adds no workbook. It reads two files of 2026-12-06: the
# approved PRE2DUP design and the map of the bases that split by family.

# The 33 category columns of `apply_lmed_categories_to_skeleton_v20260828()`.
lmed_categories_v20261206 <- c(
  paste0("A", 1:7),
  paste0("B", 1:12),
  paste0("C", 1:5),
  paste0("D", 1:4),
  "E1",
  "F1",
  "H1",
  "I1",
  "I2"
)

# The two intrauterine device categories. They keep their fixed durations in
# both sets of columns.
lmed_iud_categories_v20261206 <- c("D3", "E1")

# The `lmed` columns that the PRE2DUP set reads, beyond the identifier column.
lmed_pre2dup_columns_v20261206 <- c(
  "edatum",
  "atc",
  "produkt",
  "fddd",
  "lnmn",
  "antal",
  "lform"
)

#' Stop unless `pre2dup_categories` names known categories other than D3, E1
#'
#' @param pre2dup_categories The argument of `add_lmed_v20261206()`.
#' @param is_missing `TRUE` when the caller gave no `pre2dup_categories`.
#' @return The unique values of `pre2dup_categories`, invisibly.
#' @noRd
lmed_check_pre2dup_categories_v20261206 <- function(
  pre2dup_categories,
  is_missing
) {
  if (is_missing) {
    stop(
      "pre2dup_categories has no default. Name the categories that take ",
      "PRE2DUP, or give character(0) for none",
      call. = FALSE
    )
  }
  if (!is.character(pre2dup_categories) || anyNA(pre2dup_categories)) {
    stop(
      "pre2dup_categories must be a character vector with no NA",
      call. = FALSE
    )
  }
  iud <- intersect(pre2dup_categories, lmed_iud_categories_v20261206)
  if (length(iud) > 0L) {
    stop(
      "pre2dup_categories must not contain ",
      paste(iud, collapse = ", "),
      ". The intrauterine devices D3 and E1 keep their fixed durations",
      call. = FALSE
    )
  }
  unknown <- setdiff(pre2dup_categories, lmed_categories_v20261206)
  if (length(unknown) > 0L) {
    stop(
      "pre2dup_categories holds values that are no category: ",
      paste(unknown, collapse = ", "),
      ". The categories are ",
      paste(lmed_categories_v20261206, collapse = ", "),
      call. = FALSE
    )
  }
  return(invisible(unique(pre2dup_categories)))
}

#' Stop unless `lmed` and `hosp` carry what the PRE2DUP set reads
#'
#' @param lmed The caller's dispensings.
#' @param hosp The caller's hospital stays.
#' @param id_name The person identifier column of `lmed` and `hosp`.
#' @return `invisible(TRUE)`.
#' @noRd
lmed_check_pre2dup_inputs_v20261206 <- function(lmed, hosp, id_name) {
  absent <- setdiff(lmed_pre2dup_columns_v20261206, names(lmed))
  if (length(absent) > 0L) {
    stop("lmed has no column ", paste(absent, collapse = ", "), call. = FALSE)
  }
  if (!inherits(lmed[["edatum"]], "Date")) {
    stop("lmed$edatum must be of class Date", call. = FALSE)
  }
  if (!is.data.frame(hosp)) {
    stop("hosp must be a data frame", call. = FALSE)
  }
  absent <- setdiff(c(id_name, "indatum", "utdatum"), names(hosp))
  if (length(absent) > 0L) {
    stop("hosp has no column ", paste(absent, collapse = ", "), call. = FALSE)
  }
  for (col in c("indatum", "utdatum")) {
    if (!inherits(hosp[[col]], "Date")) {
      stop("hosp$", col, " must be of class Date", call. = FALSE)
    }
  }
  return(invisible(TRUE))
}

#' Read the 6 PRE2DUP bases that split by product family, 2026-12-06
#'
#' @return A character vector of bases, each `product_category|atc|lform`.
#' @noRd
lmed_read_pre2dup_split_bases_v20261206 <- function() {
  path <- system.file(
    "2023-mht",
    "pre2dup_groups_20261206.csv",
    package = "mht"
  )
  if (!nzchar(path)) {
    stop("pre2dup_groups_20261206.csv is not installed", call. = FALSE)
  }
  m <- data.table::fread(path, colClasses = "character", encoding = "UTF-8")
  return(paste(m$product_category, m$atc, m$lform, sep = "|"))
}

#' Read the approved PRE2DUP design, 2026-12-06
#'
#' @return The table of `swereg::rxpre2dup_read_design()`.
#' @noRd
lmed_read_pre2dup_design_v20261206 <- function() {
  path <- system.file(
    "2023-mht",
    "rxpre2dup_design_20261206.xlsx",
    package = "mht"
  )
  if (!nzchar(path)) {
    stop("rxpre2dup_design_20261206.xlsx is not installed", call. = FALSE)
  }
  return(swereg::rxpre2dup_read_design(path))
}

#' The PRE2DUP group of each dispensing
#'
#' The base is `product_category|atc|lform`. A base in `split_bases` gives the
#' group `base|family`, for every family. Any other base is its own group.
#'
#' @param product_category,atc,lform,produkt Vectors of one length.
#' @param split_bases The bases from `lmed_read_pre2dup_split_bases_v20261206()`.
#' @return A character vector of groups.
#' @noRd
lmed_pre2dup_group_v20261206 <- function(
  product_category,
  atc,
  lform,
  produkt,
  split_bases
) {
  base <- paste(product_category, atc, lform, sep = "|")
  split <- base %chin% split_bases
  group <- base
  group[split] <- paste(
    base[split],
    pre2dup_family_v20261204(produkt[split]),
    sep = "|"
  )
  return(group)
}

#' The dispensings that enter PRE2DUP, one row each, with their group
#'
#' Keeps the dispensings of the persons in `ids` whose category is in
#' `pre2dup_categories`. A dispensing with no `atc` or no `edatum` has no
#' group. It is dropped, with a warning.
#'
#' @param lmed The caller's dispensings.
#' @param id_name The person identifier column of `lmed`.
#' @param ids The person identifiers of the skeleton.
#' @param tab The table from `lmed_read_product_table_v20261105()`.
#' @param pre2dup_categories The categories that take PRE2DUP.
#' @return A `data.table` carrying `lopnr`, the columns of
#'   `lmed_pre2dup_columns_v20261206`, `product_category` and `group`.
#' @noRd
lmed_pre2dup_reads_v20261206 <- function(
  lmed,
  id_name,
  ids,
  tab,
  pre2dup_categories
) {
  product_category <- produkt_clean <- group <- NULL
  atc <- lform <- fddd <- antal <- produkt <- NULL

  keep <- lmed[[id_name]] %in% ids
  x <- data.table::data.table(lopnr = lmed[[id_name]][keep])
  for (col in lmed_pre2dup_columns_v20261206) {
    data.table::set(x, j = col, value = lmed[[col]][keep])
  }
  x[, atc := as.character(atc)]
  x[, lform := as.character(lform)]
  x[, fddd := as.numeric(fddd)]
  x[, antal := as.numeric(antal)]
  lmed_categorize_product_names_v20260922(x, tab)
  x <- x[product_category %chin% pre2dup_categories]
  x[, produkt_clean := NULL]

  no_group <- is.na(x$atc) | is.na(x$edatum)
  if (any(no_group)) {
    warning(
      sum(no_group),
      " dispensings of a PRE2DUP category dropped: ",
      sum(is.na(x$atc)),
      " with no atc, ",
      sum(is.na(x$edatum)),
      " with no dispensing date",
      call. = FALSE
    )
  }
  x <- x[!no_group]
  x[,
    group := lmed_pre2dup_group_v20261206(
      product_category,
      atc,
      lform,
      produkt,
      lmed_read_pre2dup_split_bases_v20261206()
    )
  ]
  return(x[])
}

#' The temporary PRE2DUP table
#'
#' One row per person-week of `work`, in the order of `work`, which
#' `apply_lmed_categories_to_skeleton_v20260828()` sorted by `id` and
#' `isoyearweek`. It carries the 33 category columns of `work`, an integer
#' `isoyear` and `is_isoyear = FALSE`.
#'
#' @param work The work table after the category step.
#' @param row_col The name of the column that holds the caller's row order.
#' @return A new `data.table`.
#' @noRd
lmed_pre2dup_table_v20261206 <- function(work, row_col) {
  p2 <- data.table::data.table(
    id = work[["id"]],
    isoyear = as.integer(substr(work[["isoyearweek"]], 1L, 4L)),
    isoyearweek = work[["isoyearweek"]],
    is_isoyear = FALSE
  )
  for (col in c(lmed_categories_v20261206, row_col)) {
    data.table::set(p2, j = col, value = work[[col]])
  }
  return(p2)
}

#' A column name for one PRE2DUP group
#'
#' @param group One group.
#' @return `rxpre2dup_` and the group in lower case, with each run of other
#'   characters than `a-z` and `0-9` replaced by `_`.
#' @noRd
lmed_pre2dup_code_name_v20261206 <- function(group) {
  safe <- gsub("[^a-z0-9]+", "_", tolower(group))
  return(paste0("rxpre2dup_", safe))
}

#' Set the PRE2DUP categories of the temporary table from PRE2DUP
#'
#' Sets each category of `pre2dup_categories` to `FALSE`, then to `TRUE` in
#' every week that a PRE2DUP period of one of its groups covers. Every other
#' category keeps the weeks of the duration code.
#'
#' @param p2 The temporary table from `lmed_pre2dup_table_v20261206()`.
#' @param reads The table from `lmed_pre2dup_reads_v20261206()`.
#' @param hosp The caller's hospital stays.
#' @param id_name The person identifier column of `hosp`.
#' @param pre2dup_categories The categories that take PRE2DUP.
#' @param verbose Logical. If `FALSE`, the messages of `swereg` are muffled.
#' @return A list: `p2`, the temporary table, and `coverage`, the package
#'   coverage with one row per group. `swereg::add_rxpre2dup()` MAY return a
#'   new table when it grows the column allocation, so the caller MUST use
#'   this `p2`.
#' @noRd
lmed_pre2dup_route_v20261206 <- function(
  p2,
  reads,
  hosp,
  id_name,
  pre2dup_categories,
  verbose
) {
  group <- NULL

  for (categ in pre2dup_categories) {
    data.table::set(p2, j = categ, value = FALSE)
  }
  groups <- unique(reads[, c("group", "product_category", "atc"), with = FALSE])
  data.table::setorderv(groups, "group")
  if (nrow(groups) == 0L) {
    return(list(p2 = p2, coverage = lmed_pre2dup_coverage_v20261206(groups)))
  }

  design <- lmed_read_pre2dup_design_v20261206()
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
    found[[i]] <- attr(p2, "package_coverage")
  }
  data.table::setattr(p2, "package_coverage", NULL)
  return(list(
    p2 = p2,
    coverage = lmed_pre2dup_coverage_v20261206(groups, found)
  ))
}

#' The package coverage of each PRE2DUP group
#'
#' @param groups One row per group: `group`, `product_category` and `atc`.
#' @param found One `package_coverage` table of `swereg::add_rxpre2dup()` per
#'   group, in the order of `groups`. Empty when `groups` has no row.
#' @return A `data.table`: `group`, `product_category`, `atc`, `n_purchases`
#'   and `coverage`.
#' @noRd
lmed_pre2dup_coverage_v20261206 <- function(groups, found = list()) {
  n <- nrow(groups)
  n_purchases <- rep(0L, n)
  coverage <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    f <- found[[i]]
    if (!is.null(f) && nrow(f) > 0L) {
      n_purchases[i] <- as.integer(sum(f$n_purchases))
      coverage[i] <- 1 -
        stats::weighted.mean(
          f$share_without_package,
          f$n_purchases
        )
    }
  }
  return(data.table::data.table(
    group = as.character(groups$group),
    product_category = as.character(groups$product_category),
    atc = as.character(groups$atc),
    n_purchases = n_purchases,
    coverage = coverage
  ))
}

#' Rename the approach columns of the temporary table to the PRE2DUP names
#'
#' @param p2 The temporary table after the approach and exposure steps.
#' @return The new names, in the order of `p2`.
#' @noRd
lmed_pre2dup_rename_v20261206 <- function(p2) {
  old <- grep("^(rd_)?approach", names(p2), value = TRUE)
  new <- sub("approach", "approachpre2dup", old, fixed = TRUE)
  data.table::setnames(p2, old, new)
  return(new)
}

#' Sort a private table back to the caller's row order
#'
#' @param tbl A private table carrying `row_col`.
#' @param row_col The name of the column that holds the caller's row order.
#' @return `tbl`, sorted by reference.
#' @noRd
lmed_restore_order_v20261206 <- function(tbl, row_col) {
  if (!identical(sort(tbl[[row_col]]), seq_len(nrow(tbl)))) {
    stop(
      "a working column overwrote ",
      row_col,
      ", so the caller's row order cannot be restored",
      call. = FALSE
    )
  }
  data.table::setorderv(tbl, row_col)
  return(invisible(tbl))
}

#' Add 2026-12-06 MHT exposure, with and without PRE2DUP, to a skeleton
#'
#' @description
#' Writes every column of `add_lmed_v20261113()` with the same values, and adds
#' `approachpre2dup1` to `approachpre2dup6` and 28 `rd_approachpre2dup*`
#' columns. In that second set, the categories in `pre2dup_categories` take
#' their weeks from PRE2DUP drug use periods.
#'
#' @details
#' The function calls the dated helpers of `add_lmed_v20261113()` in the same
#' order, on one private table. It builds the product categories, the
#' approaches, the `rd_approach*` columns and the two `ri_mht_excluded_*`
#' columns from them. Each of those columns is `identical()` to the column
#' that `add_lmed_v20261113()` writes on the same input. This holds for a
#' skeleton in any row order and for a skeleton that holds stale
#' `rd_approach*` columns.
#'
#' The PRE2DUP set is built on a second private table. It holds `id`, an
#' integer `isoyear`, `isoyearweek`, `is_isoyear = FALSE` and the 33 category
#' columns, one row per person-week, sorted by `id` and `isoyearweek`. The
#' function builds it in 4 steps:
#' \enumerate{
#'   \item Copy the 33 category columns of the first table. A category that is
#'     not in `pre2dup_categories` keeps these weeks, which come from the
#'     duration code of `add_lmed_v20261113()`. D3 and E1 are always such
#'     categories, so their weeks are the same in both sets.
#'   \item Put each dispensing of a category in `pre2dup_categories` in a
#'     PRE2DUP group. The base of a dispensing is
#'     `product_category|atc|lform`. When the base is one of the 6 bases in
#'     `inst/2023-mht/pre2dup_groups_20261206.csv`, the group is
#'     `base|family`. The family is `produkt` in lower case with every
#'     non-letter removed, also for a family that the file of 2026-12-04 did
#'     not show. Any other base is its own group.
#'   \item For each group, call `swereg::add_rxpre2dup()` with the dispensings
#'     of that group, `codes = list(rxpre2dup_<group> = <atc>)`, the design
#'     `inst/2023-mht/rxpre2dup_design_20261206.xlsx` and the stays in
#'     `hosp`. The group name in the code has each run of characters outside
#'     `a-z` and `0-9` replaced by `_`. A category week is `TRUE` when a
#'     PRE2DUP period of any of its groups covers it.
#'   \item Run the approach step and the `rd_` step of `add_lmed_v20261113()`
#'     unchanged. Rename `approach<N>` to `approachpre2dup<N>` and
#'     `rd_approach<X>` to `rd_approachpre2dup<X>`.
#' }
#'
#' Only the renamed columns of the second table reach `skeleton`. The function
#' writes no PRE2DUP category column.
#'
#' A PRE2DUP group holds the dispensings of the persons in `skeleton` only.
#' A dispensing of a category in `pre2dup_categories` with no `atc` or no
#' `edatum` has no group. The function drops it with a warning. The duration
#' code drops a dispensing with no `edatum` too.
#'
#' The attribute `pre2dup_coverage` of the returned skeleton is a
#' `data.table` with one row per PRE2DUP group. The columns are `group`,
#' `product_category`, `atc`, `n_purchases` and `coverage`. `coverage` is
#' `1 - share_without_package` from the attribute `package_coverage` of
#' `swereg::add_rxpre2dup()`. It is the share of purchases that match a row
#' of the design. `swereg` counts them after it drops each row with an invalid
#' `fddd` or `antal` and adds the same-day purchases of a package together.
#' `n_purchases` is that count of purchases. A group with no purchase left
#' has `n_purchases = 0` and `coverage = NA`.
#'
#' @param skeleton A person-week `data.table` with `id` and `isoyearweek`.
#'   Weekly rows only, as for `add_lmed_v20261113()`.
#' @param lmed A `data.table` of dispensed prescriptions. It MUST carry the
#'   column that `id_name` names, `edatum` of class `Date`, `atc`, `produkt`,
#'   `fddd`, `lnmn`, `antal` and `lform`.
#' @param hosp A data frame of hospital stays, with the column that `id_name`
#'   names, and `indatum` and `utdatum` of class `Date`. It MAY have no rows.
#'   `swereg::add_rxpre2dup()` decides which stays it uses.
#' @param pre2dup_categories A character vector of the categories that take
#'   PRE2DUP. It has no default. Each element MUST be one of the 33 category
#'   columns, and MUST NOT be `D3` or `E1`. `character(0)` gives a PRE2DUP set
#'   equal to the first set.
#' @param id_name The person identifier column of `lmed` and `hosp`.
#' @param create_rd Logical. If `FALSE`, the function writes no
#'   `rd_approach*` column and no `rd_approachpre2dup*` column, and deletes
#'   each one that `skeleton` already holds.
#' @param verbose Logical. If `TRUE`, report progress with `message()`, and
#'   let the messages of `swereg::add_rxpre2dup()` through.
#' @return `invisible(skeleton)`, with the attribute `pre2dup_coverage`.
#'   Mutation is in place.
#' @seealso \code{\link{add_lmed_v20261113}}, which writes the first set.
#'   `swereg::add_rxpre2dup()`, which builds the PRE2DUP periods.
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
#' add_lmed_v20261206(
#'   skeleton,
#'   lmed,
#'   hosp,
#'   pre2dup_categories = "A3",
#'   verbose = FALSE
#' )
#' skeleton[, .N, keyby = .(approach6, approachpre2dup6)]
#' attr(skeleton, "pre2dup_coverage")
#' @export
add_lmed_v20261206 <- function(
  skeleton,
  lmed,
  hosp,
  pre2dup_categories,
  id_name = "lopnr",
  create_rd = TRUE,
  verbose = TRUE
) {
  # Declare variables for data.table non-standard evaluation
  ri_mht_excluded_product <- ri_mht_excluded_reason <- NULL
  i.ri_mht_excluded_product <- i.ri_mht_excluded_reason <- NULL

  row_col <- ".caller_row"

  pre2dup_categories <- lmed_check_pre2dup_categories_v20261206(
    pre2dup_categories,
    is_missing = missing(pre2dup_categories)
  )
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
  routed <- lmed_pre2dup_route_v20261206(
    p2,
    pre2dup_reads,
    hosp,
    id_name,
    pre2dup_categories,
    verbose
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
