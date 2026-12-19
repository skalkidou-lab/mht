# ============================== helpers of the 2026-12-18 articles ====
#
# Internal functions that the articles on `add_lmed_v20261218()` call. The
# articles build their sentences and tables from these values, so the prose
# and the package data cannot disagree.

#' Run add_lmed_v20261218() on a toy skeleton
#'
#' The skeleton holds person 1 for `n_weeks` weeks from Monday 2020-01-06. The
#' function gives it no hospital stays.
#'
#' @param lmed The dispensings, in the format of `add_lmed_v20261218()`.
#' @param n_weeks The number of weeks in the skeleton.
#' @param pre2dup_categories The categories that take PRE2DUP.
#' @return The skeleton, a `data.table` with the columns `id`, `isoyearweek`
#'   and `week`, plus the columns of `add_lmed_v20261218()`.
#' @noRd
lmed_toy_run_v20261218 <- function(lmed, n_weeks = 40L, pre2dup_categories) {
  monday <- as.Date("2020-01-06")
  skeleton <- data.table::data.table(
    id = 1L,
    isoyearweek = cstime::date_to_isoyearweek_c(
      monday + 7L * (seq_len(n_weeks) - 1L)
    ),
    week = seq_len(n_weeks)
  )
  hosp <- data.table::data.table(
    lopnr = integer(0),
    indatum = as.Date(character(0)),
    utdatum = as.Date(character(0))
  )
  add_lmed_v20261218(
    skeleton,
    lmed,
    hosp,
    pre2dup_categories = pre2dup_categories,
    verbose = FALSE
  )
  return(skeleton[])
}

#' The method that gives the periods of use of each category
#'
#' Returns one row per category of `lmed_category_table_v20261218()`. The
#' method is one of `"PRE2DUP"`, `"fixed duration"`, `"dispensed amount"` and
#' `"none"`.
#'
#' @details
#' The function gives the method in this order:
#' \enumerate{
#'   \item `"none"` for a category with `periods == "None"` in the category
#'     table.
#'   \item `"PRE2DUP"` for a category in `pre2dup_categories`.
#'   \item `"fixed duration"` for a category with a product that has a fixed
#'     `fddd` in `lmed_read_product_rules_v20261105()`.
#'   \item `"dispensed amount"` for every other category.
#' }
#' The function compares product names after
#' `lmed_normalize_product_name_v20260828()`.
#'
#' @param pre2dup_categories The categories that take PRE2DUP.
#' @return A `data.table` with the columns `category`, `method` and
#'   `products`, all text.
#' @noRd
lmed_method_facts_v20261218 <- function(pre2dup_categories) {
  tab <- lmed_category_table_v20261218(pre2dup_categories)
  rules <- lmed_read_product_rules_v20261105()
  fixed <- rules$name_clean[!is.na(rules$fddd_fixed)]
  has_fixed <- vapply(
    strsplit(tab$products, ", ", fixed = TRUE),
    function(p) {
      return(any(lmed_normalize_product_name_v20260828(p) %in% fixed))
    },
    logical(1)
  )
  method <- data.table::fcase(
    tab$periods == "None",
    "none",
    tab$category %in% pre2dup_categories,
    "PRE2DUP",
    has_fixed,
    "fixed duration",
    default = "dispensed amount"
  )
  return(data.table::data.table(
    category = tab$category,
    method = method,
    products = tab$products
  ))
}

#' Read the settings of the licence unit measurement, 2026-12-18
#'
#' Reads `inst/2023-mht/pre2dup_licence_method_20261218.csv`. The function
#' stops unless the `source` of every row of
#' `pre2dup_licence_units_20261218.csv` is the text that it builds from these
#' settings.
#'
#' @return A one-row `data.table` with the columns `year_from`, `year_to`,
#'   `gap_min_days`, `gap_max_days`, `p_min`, `p_usual` and `p_max`.
#' @noRd
lmed_licence_method_v20261218 <- function() {
  path <- system.file(
    "2023-mht",
    "pre2dup_licence_method_20261218.csv",
    package = "mht"
  )
  units_path <- system.file(
    "2023-mht",
    "pre2dup_licence_units_20261218.csv",
    package = "mht"
  )
  if (!nzchar(path) || !nzchar(units_path)) {
    stop("a licence file of 2026-12-18 is not installed", call. = FALSE)
  }
  m <- data.table::fread(path, encoding = "UTF-8")
  cols <- c(
    "year_from",
    "year_to",
    "gap_min_days",
    "gap_max_days",
    "p_min",
    "p_usual",
    "p_max"
  )
  if (nrow(m) != 1L || !identical(names(m), cols)) {
    stop(
      "pre2dup_licence_method_20261218.csv must have one row and the ",
      "columns ",
      paste(cols, collapse = ", "),
      call. = FALSE
    )
  }
  text <- sprintf(
    paste0(
      "days from a licence dispensing of one pack to the same person's ",
      "next dispensing of the same product, %d to %d days apart; %dth, ",
      "%dth and %dth percentiles; LMED %d-%d"
    ),
    as.integer(m$gap_min_days),
    as.integer(m$gap_max_days),
    as.integer(round(m$p_min * 100)),
    as.integer(round(m$p_usual * 100)),
    as.integer(round(m$p_max * 100)),
    as.integer(m$year_from),
    as.integer(m$year_to)
  )
  units <- data.table::fread(
    units_path,
    colClasses = "character",
    encoding = "UTF-8"
  )
  if (nrow(units) == 0L || !all(units$source == text)) {
    stop(
      "the source of pre2dup_licence_units_20261218.csv is not: ",
      text,
      call. = FALSE
    )
  }
  return(m[])
}
