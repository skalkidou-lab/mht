# ============================== the category table of add_lmed_v20261207() ====
#
# `lmed_category_table_v20261207()` describes the categories of
# `add_lmed_v20261207()`. It reads `product_table_20261105.xlsx` and the
# approach rules of `dataDictionary20261105.xlsx`, the two workbooks that
# `add_lmed_v20261207()` reads, and no other file.

# The words of each approach variable in the category table.
lmed_level_words_v20261207 <- c(
  systemic_mht = "systemic MHT",
  local_mht = "local MHT",
  tibolone = "tibolone",
  peroral_estrogen = "oral oestrogen",
  transdermal_estrogen = "transdermal oestrogen",
  estrogen_only = "oestrogen alone",
  estrogen_progesterone_bioidentical = "oestrogen with progesterone or dydrogesterone",
  estrogen_progesterone_synthetic = "oestrogen with another progestogen",
  oral_estrogen_progesterone = "oral oestrogen with progesterone or dydrogesterone",
  oral_estrogen_other_progestogen = "oral oestrogen with another progestogen",
  transdermal_estrogen_progesterone = "transdermal oestrogen with progesterone or dydrogesterone",
  transdermal_estrogen_other_progestogen = "transdermal oestrogen with another progestogen",
  estrogen_progesterone = "oestrogen with progesterone or dydrogesterone",
  estrogen_other_progestogen = "oestrogen with another progestogen",
  estrogen_iud = "oestrogen with a levonorgestrel intrauterine system"
)

# Approach 3b is approach 3 with its two levels of oestrogen with a progestogen
# combined into one.
lmed_level_words_3b_v20261207 <- c(
  estrogen_progesterone_bioidentical = "oestrogen with a progestogen",
  estrogen_progesterone_synthetic = "oestrogen with a progestogen"
)

# The approaches that the table describes.
lmed_table_approaches_v20261207 <- c(as.character(1:6), "3b")

# The short names of the flagged products whose raw name holds an ATC code or
# a comma.
lmed_short_names_v20261207 <- stats::setNames(
  c("compounded progesterone", "Lugesteron", "Lugesteron"),
  c(
    "Extempore ATC-kod G03DA04 Progesteron",
    paste0(
      "Lugesteron ",
      c("100", "200"),
      " mg -kapseli, pehme",
      intToUtf8(228L)
    )
  )
)

# The dagger that marks a flagged product. It is written as a code point
# because R/ holds ASCII only.
lmed_dagger_v20261207 <- intToUtf8(8224L)

# An ATC code, at any level below the anatomical main group.
lmed_atc_pattern_v20261207 <- "\\b[A-Z][0-9]{2}[A-Z]{0,2}[0-9]*\\b"

#' Sort category codes as A1, A2, ..., A7, B1, ..., B12, C1, ...
#'
#' @param x A character vector of category codes.
#' @return The unique values of `x`, sorted.
#' @noRd
lmed_category_order_v20261207 <- function(x) {
  x <- unique(x)
  return(x[order(substr(x, 1, 1), as.integer(substring(x, 2)))])
}

#' Join category codes as "A1, A2 or A6"
#'
#' @param x A character vector of category codes.
#' @return One string.
#' @noRd
lmed_join_or_v20261207 <- function(x) {
  x <- lmed_category_order_v20261207(x)
  if (length(x) == 1L) {
    return(x)
  }
  return(paste(
    paste(x[-length(x)], collapse = ", "),
    "or",
    x[length(x)]
  ))
}

#' Read the MHT rows of the 2026-11-05 product table, every column
#'
#' @return A `data.table` with one row per product table row whose
#'   `classification` is not `notmht`.
#' @noRd
lmed_read_product_rows_v20261207 <- function() {
  classification <- NULL
  path <- system.file(
    "2023-mht",
    "product_table_20261105.xlsx",
    package = "mht"
  )
  if (!nzchar(path)) {
    stop("product_table_20261105.xlsx is not installed", call. = FALSE)
  }
  sheets <- setdiff(readxl::excel_sheets(path), "README")
  tab <- data.table::rbindlist(
    lapply(sheets, function(s) {
      return(data.table::setDT(suppressMessages(suppressWarnings(
        readxl::read_excel(path, sheet = s, col_types = "text")
      ))))
    }),
    use.names = TRUE,
    fill = TRUE
  )
  return(tab[classification != "notmht"])
}

#' The name of each product in the table, with a dagger on a flagged one
#'
#' @param raw The `produkt_raw` column.
#' @param flagged The `exclude_entire_person` column, as text.
#' @return A character vector, one element per element of `raw`.
#' @noRd
lmed_product_names_v20261207 <- function(raw, flagged) {
  flagged <- flagged == "TRUE"
  long <- flagged &
    (grepl(",", raw, fixed = TRUE) | grepl(lmed_atc_pattern_v20261207, raw))
  unnamed <- setdiff(raw[long], names(lmed_short_names_v20261207))
  if (length(unnamed) > 0L) {
    stop(
      "these flagged products have no short name: ",
      paste(unnamed, collapse = "; "),
      call. = FALSE
    )
  }
  out <- raw
  out[long] <- lmed_short_names_v20261207[raw[long]]
  out[flagged] <- paste0(out[flagged], lmed_dagger_v20261207)
  return(out)
}

#' The meaning of a category, without its parenthesis or its ATC clauses
#'
#' @param x The `classification_meaning` values of one category.
#' @return One string.
#' @noRd
lmed_category_meaning_v20261207 <- function(x) {
  x <- unique(sub(" \\(.*\\)$", "", x))
  x <- vapply(
    strsplit(x, ", ", fixed = TRUE),
    function(s) {
      return(paste(s[!grepl(lmed_atc_pattern_v20261207, s)], collapse = ", "))
    },
    character(1)
  )
  return(paste(unique(x), collapse = " | "))
}

#' The approach rules of one approach, as one row per rule
#'
#' @param rules The list of `lmed_read_approach_rules_v20261105()`.
#' @param approach One of `lmed_table_approaches_v20261207`.
#' @return A list of rules whose variable is not the reference level, each
#'   with a `level` element in the words of the table.
#' @noRd
lmed_table_rules_v20261207 <- function(rules, approach) {
  a <- sub("b$", "", approach)
  words <- lmed_level_words_v20261207
  if (approach == "3b") {
    words[names(lmed_level_words_3b_v20261207)] <- lmed_level_words_3b_v20261207
  }
  reference <- reference_levels_v20261105[[paste0("approach", a)]]
  keep <- Filter(
    function(r) {
      return(
        r$approach == a && r$variable != reference && length(r$includes) > 0L
      )
    },
    rules
  )
  unknown <- setdiff(
    vapply(keep, function(r) return(r$variable), character(1)),
    names(words)
  )
  if (length(unknown) > 0L) {
    stop(
      "the category table has no words for ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  return(lapply(keep, function(r) {
    r$level <- words[[r$variable]]
    return(r)
  }))
}

#' The level that one category gives under one approach
#'
#' A category that lights a level alone gives that level. A category that only
#' pairs gives "with <the other categories>: <level>". A category in no rule
#' gives the reference level.
#'
#' @param category One category code.
#' @param rules The list of `lmed_table_rules_v20261207()`.
#' @return One string.
#' @noRd
lmed_category_level_v20261207 <- function(category, rules) {
  alone <- character()
  pairs <- list()
  for (r in rules) {
    if (!category %in% r$includes) {
      next
    }
    if (length(r$includes) == 1L) {
      alone <- c(alone, r$level)
    } else {
      other <- setdiff(r$includes, category)
      pairs[[r$level]] <- c(pairs[[r$level]], other)
    }
  }
  out <- c(
    unique(alone),
    vapply(
      names(pairs),
      function(l) {
        return(sprintf("with %s: %s", lmed_join_or_v20261207(pairs[[l]]), l))
      },
      character(1),
      USE.NAMES = FALSE
    )
  )
  if (length(out) == 0L) {
    return("reference level")
  }
  return(paste(out, collapse = "; "))
}

#' Stop unless `approaches` names approaches of the table
#'
#' @param approaches The argument of `lmed_category_table_v20261207()`.
#' @return `invisible(TRUE)`.
#' @noRd
lmed_check_table_approaches_v20261207 <- function(approaches) {
  if (
    !is.character(approaches) ||
      length(approaches) == 0L ||
      anyNA(approaches) ||
      anyDuplicated(approaches) > 0L
  ) {
    stop(
      "approaches must be a character vector with no NA and no duplicate",
      call. = FALSE
    )
  }
  unknown <- setdiff(approaches, lmed_table_approaches_v20261207)
  if (length(unknown) > 0L) {
    stop(
      "approaches holds values that are no approach: ",
      paste(unknown, collapse = ", "),
      ". The approaches are ",
      paste(lmed_table_approaches_v20261207, collapse = ", "),
      call. = FALSE
    )
  }
  return(invisible(TRUE))
}

#' The category table of add_lmed_v20261207()
#'
#' Returns one row per category that holds a product, plus Duavive (`G1`). Each
#' row gives the meaning of the category, its products, the method for its
#' periods of use, and its level under each element of `approaches`.
#'
#' The function reads `product_table_20261105.xlsx` and the approach rules of
#' `dataDictionary20261105.xlsx`. These are the two workbooks that
#' [add_lmed_v20261207()] reads. The suffix `v20261207` names that function.
#'
#' The columns are:
#'
#' - `category`: the category code. The rows follow the order A1 to A7, B1 to
#'   B12, C1 and onward.
#' - `meaning`: the `classification_meaning` of the product table. The function
#'   removes a final parenthesis and each comma-separated clause that names an
#'   ATC code.
#' - `products`: the unique `produkt_raw` names, separated by commas. A product
#'   that the table flags with `exclude_entire_person` carries a dagger. A
#'   flagged product whose raw name holds an ATC code or a comma takes a short
#'   name.
#' - `periods`: `"PRE2DUP"` for a category in `pre2dup_categories`,
#'   `"Duration rule"` for another grid category, and `"None"` for Duavive.
#' - `level_<a>`, one column per element of `approaches`: the level that the
#'   category gives. A category that gives a level alone gives that level. A
#'   category that gives a level only with another category gives
#'   `"with <the other categories>: <level>"`. A category in no rule gives
#'   `"reference level"`.
#'
#' The function stops when a row of the product table names a category and no
#' product.
#'
#' @param pre2dup_categories The `pre2dup_categories` argument of
#'   [add_lmed_v20261207()]. Each element MUST name a grid category. The
#'   function refuses `D3` and `E1`, as [add_lmed_v20261207()] does.
#' @param approaches A character vector of approaches: `"1"` to `"6"`, or
#'   `"3b"`. Approach `"3b"` is approach 3 with its two levels of oestrogen
#'   with a progestogen combined into one.
#' @return A `data.table` with the columns `category`, `meaning`, `products`,
#'   `periods` and one `level_<a>` column per element of `approaches`.
#' @examples
#' # The recommended pre2dup_categories: every grid category except seven.
#' grid <- c(
#'   paste0("A", 1:7), paste0("B", 1:12), paste0("C", 1:5), paste0("D", 1:4),
#'   "E1", "F1", "H1", "I1", "I2"
#' )
#' rec <- setdiff(grid, c("C1", "C3", "C4", "C5", "D2", "D3", "E1"))
#' tab <- lmed_category_table_v20261207(rec)
#' tab[category %in% c("A1", "C1", "G1")]
#' @export
lmed_category_table_v20261207 <- function(
  pre2dup_categories,
  approaches = c("1", "3b")
) {
  classification <- category <- periods <- product <- NULL
  produkt_raw <- exclude_entire_person <- classification_meaning <- NULL

  pre2dup_categories <- lmed_check_pre2dup_categories_v20261206(
    pre2dup_categories,
    is_missing = missing(pre2dup_categories)
  )
  lmed_check_table_approaches_v20261207(approaches)

  ptab <- lmed_read_product_rows_v20261207()
  nameless <- is.na(ptab$produkt_raw) | !nzchar(trimws(ptab$produkt_raw))
  if (any(nameless)) {
    stop(
      "the product table holds categories that name no product: ",
      paste(
        lmed_category_order_v20261207(ptab$classification[nameless]),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  ptab[,
    product := lmed_product_names_v20261207(produkt_raw, exclude_entire_person)
  ]
  tab <- ptab[,
    list(
      meaning = lmed_category_meaning_v20261207(classification_meaning),
      products = paste(unique(product), collapse = ", ")
    ),
    by = list(category = classification)
  ]
  tab <- tab[match(lmed_category_order_v20261207(category), category)]
  tab[,
    periods := data.table::fcase(
      !category %chin% lmed_categories_v20261206 ,
      "None"                                     ,
      category %chin% pre2dup_categories         ,
      "PRE2DUP"                                  ,
      default = "Duration rule"
    )
  ]

  rules <- lmed_read_approach_rules_v20261105()
  for (a in approaches) {
    r <- lmed_table_rules_v20261207(rules, a)
    data.table::set(
      tab,
      j = paste0("level_", a),
      value = vapply(
        tab$category,
        lmed_category_level_v20261207,
        character(1),
        rules = r,
        USE.NAMES = FALSE
      )
    )
  }
  return(tab[])
}
