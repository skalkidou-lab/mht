# lmed_category_table_v20261207(): the category table of add_lmed_v20261207().
#
# The expected values come from the product table and the approach rules, read
# here, and from the levels the vignette text states.

ct_rec <- setdiff(
  c(
    paste0("A", 1:7),
    paste0("B", 1:12),
    paste0("C", 1:5),
    paste0("D", 1:4),
    "E1",
    "F1",
    "H1",
    "I1",
    "I2"
  ),
  c("C1", "C3", "C4", "C5", "D2", "D3", "E1")
)

ct_product_rows <- function() {
  path <- system.file(
    "2023-mht",
    "product_table_20261105.xlsx",
    package = "mht"
  )
  sheets <- setdiff(readxl::excel_sheets(path), "README")
  tab <- data.table::rbindlist(
    lapply(sheets, function(s) {
      return(data.table::setDT(suppressMessages(
        readxl::read_excel(path, sheet = s, col_types = "text")
      )))
    }),
    use.names = TRUE,
    fill = TRUE
  )
  return(tab[tab$classification != "notmht"])
}

test_that("the table holds one row per category with a product, plus Duavive", {
  tab <- lmed_category_table_v20261207(ct_rec)
  expect_equal(nrow(tab), 33L)
  expect_identical(
    tab$category,
    c(
      paste0("A", 1:7),
      paste0("B", 1:12),
      paste0("C", 1:5),
      paste0("D", 1:3),
      "E1",
      "F1",
      "G1",
      "H1",
      "I1",
      "I2"
    )
  )
  expect_identical(
    names(tab),
    c("category", "meaning", "products", "periods", "level_1", "level_3b")
  )
})

test_that("the products, taken together, are the MHT products of the product table", {
  ptab <- ct_product_rows()
  short <- stats::setNames(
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
  dagger <- intToUtf8(8224L)
  raw <- unique(ptab$produkt_raw)
  expected <- ifelse(raw %in% names(short), short[raw], raw)

  tab <- lmed_category_table_v20261207(ct_rec)
  shown <- unlist(strsplit(tab$products, ", ", fixed = TRUE))
  expect_setequal(sub(paste0(dagger, "$"), "", shown), expected)
  expect_false(anyDuplicated(shown) > 0L)

  flagged <- unique(ifelse(
    ptab$produkt_raw %in% names(short),
    short[ptab$produkt_raw],
    ptab$produkt_raw
  )[ptab$exclude_entire_person == "TRUE"])
  expect_setequal(
    sub(
      paste0(dagger, "$"),
      "",
      grep(paste0(dagger, "$"), shown, value = TRUE)
    ),
    flagged
  )
})

test_that("C1 reads Duration rule and A1 PRE2DUP under the recommended set", {
  tab <- lmed_category_table_v20261207(ct_rec)
  expect_identical(tab[tab$category == "C1", periods], "Duration rule")
  expect_identical(tab[tab$category == "A1", periods], "PRE2DUP")
})

test_that("A1 gives systemic MHT under approach 1", {
  tab <- lmed_category_table_v20261207(ct_rec, approaches = "1")
  expect_identical(tab[tab$category == "A1", level_1], "systemic MHT")
})

test_that("C1 gives oestrogen with a progestogen with A1, A2 or A6 under 3b", {
  tab <- lmed_category_table_v20261207(ct_rec, approaches = "3b")
  expect_identical(
    tab[tab$category == "C1", level_3b],
    "with A1, A2 or A6: oestrogen with a progestogen"
  )
})

test_that("Duavive gives None and the reference level", {
  tab <- lmed_category_table_v20261207(
    ct_rec,
    approaches = c(as.character(1:6), "3b")
  )
  g1 <- tab[tab$category == "G1"]
  expect_identical(g1$periods, "None")
  levels <- unlist(g1[, grep("^level_", names(g1), value = TRUE), with = FALSE])
  expect_length(levels, 7L)
  expect_true(all(levels == "reference level"))
})

# The message of the error that `expr` raises, or "no error". expect_error()
# with a regexp rethrows a non-matching error, so a removed refusal would show
# as a test error. expect_match() on the message makes it a failed assertion.
ct_error_message <- function(expr) {
  return(tryCatch(
    {
      force(expr)
      "no error"
    },
    error = function(e) return(conditionMessage(e))
  ))
}

test_that("an unknown approach is refused", {
  expect_match(
    ct_error_message(
      lmed_category_table_v20261207(ct_rec, approaches = c("1", "7"))
    ),
    "^approaches holds values that are no approach: 7\\. The approaches are "
  )
})

test_that("a pre2dup_categories entry that is no grid category is refused", {
  expect_match(
    ct_error_message(lmed_category_table_v20261207(c(ct_rec, "G1"))),
    "^pre2dup_categories holds values that are no category: G1\\. "
  )
})

test_that("a category that names no product is refused", {
  rows <- ct_product_rows()
  rows[rows$classification == "B4", produkt_raw := NA_character_]
  local_mocked_bindings(
    lmed_read_product_rows_v20261207 = function() return(data.table::copy(rows))
  )
  expect_match(
    ct_error_message(lmed_category_table_v20261207(ct_rec)),
    "^the product table holds categories that name no product: B4$"
  )
})
