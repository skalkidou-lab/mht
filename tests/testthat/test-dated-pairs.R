# Each dated classifier add_lmed_v<date>() and its category table
# lmed_category_table_v<date>() are exported together.
#
# The exports come from the NAMESPACE file. Under pkgload::load_all() the
# default export_all = TRUE makes getNamespaceExports() return every function,
# so it cannot see a missing export.

# The classifiers before this date are frozen and have no category table.
pairs_first_date <- "20261207"

pairs_exports <- function() {
  ns_file <- system.file("NAMESPACE", package = "mht", mustWork = TRUE)
  ns_dir <- dirname(ns_file)
  ns <- parseNamespaceFile(basename(ns_dir), dirname(ns_dir))
  return(ns$exports)
}

pairs_dates <- function(exports, prefix) {
  pattern <- paste0("^", prefix, "([0-9]{8})$")
  hits <- grep(pattern, exports, value = TRUE)
  return(sort(sub(pattern, "\\1", hits)))
}

test_that("each dated classifier from 20261207 on has a category table", {
  exports <- pairs_exports()
  classifiers <- pairs_dates(exports, "add_lmed_v")
  classifiers <- classifiers[classifiers >= pairs_first_date]
  tables <- pairs_dates(exports, "lmed_category_table_v")
  expect_true(pairs_first_date %in% classifiers)
  missing <- setdiff(classifiers, tables)
  expect(
    length(missing) == 0,
    paste0(
      "No category table for these classifier dates: ",
      paste(missing, collapse = ", ")
    )
  )
})

test_that("each category table has a classifier of the same date", {
  exports <- pairs_exports()
  classifiers <- pairs_dates(exports, "add_lmed_v")
  tables <- pairs_dates(exports, "lmed_category_table_v")
  missing <- setdiff(tables, classifiers)
  expect(
    length(missing) == 0,
    paste0(
      "No classifier for these category table dates: ",
      paste(missing, collapse = ", ")
    )
  )
})
