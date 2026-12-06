# The shipped evidence of inst/2023-mht/pre2dup_evidence_20261204/ and the
# vignette that reads it. Every rule runs on every row of every table.
#
# The option mht.pre2dup_evidence_dir redirects the tests to a copy of the
# folder, and mht.pre2dup_vignette_src to a copy of the vignette source. CI
# sets neither, so it reads the shipped files.

pre2dup_files_min_cell <- 10

pre2dup_files_private <- c(
  "/home",
  "argos",
  "ricwh",
  "rudbeck",
  "t012",
  "N02",
  "eriksson",
  "skalkidou"
)

pre2dup_files_csv <- c(
  "days_per_ddd.csv",
  "false_stops.csv",
  "packages.csv",
  "groups.csv",
  "provenance.csv"
)

pre2dup_files_xlsx <- "rxpre2dup_design_proposed.xlsx"

pre2dup_files_vignette <- "pre2dup-evidence-v20261204"

# The folder the tests read.
pre2dup_files_dir <- function() {
  return(getOption(
    "mht.pre2dup_evidence_dir",
    system.file("2023-mht", "pre2dup_evidence_20261204", package = "mht")
  ))
}

# One shipped CSV file as a data.table. An empty field is NA.
pre2dup_files_read <- function(f, dir = pre2dup_files_dir()) {
  return(data.table::fread(
    file.path(dir, f),
    encoding = "UTF-8",
    na.strings = ""
  ))
}

# One sheet of the workbook as a data.table.
pre2dup_files_sheet <- function(sheet, dir = pre2dup_files_dir()) {
  return(data.table::as.data.table(suppressMessages(readxl::read_excel(
    file.path(dir, pre2dup_files_xlsx),
    sheet = sheet
  ))))
}

# Every cell of every sheet of the workbook, the header row included.
pre2dup_files_cells <- function(dir = pre2dup_files_dir()) {
  path <- file.path(dir, pre2dup_files_xlsx)
  cells <- lapply(readxl::excel_sheets(path), function(s) {
    d <- suppressMessages(readxl::read_excel(
      path,
      sheet = s,
      col_names = FALSE,
      col_types = "text"
    ))
    return(c(s, unlist(d, use.names = FALSE)))
  })
  cells <- unlist(cells, use.names = FALSE)
  return(cells[!is.na(cells)])
}

# The private strings that occur in `text`, case-insensitive.
pre2dup_files_found <- function(text) {
  hit <- vapply(
    pre2dup_files_private,
    function(p) {
      return(any(grepl(tolower(p), tolower(text), fixed = TRUE)))
    },
    logical(1)
  )
  return(pre2dup_files_private[hit])
}

# The vignette source, or "" when it is not available.
pre2dup_files_vignette_src <- function() {
  candidates <- c(
    getOption("mht.pre2dup_vignette_src", character()),
    testthat::test_path(
      "..",
      "..",
      "vignettes",
      paste0(pre2dup_files_vignette, ".Rmd")
    ),
    system.file(
      "doc",
      paste0(pre2dup_files_vignette, ".Rmd"),
      package = "mht"
    )
  )
  candidates <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (length(candidates) == 0L) {
    return("")
  }
  return(candidates[[1L]])
}

# The rendered vignette. An installed package carries it in doc/. Otherwise
# the function renders the source into a temporary folder. "" when neither
# works.
pre2dup_files_vignette_html <- function() {
  if (is.null(getOption("mht.pre2dup_vignette_src"))) {
    installed <- system.file(
      "doc",
      paste0(pre2dup_files_vignette, ".html"),
      package = "mht"
    )
    if (nzchar(installed)) {
      return(installed)
    }
  }
  src <- pre2dup_files_vignette_src()
  if (
    !nzchar(src) ||
      !requireNamespace("rmarkdown", quietly = TRUE) ||
      !rmarkdown::pandoc_available()
  ) {
    return("")
  }
  out <- tempfile("pre2dup-vignette-")
  dir.create(out)
  return(rmarkdown::render(
    src,
    output_dir = out,
    intermediates_dir = out,
    knit_root_dir = out,
    envir = new.env(parent = globalenv()),
    quiet = TRUE
  ))
}

# The cell rules of one table, on every row.
#   deciding: the counts a row needs to be released
#   counts:   every count
#   derived:  a named list, each statistic and the counts it comes from
#   keys:     the columns a suppressed row keeps
pre2dup_files_expect_cells <- function(
  tbl,
  d,
  deciding,
  counts,
  derived,
  keys
) {
  min_cell <- pre2dup_files_min_cell
  expect_true(
    is.logical(d$suppressed) && !anyNA(d$suppressed),
    info = paste(tbl, "has a logical column suppressed with no NA")
  )
  for (col in counts) {
    expect_true(
      all(is.na(d[[col]]) | d[[col]] >= min_cell),
      info = paste0(tbl, ": every ", col, " is NA or at least ", min_cell)
    )
  }
  flags <- intersect(c("suppressed", "refill_suppressed"), names(d))
  for (col in setdiff(names(d), c(keys, flags))) {
    expect_true(
      all(!d$suppressed | is.na(d[[col]])),
      info = paste0(tbl, ": ", col, " is NA on every suppressed row")
    )
  }
  for (col in deciding) {
    expect_true(
      all(d$suppressed | (!is.na(d[[col]]) & d[[col]] >= min_cell)),
      info = paste0(
        tbl,
        ": ",
        col,
        " is at least ",
        min_cell,
        " where released"
      )
    )
  }
  for (stat in names(derived)) {
    for (col in derived[[stat]]) {
      expect_true(
        all(!is.na(d[[col]]) | is.na(d[[stat]])),
        info = paste0(tbl, ": ", stat, " is NA where ", col, " is masked")
      )
    }
  }
  return(invisible(TRUE))
}

pre2dup_files_keys <- list(
  days_per_ddd.csv = c("product_category", "atc", "form", "family"),
  false_stops.csv = "product_category",
  packages.csv = c("atc", "produkt", "lnmn", "form", "pack_ddd"),
  groups.csv = c("product_category", "atc", "form"),
  provenance.csv = "key"
)

pre2dup_files_refill_days <- c(
  "refill_days_p10",
  "refill_days_p50",
  "refill_days_p90"
)

test_that("every shipped evidence file exists", {
  dir <- pre2dup_files_dir()
  for (f in c(pre2dup_files_csv, pre2dup_files_xlsx)) {
    expect_true(file.exists(file.path(dir, f)), info = f)
  }
})

test_that("no two rows of an evidence table share a key", {
  for (f in names(pre2dup_files_keys)) {
    d <- pre2dup_files_read(f)
    k <- pre2dup_files_keys[[f]]
    expect_true(all(k %in% names(d)), info = f)
    expect_identical(anyDuplicated(d[, k, with = FALSE]), 0L, info = f)
  }
})

test_that("days_per_ddd satisfies every suppression and masking rule", {
  d <- pre2dup_files_read("days_per_ddd.csv")
  pre2dup_files_expect_cells(
    "days_per_ddd",
    d,
    deciding = c("persons", "refill_pairs"),
    counts = c("persons", "refill_pairs", "dispensings_without_pre2dup"),
    derived = list(
      observed_days_per_ddd = c("persons", "refill_pairs"),
      days_per_ddd_without_pre2dup = "dispensings_without_pre2dup"
    ),
    keys = pre2dup_files_keys$days_per_ddd.csv
  )
})

test_that("false_stops satisfies every suppression and masking rule", {
  d <- pre2dup_files_read("false_stops.csv")
  pre2dup_files_expect_cells(
    "false_stops",
    d,
    deciding = c("persons", "stops"),
    counts = c("persons", "stops", "false_stops"),
    derived = list(false_stop_rate = c("stops", "false_stops")),
    keys = pre2dup_files_keys$false_stops.csv
  )
})

test_that("packages satisfies every suppression and masking rule", {
  d <- pre2dup_files_read("packages.csv")
  # product_category is a property of produkt, so a suppressed row keeps it.
  pre2dup_files_expect_cells(
    "packages",
    d,
    deciding = c("persons", "dispensings"),
    counts = c("persons", "dispensings", "refill_pairs"),
    derived = c(
      list(
        pack_ddd_match_share = c("persons", "dispensings"),
        starter_pack_share = c("persons", "dispensings")
      ),
      stats::setNames(
        rep(list("refill_pairs"), 3L),
        pre2dup_files_refill_days
      )
    ),
    keys = c(pre2dup_files_keys$packages.csv, "product_category")
  )
  expect_true(
    is.logical(d$refill_suppressed) && !anyNA(d$refill_suppressed),
    info = "refill_suppressed is TRUE or FALSE on every row"
  )
  expect_true(
    all(!d$suppressed | d$refill_suppressed),
    info = "every suppressed row has refill_suppressed TRUE"
  )
  expect_true(
    all(!is.na(d$refill_pairs) | d$refill_suppressed),
    info = "every row with refill_pairs masked has refill_suppressed TRUE"
  )
  expect_true(
    all(
      d$refill_suppressed |
        (!is.na(d$refill_pairs) & d$refill_pairs >= pre2dup_files_min_cell)
    ),
    info = "refill_pairs is at least min_cell where refill_suppressed is FALSE"
  )
  for (col in pre2dup_files_refill_days) {
    expect_true(
      all(ifelse(d$refill_suppressed, is.na(d[[col]]), is.finite(d[[col]]))),
      info = paste(col, "is NA where refill_suppressed, else a number")
    )
  }
})

test_that("groups satisfies every suppression and masking rule", {
  d <- pre2dup_files_read("groups.csv")
  dpd <- pre2dup_files_read("days_per_ddd.csv")
  group <- pre2dup_files_keys$groups.csv
  pre2dup_files_expect_cells(
    "groups",
    d,
    deciding = c("persons", "refill_pairs"),
    counts = c("persons", "refill_pairs"),
    derived = list(),
    keys = group
  )
  kept <- dpd[dpd$suppressed == FALSE]
  for (i in which(!d$suppressed)) {
    g <- d[i]
    fam <- strsplit(g$families, ";", fixed = TRUE)[[1L]]
    mine <- kept[g[, group, with = FALSE], on = group, nomatch = NULL]
    label <- paste("groups row", i)
    expect_true(
      setequal(fam, mine$family) && length(fam) == nrow(mine),
      info = paste(label, "lists the released families of days_per_ddd")
    )
    expect_equal(
      g$refill_pairs,
      sum(mine$refill_pairs),
      info = paste(label, "refill_pairs is the sum over its families")
    )
    if (length(fam) < 2L) {
      expect_true(
        is.na(g$inconsistent) && is.na(g$max_min_ratio),
        info = paste(label, "inconsistent is NA with one family")
      )
    } else {
      ratio <- max(mine$observed_days_per_ddd) /
        min(mine$observed_days_per_ddd)
      expect_equal(g$max_min_ratio, ratio, tolerance = 1e-9, info = label)
      expect_identical(as.logical(g$inconsistent), ratio > 1.5, info = label)
    }
  }
  expect_identical(
    d$suppressed,
    !(do.call(paste, d[, group, with = FALSE]) %in%
      do.call(paste, kept[, group, with = FALSE])),
    info = "a group is suppressed exactly when no family of it is released"
  )
})

test_that("provenance holds no file path and the cell size of the run", {
  d <- pre2dup_files_read("provenance.csv")
  val <- function(key) {
    v <- d$value[d$key == key]
    expect_length(v, 1L)
    return(v)
  }
  expect_false(any(grepl("[/\\\\~]", as.character(d$value))))
  expect_identical(as.numeric(val("min_cell")), pre2dup_files_min_cell)
  batches <- as.integer(strsplit(val("batches"), ";", fixed = TRUE)[[1L]])
  expect_false(anyNA(batches))
  expect_false(is.unsorted(batches, strictly = TRUE))
  expect_identical(as.integer(val("n_batches")), length(batches))
  expect_match(val("mht_commit"), "^[0-9a-f]{40}$")
})

test_that("the workbook rows are the eligible packages rows, with status auto", {
  pk <- pre2dup_files_read("packages.csv")
  sheets <- list(
    packages = pre2dup_files_sheet("packages"),
    left_out = pre2dup_files_sheet("left_out")
  )
  wb <- data.table::rbindlist(sheets, idcol = "sheet", fill = TRUE)
  expect_true(all(wb$status %in% "auto"))
  expect_true(all(
    !is.na(sheets$left_out$note) & nzchar(sheets$left_out$note)
  ))
  key <- pre2dup_files_keys$packages.csv
  eligible <- pk[pk$suppressed == FALSE & pk$refill_suppressed == FALSE]
  for (col in c("atc", "produkt", "lnmn", "form")) {
    data.table::set(wb, j = col, value = as.character(wb[[col]]))
    data.table::set(eligible, j = col, value = as.character(eligible[[col]]))
  }
  data.table::set(wb, j = "pack_ddd", value = round(as.numeric(wb$pack_ddd), 6))
  data.table::set(
    eligible,
    j = "pack_ddd",
    value = round(as.numeric(eligible$pack_ddd), 6)
  )
  expect_identical(nrow(wb), nrow(eligible))
  expect_identical(anyDuplicated(wb[, key, with = FALSE]), 0L)
  expect_identical(
    nrow(data.table::fsetdiff(
      wb[, key, with = FALSE],
      eligible[, key, with = FALSE]
    )),
    0L
  )
  expect_identical(
    nrow(data.table::fsetdiff(
      eligible[, key, with = FALSE],
      wb[, key, with = FALSE]
    )),
    0L
  )
  m <- merge(wb, eligible, by = key)
  expect_identical(nrow(m), nrow(wb))
  dur_min <- pmax(1, round(m$refill_days_p10))
  dur_usual <- pmax(dur_min, round(m$refill_days_p50))
  dur_max <- pmax(dur_usual, round(m$refill_days_p90))
  expect_equal(m$dur_min, dur_min)
  expect_equal(m$dur_usual, dur_usual)
  expect_equal(m$dur_max, dur_max)
})

test_that("no shipped evidence file contains a private string", {
  dir <- pre2dup_files_dir()
  for (f in pre2dup_files_csv) {
    text <- readLines(file.path(dir, f), warn = FALSE, encoding = "UTF-8")
    expect_identical(pre2dup_files_found(text), character(), info = f)
  }
  expect_identical(
    pre2dup_files_found(pre2dup_files_cells(dir)),
    character(),
    info = pre2dup_files_xlsx
  )
})

test_that("no member of the shipped workbook contains a private string", {
  out <- tempfile("pre2dup-xlsx-")
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  members <- utils::unzip(
    file.path(pre2dup_files_dir(), pre2dup_files_xlsx),
    exdir = out
  )
  expect_gt(length(members), 0L)
  for (m in members) {
    bytes <- readBin(m, "raw", file.info(m)$size)
    text <- rawToChar(bytes[bytes != as.raw(0)])
    hit <- pre2dup_files_private[vapply(
      pre2dup_files_private,
      function(p) {
        return(grepl(p, text, ignore.case = TRUE, useBytes = TRUE))
      },
      logical(1)
    )]
    expect_identical(hit, character(), info = basename(m))
  }
})

test_that("the vignette source contains no private string", {
  src <- pre2dup_files_vignette_src()
  skip_if_not(nzchar(src), "the vignette source is not available")
  text <- readLines(src, warn = FALSE, encoding = "UTF-8")
  expect_identical(pre2dup_files_found(text), character())
})

test_that("the vignette source uses none of the words now, currently, future, will, next", {
  src <- pre2dup_files_vignette_src()
  skip_if_not(nzchar(src), "the vignette source is not available")
  text <- readLines(src, warn = FALSE, encoding = "UTF-8")
  hits <- grep(
    "\\b(now|currently|future|will|next)\\b",
    text,
    ignore.case = TRUE,
    perl = TRUE,
    value = TRUE
  )
  expect_identical(hits, character())
})

test_that("the rendered vignette contains no private string", {
  html <- pre2dup_files_vignette_html()
  skip_if_not(nzchar(html), "the vignette cannot be rendered here")
  text <- readLines(html, warn = FALSE, encoding = "UTF-8")
  expect_identical(pre2dup_files_found(text), character())
})
