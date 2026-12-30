current_raw <- paste0("approachpre2dup", 1:6)
current_ids <- c("1", "2", "3", "3b", "4", "5", "6")
current_rd <- do.call(
  paste,
  c(
    expand.grid(
      paste0("rd_approachpre2dup", current_ids),
      c("single", "multiple"),
      c("prev3y", "prevany"),
      stringsAsFactors = FALSE
    ),
    sep = "_"
  )
)
current_max <- setdiff(lmed_categories_v20261206, c("D3", "E1"))
current_rec <- setdiff(current_max, "D2")

current_rx <- function(product, week, weeks) {
  data.table::data.table(
    lopnr = 1L,
    edatum = as.Date("2020-01-06") + 7L * (week - 1L),
    atc = "G03CA03",
    produkt = product,
    fddd = 7 * weeks,
    lnmn = "Divigel, gel 1 mg",
    antal = 2,
    lform = "Gel"
  )
}

current_run <- function(rd, matched = TRUE) {
  s <- data.table::data.table(
    id = 1L,
    isoyearweek = cstime::date_to_isoyearweek_c(
      as.Date("2020-01-06") + 7L * (0:31)
    )
  )
  h <- data.table::data.table(
    lopnr = integer(),
    indatum = as.Date(character()),
    utdatum = as.Date(character())
  )
  rx <- current_rx("Divigel\u00ae", c(1L, 13L), 8L)
  if (!matched) {
    rx[, c("produkt", "antal") := list("Divigel", 1)]
  }
  add_lmed_v20261218(s, rx, h, "A1", create_rd = rd, verbose = FALSE)
  s
}

test_that("the current description is exported", {
  ns <- dirname(system.file("NAMESPACE", package = "mht", mustWork = TRUE))
  expect_true(
    "describe_lmed_v20261218" %in%
      parseNamespaceFile(basename(ns), dirname(ns))$exports
  )
})

test_that("the description preserves the exact classifier columns and schema", {
  for (rd in c(FALSE, TRUE)) {
    s <- current_run(rd)
    cols <- rev(grep("^(rd_)?approachpre2dup", names(s), value = TRUE))
    expect_setequal(cols, c(current_raw, if (rd) current_rd))
    selection <- c("D4", "A1", "A1", "D2")
    before <- data.table::copy(list(cols, selection))
    x <- describe_lmed_v20261218(cols, selection)
    expect_identical(list(cols, selection), before)
    expect_true(is.vector(x, "list"))
    expect_named(
      x,
      c(
        "classifier",
        "package_version",
        "pre2dup_categories",
        "variables",
        "tables",
        "figures",
        "methods_text",
        "references"
      )
    )
    expect_identical(x$classifier, "add_lmed_v20261218")
    expect_identical(
      x$package_version,
      as.character(utils::packageVersion("mht"))
    )
    expect_identical(x$pre2dup_categories, c("D4", "A1", "D2"))
    expect_named(x$tables, "categories")
    expect_named(x$figures, "periods")
    expect_true(grid::is.grob(x$figures$periods))
    expect_named(
      x$variables,
      c("variable", "label", "source", "definition", "method")
    )
    expect_identical(x$variables$variable, cols)
    expect_true(all(grepl(
      "Prescribed Drug Register.*hospital",
      x$variables$source
    )))
    expect_identical(anyDuplicated(x$variables$label), 0L)
    for (i in seq_along(cols)) {
      a <- sub("_.*", "", sub("^(rd_)?approachpre2dup", "", cols[i]))
      expect_match(x$variables$definition[i], paste0("approach ", a, "[.]"))
      expect_match(x$variables$label[i], paste0("Approach ", a, " "))
    }
    expect_named(x$references, c("citation", "url"))
    expect_identical(
      x$references$url,
      c(
        "https://www.socialstyrelsen.se/en/statistics-and-data/registers/national-prescribed-drug-register/",
        paste0(
          "https://doi.org/",
          c(
            "10.1186/s12911-015-0140-z",
            "10.1016/j.ijmedinf.2026.106344",
            "10.1002/pds.1549"
          )
        )
      )
    )
    expect_identical(
      sub(" .*", "", x$references$citation),
      c("Socialstyrelsen.", "Tanskanen", "Vattulainen", "Nielsen")
    )
    for (t in list(x$variables, x$references, x$tables$categories)) {
      expect_true(data.table::is.data.table(t))
      expect_true(all(vapply(t, is.character, logical(1))))
      cells <- unlist(t, use.names = FALSE)
      expect_true(all(nzchar(trimws(cells), keepNA = TRUE)))
      expect_lte(max(lengths(strsplit(cells, "[[:space:]]+"))), 30L)
    }
    txt <- x$methods_text
    expect_true(
      is.character(txt) && length(txt) > 0 && all(nzchar(txt, keepNA = TRUE))
    )
    expect_lte(sum(lengths(strsplit(txt, "[[:space:]]+"))), 400L)
    expect_false(any(grepl("[{}]", txt)))
    expect_true(any(grepl(x$classifier, txt, fixed = TRUE)))
    expect_true(any(grepl(x$package_version, txt, fixed = TRUE)))
    expect_identical(any(grepl("former use", txt)), rd)
  }
})

test_that("unsupported columns and invalid selections fail explicitly", {
  f <- describe_lmed_v20261218
  expect_error(f(pre2dup_categories = "A1"), "add_lmed_v20261218")
  for (bad in list(
    1L,
    character(),
    NA_character_,
    "",
    " ",
    NULL,
    matrix(current_raw)
  )) {
    expect_error(f(bad, "A1"), "add_lmed_v20261218")
  }
  expect_error(f(rep(current_raw[1], 2), "A1"), "approachpre2dup1")
  for (bad in c(
    "approach1",
    "A1",
    "ri_mht_excluded_product",
    "approachpre2dup3b",
    "approachpre2dup7",
    "rd_approach1_single_prev3y",
    "rd_approachpre2dup1_none_prev3y",
    "rd_approachpre2dup1_single_prev2y"
  )) {
    expect_error(
      f(c(current_raw, bad), "A1"),
      paste0("add_lmed_v20261218.*", bad)
    )
  }
  expect_error(f(current_raw), "pre2dup_categories has no default")
  for (bad in list(
    character(),
    "D4",
    c("D4", "D4"),
    NA_character_,
    1L,
    NULL,
    "G1",
    "Z1",
    "D3",
    "E1"
  )) {
    expect_error(
      f(current_raw, bad),
      "pre2dup_categories",
      info = paste("category case", deparse(bad))
    )
  }
})

test_that("the category table uses the supplied periods and only requested levels", {
  for (sel in list("A1", "D2", current_rec, current_max)) {
    x <- describe_lmed_v20261218(c(rev(current_raw), current_rd), sel)
    tab <- x$tables$categories
    expect_identical(
      tab[category == "A1", periods],
      if ("A1" %in% sel) "PRE2DUP" else "Duration rule"
    )
    expect_identical(
      tab[category == "D2", periods],
      if ("D2" %in% sel) "PRE2DUP" else "Duration rule"
    )
    expect_identical(
      tab[category %in% c("D3", "E1"), periods],
      rep("Duration rule", 2)
    )
    expect_false("D4" %in% tab$category)
    expect_identical(tab[category == "G1", periods], "None")
    expected <- lmed_category_table_v20261218(sel, approaches = current_ids)
    expected[
      category %in% c("A1", "A2", "A6"),
      level_5 := paste(
        "oestrogen alone; with C1 or C5: progesterone or dydrogesterone;",
        "with C3, C4, D1, D2, D3, I1 or I2: another progestogen;",
        "with E1: a levonorgestrel intrauterine system"
      )
    ]
    expect_identical(tab, expected)
  }
  for (a in current_ids) {
    col <- paste0("rd_approachpre2dup", a, "_single_prev3y")
    x <- describe_lmed_v20261218(col, "A1")
    expect_identical(x$variables$variable, col)
    expect_named(
      x$tables$categories,
      c("category", "meaning", "products", "periods", paste0("level_", a))
    )
    expect_true(grepl(paste("Approach", a), x$variables$label))
    expect_match(x$variables$definition, "reference is weeks before the first")
    expect_identical(
      grepl("including weeks with local MHT alone", x$variables$definition),
      a != "6"
    )
    expect_match(x$variables$label, "first episode only, .* after 156 weeks")
    expect_match(x$variables$method, "second episode.*at least 156 weeks")
    expect_false(any(grepl("any length|new episode", x$methods_text)))
  }
})

test_that("full methods retain each selected rule within the word limit", {
  x <- describe_lmed_v20261218(
    c(current_raw, current_rd),
    c("C1", "A1", "B1", "A2", "F1")
  )
  txt <- paste(x$methods_text, collapse = " ")
  expect_match(txt, "categories so marked in the table")
  expect_match(txt, "monthly rule for some progestogens")
  expect_match(txt, "4 weeks")
  expect_match(txt, "approaches 4 and 5")
  expect_match(txt, "one pack of 30 defined daily doses")
  expect_match(txt, "categories outside PRE2DUP use the dispensed")
  expect_lte(length(strsplit(txt, "[[:space:]]+")[[1]]), 400L)
})

test_that("methods-lint checks templates before substitutions", {
  for (sel in list(
    "A1",
    "D2",
    current_rec,
    current_max,
    c("A1", "B1", "C1", "A2", "F1", "H1")
  )) {
    p <- lmed_methods_v20261218(c(current_raw, current_rd), sel)
    expect_true(length(p$templates) > 0 && all(nzchar(p$templates)))
    expect_true(length(p$values) > 0 && all(nzchar(unlist(p$values))))
    allowed <- c(
      "\\b[A-Z][A-Za-z]+ et al\\. [0-9]{4}\\b",
      "[A-Z][0-9]+",
      "\\b100 mg\\b",
      "\\b[Aa]pproach(es)? [0-9]+b?( to [0-9]+)?\\b",
      "\\b52 weeks\\b"
    )
    text <- paste(p$templates, collapse = " ")
    for (pattern in allowed) {
      text <- gsub(pattern, " ", text, perl = TRUE)
    }
    typed <- regmatches(text, gregexpr("\\S*[0-9]\\S*", text))[[1]]
    expect_identical(
      typed,
      character(),
      info = paste("methods-lint", toString(typed))
    )
    expect_identical(p$values$exceptions, "approaches 4 and 5")
    expect_identical(p$values$bridge, 4L)
    expect_identical(p$values$minimum, 156L)
    pd <- formals(getFromNamespace(".pre2dup_periods", "swereg"))
    expect_equal(p$values$extension, pd$days_covered)
    expect_equal(p$values$hospital, pd$global_hosp_max)
    expect_equal(
      p$values$unit,
      unique(lmed_read_licence_units_v20261218()$unit_ddd)
    )
  }
})

test_that("Jaydess and Jadelle keep their product durations", {
  rules <- lmed_read_product_rules_v20261105()[!is.na(fddd_fixed)]
  expect_identical(rules[fddd_fixed == 1008, preparatnamn], "Jaydess")
  expect_setequal(
    rules[fddd_fixed == 1680, preparatnamn],
    c("Jadelle", "Kyleena", "Levosert", "Levosertone", "Mirena")
  )
  for (sel in list("A1", "D2", current_rec, current_max)) {
    text <- paste(
      describe_lmed_v20261218(current_raw, sel)$methods_text,
      collapse = " "
    )
    expect_match(
      text,
      "Jadelle and levonorgestrel intrauterine systems count for 1680 days (Jaydess 1008), whatever the amount",
      fixed = TRUE
    )
    expect_false(grepl("Duavive|D4|G1", text, ignore.case = TRUE))
    expect_match(text, "5 days")
    expect_match(text, "30 hospital days")
    # current_max leaves only the two fixed durations outside PRE2DUP.
    amount <- !setequal(sel, current_max)
    expect_identical(
      grepl("use the dispensed defined daily doses", text),
      amount
    )
    expect_identical(
      grepl("drop amounts that are missing or give none", text),
      amount
    )
    expect_match(text, "Undated dispensings are dropped", fixed = TRUE)
    expect_identical(grepl("monthly rule", text), !"C1" %in% sel)
    expect_identical(grepl("licence", text), "C1" %in% sel)
  }
})

test_that("the licence rule matches the supplied examples and requires every condition", {
  text <- paste(
    describe_lmed_v20261218(current_raw, "C1")$methods_text,
    collapse = " "
  )
  for (term in c(
    "without an amount counts as one pack of 30 defined daily doses",
    "pack count must be positive",
    "ATC code, name and trimmed lower-case description must match the licence list"
  )) {
    expect_match(text, term, fixed = TRUE)
  }
  u <- lmed_read_licence_units_v20261218()
  rx <- current_rx(u$produkt, 1L, NA_real_)
  rx[, `:=`(atc = u$atc, lnmn = paste(" ", toupper(u$lnmn), " "), antal = 3)]
  input <- rbind(
    rx,
    rx[1][, atc := "G03CA03"],
    rx[1][, produkt := "Utrogestan"],
    rx[1][, lnmn := "other"],
    rx[1][, antal := 0],
    rx[1][, fddd := 42]
  )
  reads <- lmed_pre2dup_reads_v20261218(
    input,
    "lopnr",
    1L,
    lmed_read_product_table_v20261105(),
    "C1"
  )
  expect_identical(reads$fddd, c(rep(30, 3), rep(NA_real_, 4), 42))
  expect_identical(reads$antal, c(rep(1, 3), 3, 3, 3, 0, 3))
})

test_that("the original matched and unmatched controls retain their coverage", {
  s <- current_run(FALSE)
  control <- current_run(FALSE, FALSE)
  expect_identical(attr(s, "pre2dup_coverage")$n_purchases, 2L)
  expect_equal(attr(s, "pre2dup_coverage")$coverage, 1)
  expect_equal(attr(control, "pre2dup_coverage")$coverage, 0)
  expect_identical(which(s$approachpre2dup1 == "systemic_mht"), 1:23)
  expect_identical(s$approachpre2dup1[24], "local_or_none_mht")
})

test_that("the hospital track contains only the stay and its labels", {
  g <- describe_lmed_v20261218(current_raw[1], "A1")$figures$periods
  panel <- g$children[[grep("^history", names(g$children))[1]]]
  grDevices::pdf(NULL, width = 7, height = 9.5)
  on.exit(grDevices::dev.off())
  grid::grid.draw(g)
  grid::pushViewport(panel$vp)
  limits <- function(mark) {
    grid::convertY(grid::grobY(mark, c(270, 90)), "bigpts", valueOnly = TRUE)
  }
  marks <- panel$children
  stay <- limits(marks$stay)
  for (mark in marks) {
    if (identical(mark$name, "stay")) {
      next
    }
    if (
      identical(mark$label, "Hospital stay") ||
        identical(mark$label, "Days 350 to 377")
    ) {
      next
    }
    parts <- if (inherits(mark, "gTree")) mark$children else list(mark)
    for (part in parts) {
      edge <- limits(part)
      expect_true(
        edge[2] < stay[1] || edge[1] > stay[2],
        info = paste(
          "hospital track collision",
          mark$name,
          part$name,
          paste(part$label, collapse = " ")
        )
      )
    }
  }
  expect_identical(marks$stay_label$label, "Days 350 to 377")
  expect_identical(marks$stay_title$label, "Hospital stay")
  for (label in list(marks$stay_label, marks$stay_title)) {
    if (!is.null(label)) expect_equal(mean(limits(label)), mean(stay))
  }
  expect_identical(marks$pause$label, "No use\nday 583 to day 804")
  if (!is.null(marks$pause)) {
    expect_equal(mean(limits(marks$pause)), mean(limits(marks$period)))
    edges <- grid::convertX(
      grid::grobX(marks$pause, c(180, 0)),
      "native",
      valueOnly = TRUE
    )
    expect_gt(edges[1], 583)
    expect_lt(edges[2], 805)
  }
  grid::popViewport()
})

current_trace <- function(day, stay = FALSE) {
  origin <- as.Date("2020-01-06")
  design <- lmed_read_pre2dup_design_v20261218()
  pack <- design[
    produkt == "Divigel\u00ae" & pack_ddd == 28,
    .(package_id, atc, dur_min, dur_usual, dur_max, ddd_low, ddd_usual)
  ]
  expect_identical(nrow(pack), 1L)
  expect_identical(pack$atc, "G03CA03")
  rx <- data.table::data.table(
    id = 1L,
    date = origin + day,
    atc = pack$atc,
    package_id = pack$package_id,
    ratio = 1,
    ddd = 28
  )
  h <- if (stay) {
    data.table::data.table(
      id = 1L,
      admission = origin + 350,
      discharge = origin + 377
    )
  }
  periods <- getFromNamespace(".pre2dup_periods", "swereg")
  args <- list(rx, pack, swereg::pre2dup_atc_parameters, hosp = h, trace = TRUE)
  out <- do.call(periods, args)
  list(
    purchases = attr(out, "purchases"),
    start = as.integer(out$start - origin),
    end = as.integer(out$end - origin),
    hospital = out$hospital_days
  )
}

test_that("the fictional timeline shows the purchase trace and the classified weeks", {
  origin <- as.Date("2020-01-06")
  day <- c(0, 24, 166, 242, 347, 480, 805)
  weeks <- c(1:84, 116:121)
  observed <- list()
  plotted <- list()
  draw <- lmed_panel_v20261218
  testthat::local_mocked_bindings(lmed_panel_v20261218 = function(x, ...) {
    plotted[[length(plotted) + 1L]] <<- x$join
    draw(x, ...)
  })
  run <- add_lmed_v20261218
  testthat::local_mocked_bindings(add_lmed_v20261218 = function(
    skeleton,
    lmed,
    hosp,
    pre2dup_categories,
    ...
  ) {
    run(skeleton, lmed, hosp, pre2dup_categories, ...)
    observed[[length(observed) + 1L]] <<- list(
      s = skeleton,
      rx = lmed,
      h = hosp,
      selection = pre2dup_categories
    )
  })
  devices <- grDevices::dev.list()
  g <- describe_lmed_v20261218(current_raw[2], "D2")$figures$periods
  expect_identical(grDevices::dev.list(), devices)
  expect_identical(
    g$children[[2L]]$label,
    "PRE2DUP estimates of Divigel use (A1, approach 1)"
  )
  expect_identical(grep("^history", names(g$children), value = TRUE), "history")
  expect_false("merge" %in% names(g$children))
  expect_length(observed, 1L)
  expect_length(plotted, 1L)
  labels <- unlist(lapply(g$children, function(child) {
    c(child$label, unlist(lapply(child$children, function(mark) mark$label)))
  }))
  expect_equal(sum(grepl("Fictional history", labels)), 1L)
  expect_false(any(grepl("day 810|1112|168 weeks|^[AB] +Fictional", labels)))
  expect_true(any(grepl("Enlarged", labels)))
  for (term in c(
    "PRE2DUP estimates of Divigel use",
    "Day 0 is the first pack",
    "Each dot marks a pack",
    "28 defined daily doses",
    "refill history",
    "Days of use",
    "Light blue",
    "Green marks days of use",
    "Week with use",
    "Week without use",
    "one day of use",
    "day 126",
    "both packs together",
    "day 344",
    "five days allowed",
    "day 449",
    "three days",
    "26 hospital days",
    "day 583 to day 804",
    "Days 0 to 582 and 805 to 840",
    "Weeks 1 to 84 and 116 to 121"
  )) {
    expect_true(any(grepl(term, labels, fixed = TRUE)), info = term)
  }
  brace <- function(panel, key, from, to, label) {
    b <- panel$children[[key]]
    expect_true(inherits(b$children$curve, "polyline"), info = key)
    x <- as.numeric(b$children$curve$x)
    expect_equal(x[c(1, length(x))], c(from, to), info = key)
    expect_identical(unique(grid::unitType(b$children$curve$x)), "native")
    expect_gt(length(unique(as.numeric(b$children$curve$y))), 3L)
    expect_equal(as.numeric(b$children$caption$x), (from + to) / 2, info = key)
    expect_identical(b$children$caption$label, label, info = key)
  }
  result <- current_trace(day, stay = TRUE)
  t <- result$purchases
  panel <- g$children[[grep("^history", names(g$children))[1]]]
  expect_identical(panel$vp$xscale, c(0, 952))
  expect_identical(plotted[[1]], t$joined_by)
  marks <- panel$children
  expect_equal(as.numeric(marks$day$x), day)
  expect_identical(marks$day$label, as.character(day))
  expect_equal(as.numeric(marks$duration$x), day)
  expect_equal(as.numeric(marks$duration$width), t$duration)
  expect_equal(as.numeric(marks$dispensing$x), day)
  track <- as.numeric(marks$duration$y)
  overlap <- day[-1] < (day + t$duration)[-length(day)]
  expect_true(any(overlap))
  expect_true(all(
    abs(diff(track)[overlap]) > as.numeric(marks$duration$height)
  ))
  expect_gt(as.numeric(marks$dispensing$y)[1], max(track))
  expect_lt(max(as.numeric(marks$bridges$y)), min(track))
  expect_gt(min(as.numeric(marks$bridges$y)), as.numeric(marks$stay$y))
  expect_gt(as.numeric(marks$stay$y), as.numeric(marks$period$y))
  expect_gt(as.numeric(marks$period$y), as.numeric(marks$weeks$y))
  expect_equal(marks$weeks$y, marks$treated$y)
  labels_by_join <- c(
    first = "Starts",
    duration = "Early refill",
    stockpiling = "Refill",
    extended = "Refill",
    hospital = "Refill"
  )
  reason <- unname(labels_by_join[t$joined_by])
  reason[t$joined_by == "first" & day > 0] <- "Restarts"
  expect_identical(marks$join$label, reason)
  expect_identical(
    marks$join$label[day == 805],
    "Restarts"
  )
  expect_equal(as.numeric(marks$join$x), day)
  expect_equal(as.numeric(marks$period$x), result$start)
  expect_equal(as.numeric(marks$period$width), result$end - result$start + 1)
  expect_equal(as.numeric(marks$weeks$x), 7 * (seq_len(136) - 1))
  expect_equal(as.numeric(marks$treated$x), 7 * (weeks - 1))
  expect_equal(as.numeric(marks$treated$width), 7)
  input <- observed[[1]]
  expect_identical(input$selection, "A1")
  expect_identical(input$rx$edatum, origin + day)
  expected <- current_rx("Divigel\u00ae", seq_along(day), 4)
  expected[, c("edatum", "antal") := list(origin + day, 1)]
  expect_identical(input$rx[, names(expected), with = FALSE], expected)
  expect_equal(nrow(input$h), 1L)
  expect_identical(
    input$s$isoyearweek,
    cstime::date_to_isoyearweek_c(origin + 7 * (seq_len(136) - 1))
  )
  expect_identical(
    which(input$s$approachpre2dup1 == "systemic_mht"),
    weeks
  )
  coverage <- attr(input$s, "pre2dup_coverage")
  expect_equal(coverage$coverage, 1)
  expect_equal(coverage$n_purchases, length(day))
  special <- which(!t$joined_by %in% c("first", "duration"))
  from <- day[special - 1] + t$duration[special - 1]
  expect_equal(as.numeric(marks$bridges$x), from)
  expect_equal(as.numeric(marks$bridges$width), day[special] - from)
  expect_equal(from, c(126, 344, 449))
  brace(panel, "stock", from[1], day[3], "40 days")
  brace(panel, "hospital", from[3], day[6], "31 days")
  detail <- g$children$packs
  expect_equal(detail$vp$xscale, c(0, 166))
  expect_equal(as.numeric(detail$children$supply$x), day[1:2])
  expect_equal(as.numeric(detail$children$supply$width), t$duration[1:2])
  expect_equal(as.numeric(detail$children$gap$x), from[1])
  expect_equal(as.numeric(detail$children$gap$width), day[3] - from[1])
  brace(detail, "overlap", day[2], day[1] + t$duration[1], "Overlap")
  brace(detail, "stock", from[1], day[3], "40 days to next refill")
  extra <- g$children$extra
  expect_equal(extra$vp$xscale, c(344, 349))
  expect_equal(as.numeric(extra$children$gap$x), from[2])
  expect_equal(as.numeric(extra$children$gap$width), day[5] - from[2])
  expect_equal(as.numeric(extra$children$allowance$width), 5)
  brace(extra, "extension", from[2], day[5], "3 days")
  stay <- g$children$stay
  expect_equal(stay$vp$xscale, c(449, 480))
  brace(stay, "hospital", from[3], day[6], "31 days")
  expect_equal(as.numeric(stay$children$parts$x), c(449, 454))
  expect_equal(as.numeric(stay$children$parts$width), c(5, 26))
  expect_identical(input$h$indatum, origin + 350)
  expect_identical(input$h$utdatum, origin + 377)
  expect_identical(
    t$joined_by,
    c(
      "first",
      "duration",
      "stockpiling",
      "duration",
      "extended",
      "hospital",
      "first"
    )
  )
  expect_equal(result$hospital, c(26, 0))
  defaults <- formals(getFromNamespace(".pre2dup_periods", "swereg"))
  expect_equal(defaults$days_covered, 5)
  expect_equal(day[5] - (day[4] + t$duration[4]), 3)
  expect_equal(day[5] + t$duration[5] + 5 + result$hospital[1], day[6])
  expect_equal(result$start, c(0, 805))
  expect_equal(result$end, c(582, 840))
  expect_equal(as.numeric(marks$stay$x), 350)
  expect_equal(as.numeric(marks$stay$width), 28)
  without <- current_trace(day)
  expect_equal(without$start, c(0, 480, 805))
  expect_equal(without$end, c(449, 515, 840))
})

test_that("restart and former use follow the requested variant and threshold", {
  for (n in 155:156) {
    s <- lmed_toy_run_v20261218(
      current_rx("Divigel", c(1, n + 6), c(n, 10)),
      n + 15L,
      "D2"
    )
    for (variant in c("single", "multiple")) {
      for (rule in c("prev3y", "prevany")) {
        col <- paste("rd_approachpre2dup2", variant, rule, sep = "_")
        v <- s[[col]]
        expect_identical(v[1:n], rep("transdermal_estrogen", n))
        former <- if (rule == "prevany") {
          "previousany"
        } else if (n == 156) {
          "previous3y"
        } else {
          "exclude"
        }
        expect_identical(v[n + 1:5], rep(former, 5))
        expect_identical(
          v[n + 6],
          if (variant == "single") "exclude" else "transdermal_estrogen"
        )
        if (n == 156) {
          x <- describe_lmed_v20261218(col, "D2")
          text <- paste(x$methods_text, collapse = " ")
          expect_match(text, "are former use")
          restart <- if (variant == "single") {
            "Weeks from a second episode onwards are marked for exclusion."
          } else {
            "Each new episode is classified by its treatment."
          }
          expect_match(text, restart, fixed = TRUE)
          expect_match(x$variables$method, restart, fixed = TRUE)
          expect_identical(grepl("156 weeks", text), rule == "prev3y")
          expect_identical(
            grepl("156 weeks", x$variables$method),
            rule == "prev3y"
          )
        }
      }
    }
  }
})

test_that("C2, product flags, clashes and reference levels match the classifier", {
  s <- lmed_toy_run_v20261218(
    current_rx(c("Prolutex", "Progynon"), 1, 8),
    12L,
    "D2"
  )
  expect_true(all(s$ri_mht_excluded_product))
  expect_true(all(s$approachpre2dup3[1:8] == "estrogen_progesterone_synthetic"))
  expect_true(all(s$approachpre2dup4[1:8] == "local_or_none_mht"))
  expect_true(all(s$approachpre2dup5[1:8] == "local_or_none_mht"))
  clash <- lmed_toy_run_v20261218(
    current_rx(c("Divigel", "Progynon"), 1, c(4, 8)),
    12L,
    "D2"
  )
  expect_true(all(clash$approachpre2dup2[1:8] == "clashingprescriptions"))
  expect_identical(clash$approachpre2dup6[9], "no_local_or_systemic_mht")
  text <- paste(
    describe_lmed_v20261218(current_raw, "D2")$methods_text,
    collapse = " "
  )
  expect_match(
    text,
    "from other progestogens, including Prolutex",
    fixed = TRUE
  )
  expect_match(
    text,
    "In approaches 4 and 5, oestrogen with only Prolutex counts as untreated",
    fixed = TRUE
  )
  for (term in c(
    "Prolutex",
    "conflicting prescriptions until her next untreated week",
    "flag women without excluding them",
    "\u2020"
  )) {
    expect_match(text, term, fixed = TRUE)
  }
})

# The names that the classifier writes or reads. Two runs give the columns and
# the levels that no table holds, such as the clash and the exclusion.
current_names <- function() {
  runs <- list(
    lmed_toy_run_v20261218(
      current_rx(c("Divigel", "Progynon"), 1, c(4, 8)),
      12L,
      "D2"
    ),
    lmed_toy_run_v20261218(current_rx("Divigel", c(1, 16), 8), 30L, "D2")
  )
  outputs <- unlist(lapply(runs, function(s) {
    cols <- grep("approach", names(s), value = TRUE)
    return(unlist(lapply(cols, function(col) unique(s[[col]]))))
  }))
  columns <- setdiff(names(runs[[1]]), c("id", "isoyearweek", "week"))
  rules <- vapply(
    lmed_read_approach_rules_v20261105(),
    function(r) r$variable,
    character(1)
  )
  table <- names(lmed_category_table_v20261218("A1", approaches = current_ids))
  # The parts of a column name include the variant and the rule.
  parts <- unlist(strsplit(grep("^rd_", columns, value = TRUE), "_"))
  out <- unique(c(
    outputs,
    rules,
    reference_levels_v20261105,
    previous_values_v20261113,
    columns,
    parts,
    lmed_categories_v20261206,
    lmed_pre2dup_columns_v20261206,
    names(lmed_read_licence_units_v20261218()),
    grep("^level_", table, value = TRUE)
  ))
  # The word for tibolone is also its level name.
  words <- lmed_level_words_v20261207
  return(setdiff(out, names(words)[words == names(words)]))
}

current_found <- function(text, names) {
  hit <- vapply(
    names,
    function(n) any(grepl(paste0("\\b", n, "\\b"), text, perl = TRUE)),
    logical(1)
  )
  return(names[hit])
}

test_that("the running text holds no level name or column name of the classifier", {
  known <- current_names()
  expect_true(all(
    c(
      "clashingprescriptions",
      "exclude",
      "previous3y",
      "previousany",
      "local_or_none_mht",
      "no_local_or_systemic_mht",
      "ri_mht_excluded_product",
      "level_1",
      "single",
      "multiple",
      "fddd",
      "C2"
    ) %in%
      known
  ))
  expect_false("tibolone" %in% known)
  # The figure holds no running text, and it takes most of the time.
  testthat::local_mocked_bindings(lmed_periods_v20261218 = function() NULL)
  selections <- list("A1", "C1", "D2", current_rec, current_max)
  columns <- c(as.list(c(current_raw, current_rd)), list(current_raw))
  columns <- c(columns, list(current_rd, c(current_raw, current_rd)))
  for (sel in selections) {
    for (cols in columns) {
      x <- describe_lmed_v20261218(cols, sel)
      cells <- unlist(x$variables[, c(
        "label",
        "source",
        "definition",
        "method"
      )])
      expect_identical(
        current_found(c(x$methods_text, cells), known),
        character(),
        info = paste(toString(sel), "|", toString(cols))
      )
    }
  }
})

test_that("every selection stays within the word limits", {
  testthat::local_mocked_bindings(lmed_periods_v20261218 = function() NULL)
  words <- function(x) lengths(strsplit(x, "[[:space:]]+"))
  for (sel in list("A1", "C1", "D2", current_rec, current_max)) {
    for (cols in list(
      c(current_raw, current_rd),
      current_rd,
      c(current_raw, current_rd[1]),
      c(current_raw, "rd_approachpre2dup3b_single_prev3y")
    )) {
      x <- describe_lmed_v20261218(cols, sel)
      expect_lte(sum(words(x$methods_text)), 400L)
      expect_lte(max(words(unlist(x$variables))), 30L)
    }
  }
})

test_that("the text describes only products that can change the described columns", {
  testthat::local_mocked_bindings(lmed_periods_v20261218 = function() NULL)
  text <- function(col, sel) {
    paste(describe_lmed_v20261218(col, sel)$methods_text, collapse = " ")
  }
  progestogens <- "progesterone|progestogen|Jadelle|Jaydess|Prolutex"
  for (a in c("1", "2", "6")) {
    expect_false(grepl(progestogens, text(paste0("approachpre2dup", a), "C1")))
  }
  for (a in c("3", "4", "5")) {
    expect_match(text(paste0("approachpre2dup", a), "C1"), "licence.*Jadelle")
  }
})

test_that("dispensings without a date or a usable amount give no use", {
  run <- function(change, sel) {
    rx <- current_rx("Divigel", 1L, 8)
    change(rx)
    s <- suppressWarnings(lmed_toy_run_v20261218(rx, 12L, sel))
    return(any(s$approachpre2dup1 == "systemic_mht"))
  }
  changes <- list(
    none = function(rx) rx,
    date = function(rx) rx[, edatum := as.Date(NA)],
    missing = function(rx) rx[, fddd := NA_real_],
    below_a_day = function(rx) rx[, fddd := 0.4],
    atc = function(rx) rx[, atc := NA_character_],
    packs = function(rx) rx[, antal := 0]
  )
  # D2 leaves Divigel on the duration rule, which reads no ATC code or packs.
  expect_identical(
    vapply(changes, run, logical(1), sel = "D2"),
    c(
      none = TRUE,
      date = FALSE,
      missing = FALSE,
      below_a_day = FALSE,
      atc = TRUE,
      packs = TRUE
    )
  )
  expect_identical(
    vapply(changes, run, logical(1), sel = "A1"),
    c(
      none = TRUE,
      date = FALSE,
      missing = FALSE,
      below_a_day = TRUE,
      atc = FALSE,
      packs = FALSE
    )
  )
  # A supply below the product's minimum months gives no use.
  local <- current_rx(c("Divigel", "Provera"), 1L, c(8, 1))
  s <- suppressWarnings(lmed_toy_run_v20261218(local, 12L, "D2"))
  expect_identical(unique(s$approachpre2dup3[1:8]), "estrogen_only")
})

test_that("approach 3b combines the progestogen types after the episodes", {
  # Femoston holds dydrogesterone, and Activelle holds another progestogen.
  run <- function(products, weeks) {
    return(lmed_toy_run_v20261218(current_rx(products, weeks, 8), 24L, "D2"))
  }
  col <- "rd_approachpre2dup3b_%s_prevany"
  switched <- run(c("Femoston", "Activelle"), c(1, 11))
  multiple <- switched[[sprintf(col, "multiple")]]
  expect_identical(multiple[1:8], rep("estrogen_progesterone", 8))
  expect_identical(multiple[9:10], rep("previousany", 2))
  expect_identical(multiple[11:18], rep("estrogen_progesterone", 8))
  single <- switched[[sprintf(col, "single")]]
  expect_identical(single[11:24], rep("exclude", 14))
  # The same gap within one type is filled.
  same <- run("Femoston", c(1, 11))
  expect_identical(
    same[[sprintf(col, "single")]][1:18],
    rep("estrogen_progesterone", 18)
  )
  # Two types that start in one week conflict, although 3b combines them.
  tied <- run(c("Femoston", "Activelle"), 1)
  expect_identical(
    tied[[sprintf(col, "multiple")]][1:8],
    rep("clashingprescriptions", 8)
  )
})

test_that("the licence match trims the description and ignores its case", {
  u <- lmed_read_licence_units_v20261218()[1]
  run <- function(lnmn, produkt = u$produkt) {
    rx <- current_rx(c("Divigel", u$produkt), 1L, c(12, NA))
    new <- list(atc = u$atc, produkt = produkt, lnmn = lnmn, antal = 3)
    for (col in names(new)) {
      data.table::set(rx, 2L, col, new[[col]])
    }
    s <- suppressWarnings(lmed_toy_run_v20261218(rx, 16L, "C1"))
    return(s$approachpre2dup3[1])
  }
  progesterone <- "estrogen_progesterone_bioidentical"
  expect_identical(run(u$lnmn), progesterone)
  expect_identical(run(paste(" ", toupper(u$lnmn), " ")), progesterone)
  expect_identical(run("another description"), "estrogen_only")
  # The product name is compared as written.
  expect_identical(run(u$lnmn, toupper(u$produkt)), "estrogen_only")
})

test_that("fixed durations need a date and no amount", {
  run <- function(product, change = identity) {
    rx <- current_rx(c("Divigel", product), 1L, c(160, NA))
    change(rx)
    s <- suppressWarnings(lmed_toy_run_v20261218(rx, 160L, "D2"))
    return(s$approachpre2dup5)
  }
  # 1008 days are 144 weeks. 1680 days are 240 weeks.
  expect_identical(
    run("Jaydess"),
    rep(c("estrogen_iud", "estrogen_only"), c(144, 16))
  )
  expect_identical(run("Mirena"), rep("estrogen_iud", 160))
  expect_identical(run("Jadelle"), rep("estrogen_other_progestogen", 160))
  expect_identical(run("Provera"), rep("estrogen_only", 160))
  undated <- function(rx) rx[2, edatum := as.Date(NA)]
  expect_identical(run("Jaydess", undated), rep("estrogen_only", 160))
})

test_that("treatments that began before observation share the first week", {
  rx <- current_rx(c("Progynon", "Divigel"), c(-5, -2), 12)
  s <- lmed_toy_run_v20261218(rx, 12L, "D2")
  expect_identical(s$approachpre2dup2[1], "clashingprescriptions")
})
