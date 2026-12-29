# The fictional purchases have no source records. The tests check the daily
# values against the swereg purchase trace, which has no public interface.
lmed_periods_v20261218 <- function() {
  a <- lmed_timeline_v20261218(
    day = c(0, 24, 166, 242, 347, 480, 805),
    duration = c(64.2790653272354, rep(102, 5), 35),
    join = c(
      "first",
      "duration",
      "stockpiling",
      "duration",
      "extended",
      "hospital",
      "first"
    ),
    start = c(0, 805),
    end = c(582, 840),
    weeks = 136L,
    admission = 350,
    discharge = 377
  )
  b <- lmed_timeline_v20261218(
    day = c((0:7) * 100, 810, 910, 1010),
    duration = rep(102, 11),
    join = c("first", rep("duration", 7), "merge", "duration", "duration"),
    start = 0,
    end = 1112,
    weeks = 168L,
    admission = numeric(),
    discharge = numeric()
  )
  return(lmed_draw_periods_v20261218(a, b))
}

lmed_timeline_v20261218 <- function(
  day,
  duration,
  join,
  start,
  end,
  weeks,
  admission,
  discharge
) {
  monday <- as.Date("2020-01-06")
  rx <- data.table::data.table(
    lopnr = 1L,
    edatum = monday + day,
    atc = "G03CA03",
    produkt = "Divigel\u00ae",
    lnmn = "Divigel, gel 1 mg",
    lform = "Gel",
    fddd = 28,
    antal = 1
  )
  stays <- data.table::data.table(
    lopnr = rep(1L, length(admission)),
    indatum = monday + admission,
    utdatum = monday + discharge
  )
  week <- 7L * (seq_len(weeks) - 1L)
  s <- data.table::data.table(
    id = 1L,
    isoyearweek = cstime::date_to_isoyearweek_c(monday + week)
  )
  add_lmed_v20261218(
    s,
    rx,
    stays,
    pre2dup_categories = "A1",
    create_rd = FALSE,
    verbose = FALSE
  )
  return(list(
    day = day,
    duration = duration,
    join = join,
    start = start,
    end = end,
    week = week,
    treated = week[s$approachpre2dup1 == "systemic_mht"],
    admission = admission,
    discharge = discharge
  ))
}

# The ends and middle of each brace use the same day scale as its bar.
lmed_brace_v20261218 <- function(name, from, to, label, at, depth, height) {
  u <- seq(0, 1, length.out = 17)
  x <- c(u / 5, (1.5 + u) / 5)
  y <- c(1 - (1 - u)^2, 1 + u^2) / 2
  return(grid::grobTree(
    grid::polylineGrob(
      x = grid::unit(from + (to - from) * c(x, 1 - rev(x)), "native"),
      y = 1 - (at + depth * c(y, rev(y))) / height,
      gp = grid::gpar(col = "#874112", lwd = 1.2),
      name = "curve"
    ),
    grid::textGrob(
      label,
      x = grid::unit((from + to) / 2, "native"),
      y = 1 - (at + depth + sign(depth) * 6) / height,
      gp = grid::gpar(col = "#874112", fontsize = 8),
      name = "caption"
    ),
    name = name
  ))
}

lmed_details_v20261218 <- function(a, b) {
  native <- function(v) return(grid::unit(v, "native"))
  y <- function(at) return(1 - at / 684)
  window <- function(left, right, days) {
    return(grid::viewport(
      x = left / 504,
      width = (right - left) / 504,
      just = "left",
      xscale = days
    ))
  }
  numbers <- function(days, at, labels = days) {
    return(grid::textGrob(
      labels,
      x = native(days),
      y = y(at),
      hjust = ifelse(days == 64.28, -0.18, 0.5),
      name = "ticks",
      gp = grid::gpar(col = "#163551", fontsize = 8)
    ))
  }
  bars <- function(name, day, width, at, fill) {
    return(grid::rectGrob(
      x = native(day),
      width = native(width),
      y = y(at),
      height = 7 / 684,
      just = c("left", "centre"),
      gp = grid::gpar(fill = fill, col = NA),
      name = name
    ))
  }
  blue <- "#A4C3DC"
  rust <- "#B46327"
  return(grid::gList(
    grid::grobTree(
      bars("supply", a$day[1:2], a$duration[1:2], c(283, 294), blue),
      numbers(
        c(0, 24, 64.28, 126, 166),
        c(272, 305, 283, 282, 282),
        c("0", "24", "64.28", "126", "166")
      ),
      bars("gap", 126, 40, 294, rust),
      lmed_brace_v20261218(
        "overlap",
        24,
        a$duration[1],
        "Overlap",
        278,
        -8,
        684
      ),
      lmed_brace_v20261218(
        "stock",
        126,
        166,
        "40 days to next refill",
        299,
        8,
        684
      ),
      name = "packs",
      vp = window(22, 194, c(0, 166))
    ),
    grid::grobTree(
      bars("allowance", 344, 5, 283, "#DCE4EA"),
      bars("gap", 344, 3, 283, rust),
      numbers(344:349, 297),
      lmed_brace_v20261218("extension", 344, 347, "3 days", 278, -8, 684),
      name = "extra",
      vp = window(235, 315, c(344, 349))
    ),
    grid::grobTree(
      bars("parts", c(449, 454), c(5, 26), 283, c(rust, "#E5AF78")),
      numbers(c(449, 454, 480), 297),
      lmed_brace_v20261218("hospital", 449, 480, "31 days", 278, -8, 684),
      name = "stay",
      vp = window(360, 477, c(449, 480))
    ),
    grid::grobTree(
      bars("difference", 802, b$day[9] - 802, 582, rust),
      numbers(802:810, 595),
      lmed_brace_v20261218("gap", 802, 810, "8 days", 577, -8, 684),
      name = "merge",
      vp = window(26, 207, c(802, 810))
    )
  ))
}

lmed_panel_v20261218 <- function(x, name, top) {
  native <- function(v) return(grid::unit(v, "native"))
  y <- function(v) return(1 - v / 158)
  ink <- "#163551"
  teal <- "#006F69"
  orange <- "#874112"
  reason <- c(
    first = "Starts",
    duration = "Early refill",
    stockpiling = "Refill",
    extended = "Refill",
    hospital = "Refill",
    merge = "Refill"
  )
  decision <- unname(reason[x$join])
  decision[x$join == "first" & x$day > 0] <- "Restarts"
  if (name == "history_b") {
    decision[x$join == "duration"] <- ""
  }
  color <- ifelse(x$join %in% c("first", "duration"), ink, orange)
  alternate <- (seq_along(x$day) - 1L) %% 2L
  label <- if (name == "history_b") {
    rep(23, length(x$day))
  } else {
    8 + 25 * alternate
  }
  track <- 60 + 11 * alternate
  bridge <- which(x$join %in% c("stockpiling", "extended", "hospital", "merge"))
  from <- x$day[bridge - 1] + x$duration[bridge - 1]
  bar <- function(key, left, width, at, height, fill, edge = NA) {
    return(grid::rectGrob(
      x = native(left),
      y = y(at),
      width = native(width),
      height = height / 158,
      just = c("left", "centre"),
      gp = grid::gpar(fill = fill, col = edge, lwd = 0.4),
      name = key
    ))
  }
  stay <- length(x$admission) > 0L
  offset <- if (stay) 0 else -17
  period <- 106 + offset
  week <- 124 + offset
  ticks <- seq(0, 1100, 100)
  return(grid::grobTree(
    grid::segmentsGrob(
      x0 = native(ticks),
      x1 = native(ticks),
      y0 = y(53),
      y1 = y(week + 9),
      gp = grid::gpar(col = "#D7E1E9", lwd = 0.75)
    ),
    grid::textGrob(
      c(
        "Supply",
        "per pack",
        if (stay) "Hospital",
        "Days of use",
        "Weeks of use",
        "Day"
      ),
      x = native(-25),
      y = y(c(60, 71, if (stay) 88, period, week, week + 14)),
      just = "right",
      gp = grid::gpar(col = ink, fontsize = 8.5)
    ),
    grid::textGrob(
      as.character(x$day),
      x = native(x$day),
      y = y(label),
      gp = grid::gpar(col = color, fontface = "bold", fontsize = 9.5),
      name = "day"
    ),
    grid::textGrob(
      decision,
      x = native(x$day),
      y = y(label + 10),
      hjust = ifelse(x$day == 24, 0.12, 0.5),
      gp = grid::gpar(col = color, fontsize = 8),
      name = "join"
    ),
    grid::segmentsGrob(
      x0 = native(x$day),
      x1 = native(x$day),
      y0 = y(label + ifelse(nzchar(decision), 16, 7)),
      y1 = y(track),
      gp = grid::gpar(col = color, lwd = 0.75)
    ),
    bar("duration", x$day, x$duration, track, 7, "#A4C3DC"),
    bar("bridges", from, x$day[bridge] - from, track[bridge - 1], 7, "#B46327"),
    if (stay) {
      lmed_brace_v20261218("stock", from[1], x$day[3], "40 days", 76, 6, 158)
    },
    if (stay) {
      lmed_brace_v20261218("hospital", from[3], x$day[6], "31 days", 65, 6, 158)
    },
    grid::pointsGrob(
      x = native(x$day),
      y = grid::unit(y(track), "npc"),
      pch = 16,
      size = grid::unit(1.9, "mm"),
      gp = grid::gpar(col = color)
    ),
    if (stay) {
      bar("stay", x$admission, x$discharge - x$admission + 1, 88, 8, orange)
    },
    if (stay) {
      grid::textGrob(
        "Days 350 to 377",
        x = native(388),
        y = y(90),
        just = "left",
        gp = grid::gpar(col = orange, fontsize = 8)
      )
    },
    bar("period", x$start, x$end - x$start + 1, period, 9, teal),
    if (stay) {
      grid::textGrob(
        "No use",
        x = native(694),
        y = y(period),
        gp = grid::gpar(col = ink, fontsize = 8)
      )
    },
    if (stay) {
      grid::textGrob(
        "day 583 to day 804",
        x = native(694),
        y = y(87),
        gp = grid::gpar(col = ink, fontsize = 8)
      )
    },
    if (stay) {
      grid::segmentsGrob(
        x0 = native(c(583, 805)),
        x1 = native(c(583, 805)),
        y0 = y(94),
        y1 = y(101),
        gp = grid::gpar(col = ink, lwd = 0.8)
      )
    },
    if (stay) {
      grid::segmentsGrob(
        x0 = native(583),
        x1 = native(805),
        y0 = y(97),
        y1 = y(97),
        gp = grid::gpar(col = ink, lwd = 0.8)
      )
    },
    bar("weeks", x$week, 7, week, 10, "#DCE4EA", "white"),
    bar("treated", x$treated, 7, week, 10, ink, "white"),
    grid::textGrob(
      ticks,
      x = native(ticks),
      y = y(week + 14),
      gp = grid::gpar(col = "#435E74", fontsize = 8)
    ),
    name = name,
    vp = grid::viewport(
      x = 90 / 504,
      y = 1 - top / 684,
      just = c("left", "top"),
      width = 396 / 504,
      height = 158 / 684,
      xscale = c(0, 1176)
    )
  ))
}

lmed_draw_periods_v20261218 <- function(a, b) {
  ink <- "#163551"
  text <- function(label, x, y, size = 9, bold = FALSE, col = ink) {
    return(grid::textGrob(
      label,
      x = x / 504,
      y = 1 - y / 684,
      just = "left",
      gp = grid::gpar(
        col = col,
        fontsize = size,
        fontface = if (bold) "bold" else "plain"
      )
    ))
  }
  line <- function(x, end, y, col = "#AFBBC2", width = 0.8) {
    return(grid::segmentsGrob(
      x0 = x / 504,
      x1 = end / 504,
      y0 = 1 - y / 684,
      y1 = 1 - y / 684,
      gp = grid::gpar(col = col, lwd = width, lineend = "butt")
    ))
  }
  heading <- function(y, title) {
    return(grid::grobTree(
      line(16, 488, y - 13),
      text(title, 16, y, 10.5, TRUE)
    ))
  }
  return(grid::grobTree(
    grid::rectGrob(gp = grid::gpar(fill = "white", col = NA)),
    text("PRE2DUP estimates of Divigel use (A1, approach 1)", 16, 16, 13, TRUE),
    text(
      "Day 0 is the first pack's dispensing date. Each dot marks a pack. Light blue shows its estimated supply.",
      16,
      34
    ),
    text(
      "Each pack contains 28 defined daily doses. PRE2DUP uses refill history to estimate how long it lasts.",
      16,
      47
    ),
    text(
      "Green marks days of use after PRE2DUP joins the refills. Navy marks weeks with at least one day of use.",
      16,
      60
    ),
    heading(
      88,
      "A    Fictional history with early refills, a hospital stay and a restart"
    ),
    lmed_panel_v20261218(a, "history_a", 100),
    lmed_details_v20261218(a, b),
    text(
      c("Refill on day 166", "Refill on day 347", "Refill on day 480"),
      c(16, 228, 350),
      252,
      9,
      TRUE
    ),
    text(
      c(
        "The second pack lasts to day 126. PRE2DUP",
        "checks both packs together. Their combined",
        "supply reaches the refill on day 166."
      ),
      16,
      c(327, 338, 349),
      8.5
    ),
    text(
      c(
        "Supply ends on day 344.",
        "The refill comes three days",
        "later, within the limit of",
        "five days allowed."
      ),
      228,
      c(313, 324, 335, 346),
      8.3
    ),
    text(
      c(
        "Supply ends on day 449.",
        "Five extra days and",
        "26 hospital days take the",
        "estimate to day 480."
      ),
      350,
      c(313, 324, 335, 346),
      8.5
    ),
    text(
      "Days 0 to 582 and 805 to 840 count as use. Weeks 1 to 84 and 116 to 121 show use over 136 weeks.",
      16,
      364,
      8.8
    ),
    heading(
      391,
      "B    Fictional history with two periods that PRE2DUP joins in the final step"
    ),
    text(
      "Each pack lasts an estimated 102 days. Except on day 810, refills come after 100 days, before the supply runs out.",
      16,
      405,
      8.5
    ),
    lmed_panel_v20261218(b, "history_b", 413),
    text(
      "Refill on day 810",
      16,
      554,
      9,
      TRUE
    ),

    text(
      c(
        "The first estimate ends on day 802. Seven dates lie",
        "between day 802 and the refill on day 810.",
        "The difference of eight days falls within 1% of 802 days",
        "(8.02 days). PRE2DUP therefore joins the two periods."
      ),
      238,
      c(557, 569, 581, 593),
      8.5
    ),
    text(
      "Days 0 to 1112 count as use. Weeks 1 to 159 show use over 168 weeks.",
      16,
      615,
      8.8
    ),
    line(16, 488, 630),
    grid::rectGrob(
      x = c(21, 185, 346) / 504,
      y = 1 - 646 / 684,
      width = 9 / 504,
      height = 9 / 684,
      gp = grid::gpar(fill = c("#006F69", ink, "#DCE4EA"), col = NA)
    ),
    text(
      c("Days of use", "Week with use", "Week without use"),
      c(31, 195, 356),
      646,
      9
    ),
    text(
      "Day 0 is Monday 6 January 2020. Each detail uses its own scale. Orange bars show the gaps between estimates and refills.",
      16,
      665,
      8.3
    )
  ))
}
