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
  return(lmed_draw_periods_v20261218(a))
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
lmed_brace_v20261218 <- function(name, from, to, label, at, depth) {
  u <- seq(0, 1, length.out = 17)
  x <- c(u / 5, (1.5 + u) / 5)
  y <- c(1 - (1 - u)^2, 1 + u^2) / 2
  return(grid::grobTree(
    grid::polylineGrob(
      x = grid::unit(from + (to - from) * c(x, 1 - rev(x)), "native"),
      y = 1 - (at + depth * c(y, rev(y))) / 684,
      gp = grid::gpar(col = "#874112", lwd = 1.2),
      name = "curve"
    ),
    grid::textGrob(
      label,
      x = grid::unit((from + to) / 2, "native"),
      y = 1 - (at + depth + sign(depth) * 6) / 684,
      gp = grid::gpar(col = "#874112", fontsize = 8),
      name = "caption"
    ),
    name = name
  ))
}

lmed_panel_v20261218 <- function(x) {
  native <- function(v) return(grid::unit(v, "native"))
  y <- function(v) return(1 - v / 684)
  ink <- "#163551"
  orange <- "#B46327"
  reason <- c(
    first = "Starts",
    duration = "Early refill",
    stockpiling = "Refill",
    extended = "Refill",
    hospital = "Refill"
  )
  decision <- unname(reason[x$join])
  decision[x$join == "first" & x$day > 0] <- "Restarts"
  track <- 157 + 13 * ((seq_along(x$day) - 1L) %% 2L)
  bridge <- which(x$join %in% c("stockpiling", "extended", "hospital"))
  from <- x$day[bridge - 1] + x$duration[bridge - 1]
  title <- function(key, label, at) {
    return(grid::textGrob(
      label,
      x = native(-208),
      y = y(at),
      just = "left",
      gp = grid::gpar(col = ink, fontsize = 9),
      name = key
    ))
  }
  bar <- function(key, left, width, at, height, fill, edge = NA) {
    return(grid::rectGrob(
      x = native(left),
      y = y(at),
      width = native(width),
      height = height / 684,
      just = c("left", "centre"),
      gp = grid::gpar(fill = fill, col = edge, lwd = 0.4),
      name = key
    ))
  }
  ticks <- seq(0, 900, 100)
  return(grid::grobTree(
    title("event_title", "Pack dispensed", 120),
    grid::textGrob(
      decision,
      x = native(x$day),
      y = y(106),
      hjust = c(1, 0.08, 0.8, 0.45, 0.5, 0.5, 0.5),
      gp = grid::gpar(col = ink, fontsize = 8.5),
      name = "join"
    ),
    grid::textGrob(
      as.character(x$day),
      hjust = c(1, 0, rep(0.5, 5)),
      x = native(x$day),
      y = y(120),
      gp = grid::gpar(col = ink, fontface = "bold", fontsize = 9.5),
      name = "day"
    ),
    grid::pointsGrob(
      x = native(x$day),
      y = grid::unit(rep(y(132), length(x$day)), "npc"),
      pch = 16,
      size = grid::unit(2.4, "mm"),
      gp = grid::gpar(col = ink),
      name = "dispensing"
    ),
    title("supply_title", "Supply per pack", 163.5),
    bar("duration", x$day, x$duration, track, 10, "#A4C3DC"),
    title("gap_title", "Time from end of\nsupply to refill", 205),
    bar("bridges", from, x$day[bridge] - from, 197, 9, orange),
    lmed_brace_v20261218("stock", from[1], x$day[3], "40 days", 204, 7),
    lmed_brace_v20261218("hospital", from[3], x$day[6], "31 days", 204, 7),
    grid::textGrob(
      "3 days",
      x = native((from[2] + x$day[5]) / 2),
      y = y(217),
      gp = grid::gpar(col = "#874112", fontsize = 8),
      name = "extension"
    ),
    title("stay_title", "Hospital stay", 245),
    bar("stay", x$admission, x$discharge - x$admission + 1, 245, 12, "#695379"),
    grid::textGrob(
      "Days 350 to 377",
      x = native(392),
      y = y(245),
      just = "left",
      gp = grid::gpar(col = "#695379", fontsize = 9),
      name = "stay_label"
    ),
    title("period_title", "Days of use", 279),
    bar("period", x$start, x$end - x$start + 1, 279, 22, "#006F69"),
    grid::textGrob(
      "No use\nday 583 to day 804",
      x = native(694),
      y = y(279),
      gp = grid::gpar(col = ink, fontsize = 8.5),
      name = "pause"
    ),
    title("week_title", "Weeks of use", 312),
    bar("weeks", x$week, 7, 312, 15, "#DCE4EA", "white"),
    bar("treated", x$treated, 7, 312, 15, ink, "white"),
    title("day_title", "Day", 337),
    grid::segmentsGrob(
      x0 = native(ticks),
      x1 = native(ticks),
      y0 = y(321),
      y1 = y(327),
      gp = grid::gpar(col = ink, lwd = 0.8)
    ),
    grid::textGrob(
      ticks,
      x = native(ticks),
      y = y(337),
      gp = grid::gpar(col = ink, fontsize = 8.5)
    ),
    name = "history",
    vp = grid::viewport(
      x = 101 / 504,
      just = "left",
      width = 380 / 504,
      xscale = c(0, 952)
    )
  ))
}

lmed_details_v20261218 <- function(a) {
  native <- function(v) return(grid::unit(v, "native"))
  y <- function(at) return(1 - at / 684)
  window <- function(days) {
    return(grid::viewport(
      x = 28 / 504,
      width = 192 / 504,
      just = "left",
      xscale = days
    ))
  }
  numbers <- function(days, at, labels = days) {
    return(grid::textGrob(
      labels,
      x = native(days),
      y = y(at),
      name = "ticks",
      gp = grid::gpar(col = "#163551", fontsize = 8.5)
    ))
  }
  bars <- function(name, day, width, at, fill) {
    return(grid::rectGrob(
      x = native(day),
      width = native(width),
      y = y(at),
      height = 10 / 684,
      just = c("left", "centre"),
      gp = grid::gpar(fill = fill, col = NA),
      name = name
    ))
  }
  rust <- "#B46327"
  return(grid::gList(
    grid::grobTree(
      bars("supply", a$day[1:2], a$duration[1:2], c(457, 474), "#A4C3DC"),
      numbers(
        c(0, 24, 64.28, 126, 166),
        c(441, 489, 489, 457, 457),
        c("0", "24", "64.28", "126", "166")
      ),
      bars("gap", 126, 40, 474, rust),
      lmed_brace_v20261218("overlap", 24, a$duration[1], "Overlap", 449, -8),
      lmed_brace_v20261218("stock", 126, 166, "40 days to next refill", 482, 8),
      name = "packs",
      vp = window(c(0, 166))
    ),
    grid::grobTree(
      bars("allowance", 344, 5, 556, "#DCE4EA"),
      bars("gap", 344, 3, 556, rust),
      numbers(344:349, 573),
      lmed_brace_v20261218("extension", 344, 347, "3 days", 548, -8),
      name = "extra",
      vp = window(c(344, 349))
    ),
    grid::grobTree(
      bars("parts", c(449, 454), c(5, 26), 639, c(rust, "#E5AF78")),
      numbers(c(449, 454, 480), 656),
      lmed_brace_v20261218("hospital", 449, 480, "31 days", 631, -8),
      name = "stay",
      vp = window(c(449, 480))
    )
  ))
}

lmed_draw_periods_v20261218 <- function(a) {
  ink <- "#163551"
  text <- function(label, x, y, size = 9, bold = FALSE) {
    return(grid::textGrob(
      label,
      x = x / 504,
      y = 1 - y / 684,
      just = "left",
      gp = grid::gpar(
        col = ink,
        fontsize = size,
        fontface = if (bold) "bold" else "plain"
      )
    ))
  }
  return(grid::grobTree(
    grid::rectGrob(gp = grid::gpar(fill = "white", col = NA)),
    text("PRE2DUP estimates of Divigel use (A1, approach 1)", 18, 21, 14, TRUE),
    text(
      "Fictional history. Day 0 is the first pack's dispensing date, Monday 6 January 2020.",
      18,
      42,
      10
    ),
    text(
      "Each dot marks a pack of 28 defined daily doses. Light blue shows the supply estimated from refill history.",
      18,
      58
    ),
    text(
      "Green marks days of use. A week counts as use if it includes at least one day of use.",
      18,
      72
    ),
    grid::segmentsGrob(
      x0 = 18 / 504,
      x1 = 486 / 504,
      y0 = 1 - c(87, 393, 512, 595) / 684,
      y1 = 1 - c(87, 393, 512, 595) / 684,
      gp = grid::gpar(col = "#C4CFD8", lwd = 0.8)
    ),
    lmed_panel_v20261218(a),
    grid::rectGrob(
      x = c(106, 236) / 504,
      y = 1 - 357 / 684,
      width = 9 / 504,
      height = 9 / 684,
      gp = grid::gpar(fill = c(ink, "#DCE4EA"), col = NA)
    ),
    text(c("Week with use", "Week without use"), c(116, 246), 357),
    text(
      "Days 0 to 582 and 805 to 840 count as use. Weeks 1 to 84 and 116 to 121 show use over 136 weeks.",
      18,
      378
    ),
    text("Enlarged intervals", 18, 410, 11, TRUE),
    text(
      "Each view has its own day scale. Orange shows the time to the next refill.",
      132,
      410
    ),
    lmed_details_v20261218(a),
    text(
      c("Refill on day 166", "Refill on day 347", "Refill on day 480"),
      257,
      c(438, 532, 615),
      10,
      TRUE
    ),
    text(
      c(
        "The second pack lasts to day 126. The packs",
        "overlap, so PRE2DUP checks both packs together.",
        "The estimate reaches the refill on day 166."
      ),
      257,
      c(455, 468, 481)
    ),
    text(
      c(
        "Supply ends on day 344. The refill comes three days",
        "later, within the five days allowed. PRE2DUP counts",
        "the intervening days as use."
      ),
      257,
      c(549, 562, 575)
    ),
    text(
      c(
        "Supply ends on day 449. PRE2DUP adds five days",
        "and credits 26 hospital days. The estimate then",
        "reaches the refill on day 480."
      ),
      257,
      c(632, 645, 658)
    )
  ))
}
