#' Describe the PRE2DUP exposures of add_lmed_v20261218()
#'
#' Return the definitions of the requested weekly exposures.
#' The description uses the supplied settings and does not verify a study run.
#'
#' @param columns Distinct PRE2DUP column names in the desired order.
#'   Use `approachpre2dup1` through `approachpre2dup6` or their `rd_` variants.
#'   Approach 3b has only `rd_` variants.
#' @param pre2dup_categories The category codes supplied to [add_lmed_v20261218()].
#'   At least one code MUST represent a product. D4 has no product.
#'   D3 and E1 MUST retain their fixed durations.
#' @return A list with the classifier name, package version and distinct category
#'   codes in input order. The list also contains these elements.
#'   * `variables` gives one row per column.
#'   * `tables$categories` gives the products, periods and requested treatment levels.
#'   * `figures$periods` is a grid grob for one fictional A1 history, independent of the selection.
#'   * `methods_text` gives the methods paragraphs.
#'   * `references` gives the citations and URLs in order of first use.
#' @seealso [lmed_category_table_v20261218()] and `vignette("lmed-v20261218")`.
#' @examples
#' x <- describe_lmed_v20261218("rd_approachpre2dup3b_single_prev3y", "A1")
#' x$variables
#' # Use a portrait page so the labels fit.
#' path <- tempfile(fileext = ".pdf")
#' grDevices::pdf(path, width = 7, height = 9.5)
#' grid::grid.draw(x$figures$periods)
#' invisible(grDevices::dev.off())
#' unlink(path)
#' @md
#' @export
describe_lmed_v20261218 <- function(columns, pre2dup_categories) {
  if (missing(columns)) {
    stop("Supply PRE2DUP columns from add_lmed_v20261218", call. = FALSE)
  }
  ids <- lmed_column_ids_v20261218(columns)
  selected <- lmed_check_pre2dup_categories_v20261206(
    pre2dup_categories,
    is_missing = missing(pre2dup_categories)
  )
  if (!any(selected != "D4")) {
    stop(
      "pre2dup_categories must include a category with a product",
      call. = FALSE
    )
  }
  approaches <- intersect(c("1", "2", "3", "3b", "4", "5", "6"), ids)
  tab <- lmed_category_table_v20261218(selected, approaches = approaches)
  if ("5" %in% ids) {
    i <- which(tab$category %in% c("A1", "A2", "A6"))
    data.table::set(
      tab,
      i,
      "level_5",
      gsub(": oestrogen with ", ": ", tab$level_5[i], fixed = TRUE)
    )
  }
  p <- lmed_methods_v20261218(columns, selected)
  text <- vapply(
    p$templates,
    function(t) {
      return(as.character(glue::glue_data(p$values, t)))
    },
    character(1),
    USE.NAMES = FALSE
  )
  return(list(
    classifier = p$values$classifier,
    package_version = p$values$version,
    pre2dup_categories = selected,
    variables = lmed_variables_v20261218(columns, ids, p$values$minimum),
    tables = list(categories = tab),
    figures = list(periods = lmed_periods_v20261218()),
    methods_text = text,
    references = lmed_references_v20261218()
  ))
}

lmed_column_ids_v20261218 <- function(columns) {
  msg <- "Supply distinct PRE2DUP column names from add_lmed_v20261218"
  if (!is.character(columns) || !is.null(dim(columns)) || !length(columns)) {
    stop(msg, call. = FALSE)
  }
  ok <- grepl("^approachpre2dup[1-6]$", columns) |
    grepl(
      "^rd_approachpre2dup([1-6]|3b)_(single|multiple)_(prev3y|prevany)$",
      columns
    )
  bad <- columns[!ok | duplicated(columns)]
  if (length(bad)) {
    stop(
      msg,
      ". Invalid names: ",
      toString(encodeString(bad, quote = '"')),
      call. = FALSE
    )
  }
  return(sub("_.*", "", sub("^(rd_)?approachpre2dup", "", columns)))
}

lmed_variables_v20261218 <- function(columns, ids, minimum) {
  meaning <- c(
    "systemic MHT",
    "route of oestrogen",
    "type of progestogen",
    "progestogen types combined",
    "route and progestogen type",
    "progestogen type with intrauterine levonorgestrel separate",
    "systemic and local MHT"
  )
  names(meaning) <- c("1", "2", "3", "3b", "4", "5", "6")
  label <- paste0("Approach ", ids, " (", meaning[ids], ")")
  rd <- startsWith(columns, "rd_")
  first <- grepl("_single_", columns)
  long <- endsWith(columns, "prev3y")
  label[rd] <- paste0(
    label[rd],
    ifelse(first[rd], ", first episode only", ", every episode"),
    ifelse(
      long[rd],
      paste(", former use after", minimum, "weeks"),
      ", former use after any episode"
    )
  )
  # Approaches 1 to 5 count a week with local MHT alone as untreated.
  definition <- paste0(
    "The category table gives the treatments of approach ",
    ids,
    ". The reference is ",
    ifelse(rd, "weeks before the first treatment", "weeks without treatment"),
    ifelse(ids == "6", "", ", including weeks with local MHT alone"),
    ". Conflicting prescriptions form a separate level."
  )
  method <- rep(
    "After gap filling, each week has the treatment with the latest observed start.",
    length(ids)
  )
  restart <- ifelse(
    first,
    "Weeks from a second episode onwards are marked for exclusion.",
    "Each new episode is classified by its treatment."
  )
  former <- ifelse(
    long,
    paste(
      "Former use follows an episode of at least",
      minimum,
      "weeks. Untreated weeks after a shorter one are marked for exclusion."
    ),
    "Former use follows an episode of any length."
  )
  method[rd] <- paste(restart[rd], former[rd])
  return(data.table::data.table(
    variable = columns,
    label = label,
    source = "Swedish Prescribed Drug Register (LMED) and hospital stays for PRE2DUP",
    definition = definition,
    method = method
  ))
}

# The categories that can change a treatment level of the described columns.
lmed_used_categories_v20261218 <- function(ids) {
  rules <- lmed_read_approach_rules_v20261105()
  used <- lapply(unique(ids), function(id) {
    return(lapply(lmed_table_rules_v20261207(rules, id), function(r) {
      return(c(r$includes, r$excludes))
    }))
  })
  return(unique(unlist(used)))
}

lmed_methods_v20261218 <- function(columns, selected) {
  rules <- lmed_read_product_rules_v20261105()
  days <- function(product) {
    return(rules$fddd_fixed[match(product, rules$preparatnamn)])
  }
  values <- list(
    classifier = "add_lmed_v20261218",
    version = as.character(utils::packageVersion("mht")),
    extension = 5L,
    hospital = 30L,
    bridge = 4L,
    minimum = 156L,
    jaydess = days("Jaydess"),
    jadelle = days("Jadelle"),
    unit = unique(lmed_read_licence_units_v20261218()$unit_ddd)
  )
  ids <- lmed_column_ids_v20261218(columns)
  exceptions <- intersect(c("4", "5"), ids)
  if (length(exceptions)) {
    values$exceptions <- paste(
      if (length(exceptions) > 1L) "approaches" else "approach",
      paste(exceptions, collapse = " and ")
    )
  }
  used <- lmed_used_categories_v20261218(ids)
  templates <- c(
    paste(
      "The function {classifier} (R package mht {version}) classifies weekly menopausal hormone therapy (MHT) by product name from the Swedish Prescribed Drug Register (Socialstyrelsen).",
      "Products with a dagger (\u2020) in the category table flag women without excluding them."
    ),
    paste(
      "PRE2DUP estimates use for categories so marked in the table (Tanskanen et al. 2015, Vattulainen et al. 2026).",
      "It uses purchase history and duration limits for each package or, if absent, ATC group G03.",
      "Consecutive purchases join if the first supply plus {extension} days reaches the second.",
      "Stockpiled supply and up to {hospital} hospital days can extend use."
    ),
    lmed_duration_text_v20261218(selected, used),
    paste(
      "One day of use counts as the whole ISO week.",
      "Gaps up to {bridge} weeks within a treatment level count as continued use (Nielsen et al. 2008).",
      "Other untreated gaps end the episode.",
      "After gap filling, the level with the latest observed start applies.",
      "If levels share that start, the woman has conflicting prescriptions until her next untreated week."
    ),
    lmed_approach_text_v20261218(ids),
    lmed_restart_text_v20261218(columns)
  )
  return(list(templates = templates, values = values))
}

lmed_duration_text_v20261218 <- function(selected, used) {
  # The categories that follow the duration rule. D3 and E1 always do.
  rule <- setdiff(used, selected)
  fixed <- intersect(rule, lmed_iud_categories_v20261206)
  amount <- setdiff(rule, fixed)
  months <- intersect(amount, c("C1", "C3", "C4", "C5"))
  return(paste(
    c(
      if ("C1" %in% intersect(selected, used)) {
        c(
          "Oral 100 mg progesterone under licence without an amount counts as one pack of {unit} defined daily doses.",
          "The pack count must be positive, and ATC code, name and trimmed lower-case description must match the licence list."
        )
      },
      # The classifier supplies the fixed durations before it screens amounts.
      if (length(fixed)) {
        "Jadelle and levonorgestrel intrauterine systems count for {jadelle} days (Jaydess {jaydess}), whatever the amount."
      },
      if (length(amount)) {
        paste(
          if (length(fixed)) "Other categories" else "Categories",
          "outside PRE2DUP use the dispensed defined daily doses, rounded to whole days, and drop amounts that are missing or give none."
        )
      },
      if (length(months)) {
        "The mht article on this function gives the monthly rule for some progestogens."
      },
      if (length(rule)) {
        "Outside PRE2DUP, overlap within a category adds no days."
      },
      "Undated dispensings are dropped, as are other PRE2DUP dispensings without an ATC code, positive amount or pack count."
    ),
    collapse = " "
  ))
}

lmed_approach_text_v20261218 <- function(ids) {
  return(paste(
    c(
      "Tibolone is a separate level.",
      if (all(ids == "6")) {
        "Local MHT is vaginal oestrogen, vaginal prasterone or oral oestriol."
      } else {
        paste0(
          "Local MHT alone (vaginal oestrogen or prasterone, or oral oestriol) counts as untreated",
          if ("6" %in% ids) " except in approach 6",
          "."
        )
      },
      if ("1" %in% ids) "Approach 1 identifies systemic MHT.",
      if ("2" %in% ids) "Approach 2 separates oral and transdermal oestrogen.",
      if (any(ids %in% c("3", "3b"))) {
        "Approach 3 separates progesterone or dydrogesterone from other progestogens, including Prolutex."
      },
      if ("3b" %in% ids) {
        "Approach 3b combines both types after gaps, competing levels and episodes are resolved."
      },
      if ("4" %in% ids) {
        "Approach 4 separates combined treatment by route and progestogen type."
      },
      if ("5" %in% ids) {
        "Approach 5 separates progestogen types and intrauterine levonorgestrel."
      },
      if ("6" %in% ids) {
        "Approach 6 adds local MHT in weeks without systemic MHT or tibolone."
      },
      if (any(ids %in% c("4", "5"))) {
        "In {exceptions}, oestrogen with only Prolutex counts as untreated."
      }
    ),
    collapse = " "
  ))
}

lmed_restart_text_v20261218 <- function(columns) {
  rd <- columns[startsWith(columns, "rd_")]
  if (!length(rd)) {
    return(NULL)
  }
  long <- unique(endsWith(rd, "prev3y"))
  first <- unique(grepl("_single_", rd))
  # A rule that differs between the columns stands with each variable.
  mixed <- c(
    if (length(long) > 1L) "former use",
    if (length(first) > 1L) "a second episode"
  )
  return(paste(
    c(
      if (identical(long, TRUE)) {
        "Untreated weeks are former use after an episode of at least {minimum} weeks, and are marked for exclusion after a shorter one."
      },
      if (identical(long, FALSE)) {
        "Untreated weeks are former use after an episode of any length."
      },
      if (identical(first, TRUE)) {
        "Weeks from a second episode onwards are marked for exclusion."
      },
      if (identical(first, FALSE)) {
        "Each new episode is classified by its treatment."
      },
      if (length(mixed)) {
        paste0(
          "The table of variables gives the rule of each variable for ",
          paste(mixed, collapse = " and "),
          "."
        )
      }
    ),
    collapse = " "
  ))
}

lmed_references_v20261218 <- function() {
  return(data.table::data.table(
    citation = c(
      "Socialstyrelsen. National Prescribed Drug Register. 2024.",
      paste(
        "Tanskanen A, Taipale H, Koponen M, et al. From prescription drug purchases to drug use periods:",
        "a second generation method (PRE2DUP). BMC Medical Informatics and Decision Making. 2015;15:21."
      ),
      paste(
        "Vattulainen P, Tanskanen A, Taipale H. PRE2DUP-R, advanced, open science method to estimate drug use periods for pharmacoepidemiology.",
        "International Journal of Medical Informatics. 2026;212:106344."
      ),
      paste(
        "Nielsen LH, L\u00f8kkegaard E, Andreasen AH, Keiding N. Using prescription registries to define continuous drug use:",
        "how to fill gaps between prescriptions. Pharmacoepidemiol Drug Saf. 2008;17(4):384-8."
      )
    ),
    url = c(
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
  ))
}
