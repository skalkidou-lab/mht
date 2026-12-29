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
#'   * `figures$periods` is a grid grob for two fictional A1 histories, independent of the selection.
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
  ref <- reference_levels_v20261105[paste0("approach", sub("b", "", ids))]
  label <- paste0("Approach ", ids, " (", meaning[ids], ")")
  method <- rep("Weekly treatment level in the category table.", length(ids))
  rd <- startsWith(columns, "rd_")
  variant <- ifelse(grepl("_single_", columns), "single", "multiple")
  former <- ifelse(endsWith(columns, "prev3y"), "previous3y", "previousany")
  label[rd] <- paste(label[rd], variant[rd], former[rd], sep = ", ")
  restart <- ifelse(
    variant == "single",
    "assigns exclude from restart.",
    "reclassifies at restart."
  )
  threshold <- ifelse(
    former == "previous3y",
    paste("after at least", minimum, "weeks, otherwise exclude."),
    "after any episode."
  )
  method[rd] <- paste(
    "The",
    variant[rd],
    "variant",
    restart[rd],
    "Former use is",
    former[rd],
    threshold[rd]
  )
  return(data.table::data.table(
    variable = columns,
    label = label,
    source = "Swedish Prescribed Drug Register (LMED) and hospital stays for PRE2DUP",
    definition = paste0(
      "See level_",
      ids,
      " for treatment combinations. The reference is ",
      ref,
      ". Competing levels that start in the same week give clashingprescriptions."
    ),
    method = method
  ))
}

lmed_methods_v20261218 <- function(columns, selected) {
  rules <- lmed_read_product_rules_v20261105()
  days <- function(product) {
    return(rules$fddd_fixed[match(product, rules$preparatnamn)])
  }
  values <- list(
    previous = "previous3y",
    classifier = "add_lmed_v20261218",
    version = as.character(utils::packageVersion("mht")),
    extension = 5L,
    hospital = 30L,
    month = 28L,
    bridge = 4L,
    minimum = 156L,
    jaydess = days("Jaydess"),
    jadelle = days("Jadelle"),
    unit = unique(lmed_read_licence_units_v20261218()$unit_ddd),
    categories = toString(setdiff(selected, "D4"))
  )
  ids <- lmed_column_ids_v20261218(columns)
  exceptions <- intersect(c("4", "5"), ids)
  if (length(exceptions)) {
    values$exceptions <- paste("approach", exceptions, collapse = " and ")
  }
  templates <- c(
    paste(
      "The {classifier} function in mht {version} classifies weekly menopausal hormone therapy (MHT) from the Swedish Prescribed Drug Register (Socialstyrelsen).",
      "Products are classified by name. D4 has no product. G1 contributes no exposure.",
      "A dagger (\u2020) marks products that set ri_mht_excluded_product. The classifier excludes nobody on this flag."
    ),
    paste(
      if (length(selected) <= 5L) {
        "PRE2DUP estimates periods for {categories}."
      } else {
        "PRE2DUP supplies periods where marked in the table."
      },
      "It uses purchase history and package parameters (Tanskanen et al. 2015, Vattulainen et al. 2026).",
      "The general G03 parameters apply to unmatched packages.",
      "Consecutive purchases join if the first supply plus {extension} days reaches the next purchase.",
      "Stockpiled supply and up to {hospital} hospital days can extend use."
    ),
    lmed_duration_text_v20261218(selected),
    paste(
      "Any day of use counts towards its ISO week.",
      "Gaps up to {bridge} weeks within a level count as continued use (Nielsen et al. 2008).",
      "Other gaps end the episode.",
      "The most recent start takes precedence. Competing levels that start in the same week give clashingprescriptions until the episode ends."
    ),
    lmed_approach_text_v20261218(ids),
    lmed_restart_text_v20261218(columns)
  )
  return(list(templates = templates, values = values))
}

lmed_duration_text_v20261218 <- function(selected) {
  return(paste(
    c(
      if ("C1" %in% selected) {
        paste(
          "Imputation of oral 100 mg progesterone in C1 requires missing fddd and positive antal. It also requires a licence table match on atc, produkt and trimmed lower-case lnmn.",
          "Any positive pack count then gives one licence unit of {unit} defined daily doses."
        )
      },
      "Fixed durations are {jaydess} days for Jaydess and {jadelle} days for Jadelle and the other E1 products.",
      if (!"D2" %in% selected) {
        "D2 uses the dispensed amount in defined daily doses, rounded to whole days."
      },
      if (
        !all(
          setdiff(lmed_categories_v20261206, c("D2", "D3", "D4", "E1")) %in%
            selected
        )
      ) {
        "Other duration rules use rounded defined daily doses as days."
      },
      if (!all(c("C1", "C3", "C4", "C5") %in% selected)) {
        "Some progestogens use whole {month}-day months with product-specific minimum doses and durations."
      },
      "Outside PRE2DUP, overlapping supplies within a category merge without carryover."
    ),
    collapse = " "
  ))
}

lmed_approach_text_v20261218 <- function(ids) {
  return(paste(
    c(
      "Tibolone has its own level.",
      if ("1" %in% ids) "Approach 1 identifies oral or transdermal MHT.",
      if ("2" %in% ids) "Approach 2 separates oral and transdermal oestrogen.",
      if ("3" %in% ids) {
        "Approach 3 distinguishes progesterone or dydrogesterone from other progestogens."
      },
      if ("3b" %in% ids) {
        "Approach 3b combines the progestogen types of approach 3."
      },
      if ("4" %in% ids) "Approach 4 separates routes for combined treatment.",
      if ("5" %in% ids) "Approach 5 distinguishes intrauterine levonorgestrel.",
      if ("6" %in% ids) {
        "Approach 6 adds local MHT, which yields to concurrent systemic treatment or tibolone."
      },

      if ("3" %in% ids) {
        "Approach 3 groups Prolutex (C2) with other progestogens."
      },
      if (any(ids %in% c("4", "5"))) {
        "Oestrogen with Prolutex (C2) gives the reference level in {exceptions}."
      }
    ),
    collapse = " "
  ))
}

lmed_restart_text_v20261218 <- function(columns) {
  if (!any(startsWith(columns, "rd_"))) {
    return(NULL)
  }
  return(paste(
    c(
      if (any(endsWith(columns, "prev3y"))) {
        "After at least {minimum} weeks of treatment, subsequent untreated weeks become {previous}. Shorter episodes give exclude during nonuse."
      },
      if (any(endsWith(columns, "prevany"))) {
        "The any-duration rule gives previousany after any episode."
      },
      if (any(grepl("_single_", columns))) {
        "The single variant assigns exclude from the second initiation onwards."
      },
      if (any(grepl("_multiple_", columns))) {
        "The multiple variant reclassifies treatment and former use at each new episode."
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
