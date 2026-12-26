# The two articles on add_lmed_v20261218(), read from the source tree:
# vignettes/lmed-v20261218.Rmd lists the claims of its methods text, and
# vignettes/lmed-v20261218-evidence.Rmd holds the evidence for each of them.

ar_root <- normalizePath(test_path("..", ".."), mustWork = FALSE)

# Where the tests run, by the files that R writes two folders above them. An
# installed package has Meta/package.rds, and DESCRIPTION too, so DESCRIPTION
# does not tell it from a checkout. R CMD check writes 00check.log. Every other
# place is a source tree, and there a missing article is an error.
ar_place <- function(root) {
  if (file.exists(file.path(root, "Meta", "package.rds"))) {
    return("an installed package")
  }
  if (file.exists(file.path(root, "00check.log"))) {
    return("the folder of R CMD check")
  }
  return("a source tree")
}

ar_skip_if_installed <- function() {
  place <- ar_place(ar_root)
  skip_if(
    place != "a source tree",
    paste0(
      "The tests run in ",
      place,
      ". This test reads vignettes/*.Rmd, which only the source tree holds"
    )
  )
}

ar_read <- function(name) {
  path <- file.path(ar_root, "vignettes", name)
  if (!file.exists(path)) {
    stop("The article is missing: ", path, call. = FALSE)
  }
  return(readLines(path, encoding = "UTF-8", warn = FALSE))
}

# TRUE for each line of a fenced chunk, its two fences included.
ar_in_chunk <- function(lines) {
  fence <- startsWith(lines, "```")
  return(cumsum(fence) %% 2L == 1L | fence)
}

# The six sections, in the order of the methods text, and the chunks of the
# claims of each section. Every claim names its chunks, in order.
ar_titles <- c(
  lookup = "Product lookup, categories and exclusion flags",
  pre2dup = "PRE2DUP routing, design coverage and licence dispensings",
  durations = "Durations and ISO-week boundaries",
  approaches = "Approach rules and their exceptions",
  bridging = "Bridging, competing levels and clashes",
  "former-use" = "Former use, restart and approach 3b"
)
ar_claims <- list(
  lookup = list("files", "lookup", "legend", "other", "excluded", "flag-cases"),
  pre2dup = list(
    "recommended",
    "pre2dup-columns",
    "utrogestan-provera",
    "design-coverage",
    "licence-example"
  ),
  durations = list(
    "interval-weeks",
    c("fixed", "iud-durations"),
    c("months", "durations")
  ),
  approaches = list(
    "unread",
    "grid-unread",
    "approach-4-partners",
    "approach-4-categories",
    "approach-5-levels",
    "approach-5-iud-start",
    "approach-5-iud-window",
    "approach-6-levels",
    "approach-6-switch",
    "reference-levels",
    "a7-week"
  ),
  bridging = list(
    "bridge",
    "switch",
    "partner",
    "approach-4-switch",
    "approach-4-combination",
    "approach-4-iud",
    "approach-5-iud-progestogen",
    "clash",
    "approach-4-clash",
    "route-gap"
  ),
  "former-use" = list(
    "cutoff",
    "cutoff-local",
    "two-rules",
    "to-a7",
    "approach-3b-pass"
  )
)

# One row per chunk of the evidence article: its header, its section, the
# number of its claim within the section, and its code.
ar_chunks <- function(lines) {
  in_chunk <- ar_in_chunk(lines)
  heading <- !in_chunk & grepl("^## ", lines)
  claim <- !in_chunk & startsWith(lines, "**Claim.**")
  section <- c("", sub("^.*\\{#([^}]*)\\}$", "\\1", lines[heading]))
  section_no <- cumsum(heading)
  open <- which(startsWith(lines, "```{r"))
  close <- which(lines == "```")
  return(data.table::data.table(
    header = lines[open],
    section = section[section_no[open] + 1L],
    claim = vapply(
      open,
      function(i) {
        sum(claim[seq_len(i)] & section_no[seq_len(i)] == section_no[i])
      },
      integer(1)
    ),
    code = lapply(open, function(i) {
      lines[seq_len(min(close[close > i]) - i - 1L) + i]
    })
  ))
}

# TRUE where `expr` is a stopifnot() call at the top level of a chunk, and each
# of its conditions calls a function or reads a value.
ar_is_assertion <- function(expr) {
  return(
    is.call(expr) &&
      identical(expr[[1]], as.name("stopifnot")) &&
      length(expr) > 1L &&
      all(vapply(as.list(expr)[-1], is.language, logical(1)))
  )
}

test_that("the evidence article has the six sections and their anchors", {
  ar_skip_if_installed()
  lines <- ar_read("lmed-v20261218-evidence.Rmd")
  headings <- grep("^#+ ", lines[!ar_in_chunk(lines)], value = TRUE)
  expect_identical(
    headings,
    paste0("## ", 1:6, ". ", ar_titles, " {#", names(ar_titles), "}")
  )
})

test_that("the methods article links to the six anchors", {
  ar_skip_if_installed()
  lines <- ar_read("lmed-v20261218.Rmd")
  prose <- lines[!ar_in_chunk(lines)]
  expect_identical(
    grep("lmed-v20261218-evidence.html", prose, fixed = TRUE, value = TRUE),
    paste0(
      1:6,
      ". [",
      ar_titles,
      "](lmed-v20261218-evidence.html#",
      names(ar_titles),
      ")."
    )
  )
})

test_that("each claim of the evidence article keeps its chunks", {
  ar_skip_if_installed()
  lines <- ar_read("lmed-v20261218-evidence.Rmd")
  chunks <- ar_chunks(lines)
  chunks[, label := sub("^```\\{r ([^,}]*).*$", "\\1", header)]
  expect_identical(chunks$label[1], "setup")
  in_claim <- chunks[-1]
  expect_true(all(in_claim$claim > 0L))
  # A chunk with an option could be hidden or not run.
  expect_identical(in_claim$header, paste0("```{r ", in_claim$label, "}"))
  expect_false(any(grepl("^\\s*#\\|", unlist(in_claim$code))))
  found <- lapply(split(in_claim, by = "section"), function(x) {
    unname(split(x$label, x$claim))
  })
  expect_identical(found, ar_claims)
  # A claim with no chunk leaves the list above unchanged, so count the claims.
  n_claims <- sum(startsWith(lines[!ar_in_chunk(lines)], "**Claim.**"))
  expect_identical(n_claims, sum(lengths(ar_claims)))
})

test_that("each claim of the evidence article runs an assertion that holds", {
  ar_skip_if_installed()
  chunks <- ar_chunks(ar_read("lmed-v20261218-evidence.Rmd"))
  expect_false(any(grepl("eval", unlist(chunks$code[1]), fixed = TRUE)))
  # The setup chunk attaches packages and sets knitr options. Undo both, so the
  # test files after this one start from the same state.
  attached <- search()
  options_before <- knitr::opts_chunk$get()
  withr::defer({
    knitr::opts_chunk$restore(options_before)
    for (package in setdiff(search(), attached)) {
      detach(package, character.only = TRUE)
    }
  })
  # Run the chunks in order, in one environment, as knitr does.
  env <- new.env(parent = globalenv())
  asserted <- vapply(
    chunks$code,
    function(code) {
      n <- 0L
      for (expr in parse(
        text = code,
        keep.source = FALSE,
        encoding = "UTF-8"
      )) {
        eval(expr, env)
        n <- n + ar_is_assertion(expr)
      }
      return(n)
    },
    integer(1)
  )
  by_claim <- chunks[, .(section, claim, asserted)][-1][,
    .(asserted = sum(asserted)),
    by = .(section, claim)
  ]
  expect_identical(nrow(by_claim), sum(lengths(ar_claims)))
  expect_identical(
    by_claim[asserted == 0L, paste(section, claim)],
    character(0)
  )
})
