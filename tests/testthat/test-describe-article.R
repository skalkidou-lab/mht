test_that("the article prints the PRE2DUP description for the worked selection", {
  root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
  skip_if(
    file.exists(file.path(root, "Meta", "package.rds")) ||
      file.exists(file.path(root, "00check.log")),
    "The source tree holds the article and its executable checks"
  )
  src <- file.path(root, "vignettes", "lmed-v20261218.Rmd")
  attached <- search()
  withr::defer({
    for (package in setdiff(search(), attached)) {
      detach(package, character.only = TRUE)
    }
  })
  folder <- withr::local_tempdir()
  withr::local_dir(folder)
  knitr::knit(
    src,
    output = "article.md",
    quiet = TRUE,
    envir = new.env(parent = globalenv())
  )
  lines <- readLines("article.md", encoding = "UTF-8")
  text <- paste(lines, collapse = "\n")
  x <- describe_lmed_v20261218(
    c(paste0("approachpre2dup", 1:6), "rd_approachpre2dup1_single_prev3y"),
    setdiff(lmed_categories_v20261206, c("D2", "D3", "E1"))
  )
  expect_identical(grep("^> ", lines, value = TRUE), paste(">", x$methods_text))
  for (tab in list(x$variables, x$tables$categories)) {
    expect_true(grepl(knitr::kable(tab, format = "html"), text, fixed = TRUE))
  }
  for (i in seq_len(nrow(x$references))) {
    expect_true(grepl(x$references$citation[i], text, fixed = TRUE))
    expect_true(grepl(x$references$url[i], text, fixed = TRUE))
  }
})
