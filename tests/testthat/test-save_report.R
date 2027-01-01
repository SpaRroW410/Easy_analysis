docx_text <- function(path) officer::docx_summary(officer::read_docx(path))$text

test_that("save_report writes every table under its own heading", {
  path <- tempfile(fileext = ".docx")
  tables <- list(
    "Sepal measures" = summary_table("Species", "Sepal.Width", iris,
                                     ylab = c(Sepal.Width = "Sepal width")),
    "Petal measures" = summary_table("Species", "Petal.Width", iris, flex = FALSE,
                                     ylab = c(Petal.Width = "Petal width"))
  )

  expect_identical(save_report(tables, path), path)
  text <- docx_text(path)
  expect_true(all(c("Sepal measures", "Petal measures") %in% text))
  expect_true(any(grepl("Sepal width", text)))
  expect_true(any(grepl("Petal width", text)))
  expect_lt(which(text == "Sepal measures"), which(text == "Petal measures"))
})

test_that("save_report numbers tables that have no title", {
  path <- tempfile(fileext = ".docx")
  tbl <- summary_table(y = "Sepal.Width", data = iris)
  save_report(list(tbl, "Named" = tbl, tbl), path)

  text <- docx_text(path)
  expect_true(all(c("Table 1", "Named", "Table 3") %in% text))
})

test_that("save_report rejects an empty list or a non-table", {
  path <- tempfile(fileext = ".docx")
  expect_error(save_report(list(), path), "non-empty list")
  expect_error(save_report(list(a = iris), path), "not a flextable or gtsummary")
})

report_tables <- function() {
  list(
    "Sepal measures" = summary_table("Species", "Sepal.Width", iris, flex = FALSE,
                                     ylab = c(Sepal.Width = "Sepal width")),
    "Petal measures" = summary_table("Species", "Petal.Width", iris, flex = FALSE)
  )
}

test_that("save_report writes an HTML report with every heading and table", {
  path <- tempfile(fileext = ".html")
  save_report(report_tables(), path)

  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(html, "Sepal measures")
  expect_match(html, "Petal measures")
  expect_match(html, "Sepal width")
})

test_that("save_report writes a Markdown report with one pipe table per section", {
  path <- tempfile(fileext = ".md")
  save_report(report_tables(), path)

  md <- readLines(path)
  expect_equal(md[startsWith(md, "## ")], c("## Sepal measures", "## Petal measures"))
  expect_equal(sum(grepl("^\\|:?-", md)), 2)
  expect_true(any(grepl("Sepal width", md)))
})

test_that("Markdown export asks for gtsummary tables", {
  path <- tempfile(fileext = ".md")
  expect_error(save_report(list(summary_table(y = "Sepal.Width", data = iris)), path),
               "flex = FALSE")
})

test_that("save_report writes a PDF when pagedown and Chrome are available", {
  skip_if_not_installed("pagedown")
  skip_if(inherits(try(pagedown::find_chrome(), silent = TRUE), "try-error"),
          "Chrome is not available")
  # Keep Chrome's own temp files inside R's session temp dir, which R removes,
  # so R CMD check finds no leftovers.
  chrome_tmp <- file.path(tempdir(), "chrome")
  dir.create(chrome_tmp, showWarnings = FALSE)
  old_tmpdir <- Sys.getenv("TMPDIR", unset = NA)
  Sys.setenv(TMPDIR = chrome_tmp)
  on.exit({
    if (is.na(old_tmpdir)) Sys.unsetenv("TMPDIR") else Sys.setenv(TMPDIR = old_tmpdir)
    unlink(chrome_tmp, recursive = TRUE)
  }, add = TRUE)

  path <- tempfile(fileext = ".pdf")
  save_report(report_tables(), path)

  expect_true(file.size(path) > 0)
  expect_identical(readBin(path, "raw", 4), charToRaw("%PDF"))
})

test_that("save_report checks the format", {
  expect_error(save_report(report_tables(), tempfile(fileext = ".txt")), "`format` must be one of")
  expect_error(save_report(report_tables()[[1]], tempfile(fileext = ".docx")), "non-empty list")
})
