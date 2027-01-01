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
