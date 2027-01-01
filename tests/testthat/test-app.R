# Drives the bundled Shiny app's server without a browser.

app_dir <- function() system.file("app", package = "easyanalysis")

iris_upload <- function() {
  path <- tempfile(fileext = ".csv")
  utils::write.csv(iris, path, row.names = FALSE)
  data.frame(name = "iris.csv", size = file.size(path), type = "text/csv", datapath = path)
}

test_that("the app builds a table from an uploaded CSV and downloads it as .docx", {
  skip_if_not_installed("shiny")
  app <- shiny::shinyAppDir(app_dir())

  shiny::testServer(app, {
    session$setInputs(file = iris_upload())
    session$setInputs(x = "Species", y = c("Sepal.Width", "Sepal.Length"), p = TRUE,
                      mean = FALSE, parametric = NULL, caption = "", span_header = "")
    session$setInputs(label_2 = "Sepal width", label_5 = "Iris species")

    expect_s3_class(table(), "gtsummary")
    expect_match(as.character(output$preview$html), "Sepal width")
    expect_match(as.character(output$preview$html), "Iris species")

    docx <- output$download
    expect_true(file.exists(docx))
    text <- officer::docx_summary(officer::read_docx(docx))$text
    expect_true(any(grepl("Sepal width", text)))
  })
})

test_that("the app shows a readable message when the table can't be built", {
  skip_if_not_installed("shiny")
  app <- shiny::shinyAppDir(app_dir())

  shiny::testServer(app, {
    session$setInputs(file = iris_upload())
    session$setInputs(x = "Species", y = "Nope", p = FALSE, mean = FALSE,
                      parametric = NULL, caption = "", span_header = "")
    expect_error(table(), "Could not build the table")
  })
})

test_that("the app rejects unsupported uploads with a readable message", {
  skip_if_not_installed("shiny")
  app <- shiny::shinyAppDir(app_dir())
  path <- tempfile(fileext = ".txt")
  writeLines("a,b", path)

  shiny::testServer(app, {
    session$setInputs(file = data.frame(name = "x.txt", size = 4, type = "text/plain",
                                        datapath = path))
    expect_error(data(), "Unsupported file type")
  })
})

test_that("the app collects several tables into one report", {
  skip_if_not_installed("shiny")
  app <- shiny::shinyAppDir(app_dir())

  shiny::testServer(app, {
    session$setInputs(file = iris_upload())
    session$setInputs(x = "Species", y = "Sepal.Width", p = FALSE, mean = FALSE,
                      parametric = NULL, caption = "", span_header = "")
    session$setInputs(section_title = "Sepal table", add_to_report = 1)

    session$setInputs(y = "Petal.Width", section_title = "")
    session$setInputs(add_to_report = 2)
    expect_equal(names(report()), c("Sepal table", "Table 2"))

    session$setInputs(y = "Petal.Length")
    session$setInputs(add_to_report = 3, remove_last = 1)
    expect_equal(names(report()), c("Sepal table", "Table 2"))

    text <- officer::docx_summary(officer::read_docx(output$download_report))$text
    expect_true(all(c("Sepal table", "Table 2") %in% text))
    expect_true(any(grepl("Petal.Width", text)))
  })
})

test_that("the app downloads the table and the report in every text format", {
  skip_if_not_installed("shiny")
  app <- shiny::shinyAppDir(app_dir())

  shiny::testServer(app, {
    session$setInputs(file = iris_upload())
    session$setInputs(x = "Species", y = "Sepal.Width", p = FALSE, mean = FALSE,
                      parametric = NULL, caption = "", span_header = "")
    session$setInputs(section_title = "Sepal table", add_to_report = 1)

    session$setInputs(format = "html")
    expect_match(paste(readLines(output$download), collapse = "\n"), "Sepal.Width")
    expect_match(paste(readLines(output$download_report), collapse = "\n"), "Sepal table")

    session$setInputs(format = "md")
    md <- readLines(output$download_report)
    expect_true("## Sepal table" %in% md)
    expect_true(any(grepl("^\\|", md)))
  })
})
