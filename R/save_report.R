#' Save several summary tables into one report
#'
#' Writes each table to a single file, one after another, each under its own
#' heading. Use it to collect the tables of an analysis, for example several
#' calls to [summary_table()], into one document.
#'
#' @param tables A named list of tables. Each element is a `gtsummary` table
#'   (from [summary_table()] with `flex = FALSE`) or a `flextable` (with
#'   `flex = TRUE`, the default). The names are used as the section headings;
#'   an unnamed or blank element gets "Table 1", "Table 2", and so on.
#' @param path Path of the file to write.
#' @param format One of `"docx"` (Word), `"html"`, `"pdf"` or `"md"`
#'   (Markdown). Defaults to the extension of `path`.
#'
#' @details
#' PDF is made by printing the HTML report with Chrome or Chromium, through the
#' `pagedown` package; both must be installed. Markdown needs `gtsummary`
#' tables (`flex = FALSE`), and Markdown tables cannot show spanning headers
#' or footnotes, so those are left out.
#'
#' @return `path`, invisibly.
#'
#' @examples
#' tables <- list(
#'   "Sepal measures" = summary_table(x = "Species", y = c("Sepal.Width", "Sepal.Length"),
#'                                    data = iris, flex = FALSE),
#'   "Petal measures" = summary_table(x = "Species", y = c("Petal.Width", "Petal.Length"),
#'                                    data = iris, p = TRUE, flex = FALSE)
#' )
#' save_report(tables, tempfile(fileext = ".docx"))
#' save_report(tables, tempfile(fileext = ".html"))
#' save_report(tables, tempfile(fileext = ".md"))
#'
#' @export
save_report <- function(tables, path, format = tolower(tools::file_ext(path))) {
  if (!is.list(tables) || inherits(tables, c("gtsummary", "flextable")) || length(tables) == 0) {
    stop("`tables` must be a non-empty list of tables.", call. = FALSE)
  }
  formats <- c("docx", "html", "pdf", "md")
  if (!(length(format) == 1 && format %in% formats)) {
    stop("`format` must be one of ", paste0('"', formats, '"', collapse = ", "), ".",
         call. = FALSE)
  }

  titles <- names(tables) %||% rep("", length(tables))
  blank <- is.na(titles) | !nzchar(trimws(titles))
  titles[blank] <- paste("Table", which(blank))

  switch(format,
    docx = write_docx_report(tables, titles, path),
    html = write_html_report(tables, titles, path),
    pdf = write_pdf_report(tables, titles, path),
    md = write_md_report(tables, titles, path)
  )
  invisible(path)
}

#' Convert one report table to a styled flextable
#'
#' @param tbl A `gtsummary` table or a `flextable`.
#' @param i Its position in the report, for the error message.
#' @return A `flextable`.
#' @keywords internal
#' @noRd
as_report_flextable <- function(tbl, i = 1) {
  if (inherits(tbl, "gtsummary")) {
    return(flextable::theme_box(gtsummary::as_flex_table(tbl)))
  }
  if (inherits(tbl, "flextable")) {
    return(tbl)
  }
  stop("Element ", i, " of `tables` is not a flextable or gtsummary table.", call. = FALSE)
}

write_docx_report <- function(tables, titles, path) {
  doc <- officer::read_docx()
  for (i in seq_along(tables)) {
    doc <- officer::body_add_par(doc, titles[[i]], style = "heading 2")
    doc <- flextable::body_add_flextable(doc, as_report_flextable(tables[[i]], i))
    doc <- officer::body_add_par(doc, "")
  }
  print(doc, target = path)
}

write_html_report <- function(tables, titles, path) {
  flextables <- Map(as_report_flextable, tables, seq_along(tables))
  names(flextables) <- titles
  flextable::save_as_html(values = flextables, path = path, title = "Report")
}

write_pdf_report <- function(tables, titles, path) {
  if (!requireNamespace("pagedown", quietly = TRUE)) {
    stop("PDF export needs the 'pagedown' package: install.packages(\"pagedown\").",
         call. = FALSE)
  }
  html <- tempfile(fileext = ".html")
  on.exit(unlink(html), add = TRUE)
  write_html_report(tables, titles, html)
  tryCatch(
    pagedown::chrome_print(html, output = path, verbose = 0,
                           extra_args = c("--disable-gpu", "--no-sandbox")),
    error = function(e) {
      stop("PDF export needs Chrome or Chromium installed (", conditionMessage(e), ")",
           call. = FALSE)
    }
  )
}

write_md_report <- function(tables, titles, path) {
  lines <- character(0)
  for (i in seq_along(tables)) {
    if (!inherits(tables[[i]], "gtsummary")) {
      stop("Markdown export needs gtsummary tables: use summary_table(..., flex = FALSE) ",
           "(element ", i, " is not one).", call. = FALSE)
    }
    kable <- gtsummary::as_kable(tables[[i]], format = "pipe")
    lines <- c(lines, paste("##", titles[[i]]), "", as.character(kable), "")
  }
  writeLines(lines, path)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
