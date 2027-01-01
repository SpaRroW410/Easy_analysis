#' Save several summary tables into one Word report
#'
#' Writes each table to a single `.docx` file, one after another, each under
#' its own heading. Use it to collect the tables of an analysis, for example
#' several calls to [summary_table()], into one document.
#'
#' @param tables A named list of tables. Each element is a `flextable` (as
#'   returned by [summary_table()] with `flex = TRUE`) or a `gtsummary` table
#'   (with `flex = FALSE`). The names are used as the section headings; an
#'   unnamed or blank element gets "Table 1", "Table 2", and so on.
#' @param path Path of the `.docx` file to write.
#'
#' @return `path`, invisibly.
#'
#' @examples
#' tables <- list(
#'   "Sepal measures" = summary_table(x = "Species", y = c("Sepal.Width", "Sepal.Length"),
#'                                    data = iris),
#'   "Petal measures" = summary_table(x = "Species", y = c("Petal.Width", "Petal.Length"),
#'                                    data = iris, p = TRUE)
#' )
#' save_report(tables, tempfile(fileext = ".docx"))
#'
#' @export
save_report <- function(tables, path) {
  if (!is.list(tables) || length(tables) == 0) {
    stop("`tables` must be a non-empty list of tables.", call. = FALSE)
  }

  titles <- names(tables) %||% rep("", length(tables))
  blank <- is.na(titles) | !nzchar(trimws(titles))
  titles[blank] <- paste("Table", which(blank))

  doc <- officer::read_docx()
  for (i in seq_along(tables)) {
    tbl <- tables[[i]]
    if (inherits(tbl, "gtsummary")) {
      tbl <- gtsummary::as_flex_table(tbl)
    }
    if (!inherits(tbl, "flextable")) {
      stop("Element ", i, " of `tables` is not a flextable or gtsummary table.", call. = FALSE)
    }
    doc <- officer::body_add_par(doc, titles[[i]], style = "heading 2")
    doc <- flextable::body_add_flextable(doc, tbl)
    doc <- officer::body_add_par(doc, "")
  }

  print(doc, target = path)
  invisible(path)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
