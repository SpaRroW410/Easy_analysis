test_that("summary_table returns a flextable for an unstratified table", {
  result <- summary_table(y = c("Sepal.Width", "Sepal.Length"), data = iris)
  expect_s3_class(result, "flextable")
})

test_that("summary_table returns a flextable when stratified with a p-value", {
  lab_y <- c(Sepal.Width = "Sepal width", Sepal.Length = "Sepal length")
  result <- summary_table(
    x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris,
    p = TRUE, ylab = lab_y, caption = "**Comparison**"
  )
  expect_s3_class(result, "flextable")
})

test_that("summary_table can return the raw gtsummary object with mean/SD", {
  result <- summary_table(
    x = "Species", y = "Sepal.Length", data = iris,
    mean = TRUE, flex = FALSE
  )
  expect_s3_class(result, "tbl_summary")
})

test_that("summary_table runs the normality-based test-selection path (3+ groups)", {
  result <- summary_table(
    x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris,
    p = TRUE, flex = FALSE
  )
  expect_s3_class(result, "tbl_summary")
})

test_that("summary_table runs the normality-based test-selection path (2 groups)", {
  iris2 <- droplevels(iris[iris$Species != "setosa", ])
  result <- summary_table(
    x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris2,
    p = TRUE, flex = FALSE
  )
  expect_s3_class(result, "tbl_summary")
})

test_that("summary_table accepts a parametric override without error", {
  result <- summary_table(
    x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris,
    p = TRUE, parametric = "Sepal.Width", flex = FALSE
  )
  expect_s3_class(result, "tbl_summary")
})

test_that("all_groups_normal requires every group to pass to call a variable normal", {
  testthat::local_mocked_bindings(
    shapiro_p_one_group = function(x, y, data, group_value) {
      p <- if (group_value == "setosa") c(a = 0.9, b = 0.01) else c(a = 0.8, b = 0.02)
      data.frame(Variable = names(p), p.value = unname(p))
    }
  )

  result <- all_groups_normal(x = "Species", y = c("a", "b"), data = iris)

  expect_true(result[["a"]])
  expect_false(result[["b"]])
})

test_that("summary_table accepts labels for only some variables", {
  result <- summary_table(
    x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris,
    ylab = c(Sepal.Width = "Sepal width")
  )
  expect_s3_class(result, "flextable")
})

test_that("summary_table handles missing values in y", {
  df <- iris
  df$Sepal.Length[c(1, 51, 101)] <- NA
  result <- summary_table(
    x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = df, p = TRUE
  )
  expect_s3_class(result, "flextable")
})

test_that("summary_table handles a factor outcome alongside a continuous one", {
  df <- iris
  df$Size <- factor(ifelse(df$Sepal.Length > 5.8, "Long", "Short"))
  result <- summary_table(
    x = "Species", y = c("Sepal.Width", "Size"), data = df, p = TRUE
  )
  expect_s3_class(result, "flextable")
})

test_that("summary_table ignores p = TRUE without a grouping variable", {
  result <- summary_table(y = "Sepal.Width", data = iris, p = TRUE)
  expect_s3_class(result, "flextable")
})

test_that("summary_table works with a NULL or empty ylab", {
  expect_s3_class(summary_table(y = "Sepal.Width", data = iris, ylab = NULL), "flextable")
  expect_s3_class(summary_table(y = "Sepal.Width", data = iris, ylab = character(0)), "flextable")
})

test_that("summary_table adds a spanning header over the group columns", {
  result <- summary_table(
    x = "Species", y = "Sepal.Length", data = iris,
    span_header = "**Species**", flex = FALSE
  )
  expect_s3_class(result, "tbl_summary")
  expect_s3_class(
    summary_table(x = "Species", y = "Sepal.Length", data = iris, span_header = "**Species**"),
    "flextable"
  )
})

test_that("summary_table accepts a spanning header without a grouping variable", {
  result <- summary_table(y = "Sepal.Length", data = iris, span_header = "**All**")
  expect_s3_class(result, "flextable")
})

test_that("summary_table reports a p-value for every test it picks", {
  iris2 <- droplevels(iris[iris$Species != "setosa", ])
  cases <- list(
    three_groups = summary_table("Species", c("Sepal.Width", "Sepal.Length"), iris,
                                 p = TRUE, flex = FALSE),
    two_groups = summary_table("Species", c("Sepal.Width", "Petal.Width"), iris2,
                               p = TRUE, flex = FALSE),
    forced = summary_table("Species", "Petal.Width", iris, p = TRUE,
                           parametric = "Petal.Width", flex = FALSE)
  )
  for (tbl in cases) {
    expect_false(anyNA(tbl$table_body$p.value[tbl$table_body$row_type == "label"]))
  }
})

test_that("the three-or-more-group parametric test is the classic one-way ANOVA", {
  tbl <- summary_table("Species", "Sepal.Width", iris, p = TRUE, parametric = "Sepal.Width",
                       flex = FALSE)
  anova_p <- summary(stats::aov(Sepal.Width ~ Species, iris))[[1]][["Pr(>F)"]][1]
  expect_equal(unname(tbl$table_body$p.value[1]), anova_p)
})

test_that("group headers show rounded percentages", {
  tbl <- summary_table("Species", "Sepal.Width", iris, flex = FALSE)
  headers <- unlist(tbl$table_styling$header$label)
  expect_true(any(grepl("N = 50 (33%)", headers, fixed = TRUE)))
})

span_headers <- function(tbl) {
  h <- tbl$table_styling$spanning_header
  unique(h$spanning_header[grepl("^stat_", h$column)])
}

test_that("a labelled group variable heads the group columns", {
  tbl <- summary_table("Species", "Sepal.Width", iris,
                       ylab = c(Species = "Iris species"), flex = FALSE)
  expect_equal(span_headers(tbl), "Iris species")
})

test_that("an explicit span_header wins over the group label", {
  tbl <- summary_table("Species", "Sepal.Width", iris, ylab = c(Species = "Iris species"),
                       span_header = "Custom", flex = FALSE)
  expect_equal(span_headers(tbl), "Custom")
})

test_that("no spanning header is added when the group variable has no label", {
  tbl <- summary_table("Species", "Sepal.Width", iris,
                       ylab = c(Sepal.Width = "Sepal width"), flex = FALSE)
  expect_length(span_headers(tbl), 0)
})
