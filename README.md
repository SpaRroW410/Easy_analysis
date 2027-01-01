# easyanalysis

[![R-CMD-check](https://github.com/SpaRroW410/Easy_analysis/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/SpaRroW410/Easy_analysis/actions/workflows/R-CMD-check.yaml)

R helper functions for building "Table 1"-style descriptive/comparison
summary tables (via [gtsummary](https://www.danieldsjoberg.com/gtsummary/)
and [flextable](https://ardata-fr.github.io/flextable-book/)) and for
checking normality of continuous variables, aimed at clinical/research
manuscript reporting.

This package is the renovated, consolidated form of four standalone scripts
(`summary table.R` → `summary table_1.02.R`) that were iterated on directly
in the repo root between July and October 2022. See [NEWS.md](NEWS.md) for
that history and what changed in the renovation, and [ROADMAP.md](ROADMAP.md)
for where the project is headed next (an R Shiny web app built on top of
these functions).

## Installation

```r
# install.packages("devtools")
devtools::install_github("SpaRroW410/Easy_analysis")
```

## Usage

```r
library(easyanalysis)

# Unstratified summary of two continuous variables
summary_table(y = c("Sepal.Width", "Sepal.Length"), data = iris)

# Stratified by group, with custom labels, a p-value column, and a caption
lab_y <- c(Sepal.Width = "Sepal width", Sepal.Length = "Sepal length")
summary_table(
  x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris,
  p = TRUE, ylab = lab_y, caption = "**Comparison**"
)

# p = TRUE picks t.test/one-way ANOVA vs. wilcox.test/kruskal.test per variable based on
# a Shapiro-Wilk normality check across every group. Force Sepal.Width to a
# parametric test regardless of that check:
summary_table(
  x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris,
  p = TRUE, parametric = "Sepal.Width"
)

# Save several tables into one report, each under its own heading.
# The file extension picks the format: .docx, .html, .pdf (needs Chrome) or .md
save_report(
  list(
    "Sepal measures" = summary_table(x = "Species", y = c("Sepal.Width", "Sepal.Length"),
                                     data = iris, flex = FALSE),
    "Petal measures" = summary_table(x = "Species", y = c("Petal.Width", "Petal.Length"),
                                     data = iris, flex = FALSE)
  ),
  "report.docx"
)

# Check normality of each variable within the first level of a grouping variable
check_normality(x = "Species", y = c("Sepal.Width", "Sepal.Length"), data = iris)
```

See `?summary_table` and `?check_normality` for full parameter documentation.

## Web app

```r
easyanalysis::run_app()
```

Upload a `.csv`/`.xlsx`/`.xls` file, choose a group variable and outcome
variables, optionally relabel them, set the options, preview the table and download it as Word, HTML, PDF or
Markdown. To put several tables in one document, add each to the report and
download the report.

## Development status

This is an early-stage personal project. Every push runs `R CMD check` and
the `testthat` suite on Ubuntu and Windows (see the badge above). The Shiny
app's server logic is covered by `shiny::testServer()` tests.
