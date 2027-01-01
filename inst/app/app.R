# Shiny app for easyanalysis. Launch with easyanalysis::run_app().

library(shiny)

options(shiny.maxRequestSize = 30 * 1024^2)

no_group <- ".none"

`%||%` <- function(a, b) if (is.null(a)) b else a

ui <- fluidPage(
  titlePanel("easyanalysis: summary tables"),
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Dataset (.csv, .xlsx, .xls)",
                accept = c(".csv", ".xlsx", ".xls")),
      selectInput("x", "Group variable", choices = c("None (overall table)" = no_group)),
      selectizeInput("y", "Outcome variables", choices = NULL, multiple = TRUE),
      uiOutput("label_inputs"),
      checkboxInput("mean", "Summarize continuous variables as mean ± SD", FALSE),
      checkboxInput("p", "Add p-values", FALSE),
      conditionalPanel(
        sprintf("input.p && input.x != '%s'", no_group),
        selectizeInput("parametric", "Always use a parametric test for",
                       choices = NULL, multiple = TRUE),
        helpText("By default each continuous variable's test is chosen from a",
                 "Shapiro-Wilk normality check across groups.")
      ),
      textInput("caption", "Caption (optional)"),
      textInput("span_header", "Spanning header (optional)"),
      radioButtons("format", "Download format",
                   choices = c("Word" = "docx", "HTML" = "html", "PDF" = "pdf",
                               "Markdown" = "md"),
                   inline = TRUE),
      downloadButton("download", "Download this table"),
      hr(),
      h4("Report"),
      textInput("section_title", "Section title (optional)"),
      actionButton("add_to_report", "Add this table to the report"),
      uiOutput("report_contents"),
      actionButton("remove_last", "Remove last table"),
      downloadButton("download_report", "Download report")
    ),
    mainPanel(
      uiOutput("preview")
    )
  )
)

server <- function(input, output, session) {
  # read_dataset() is internal to the package, so reach it explicitly.
  data <- reactive({
    req(input$file)
    tryCatch(
      easyanalysis:::read_dataset(input$file$datapath, input$file$name),
      error = function(e) validate(need(FALSE, conditionMessage(e)))
    )
  })

  group_var <- reactive({
    if (is.null(input$x) || input$x == no_group) NULL else input$x
  })

  observeEvent(data(), {
    updateSelectInput(session, "x",
      choices = c("None (overall table)" = no_group, names(data())),
      selected = no_group
    )
  })

  observeEvent(list(data(), input$x), {
    y_choices <- setdiff(names(data()), group_var())
    updateSelectizeInput(session, "y",
      choices = y_choices,
      selected = intersect(input$y, y_choices),
      server = TRUE
    )
  })

  observeEvent(list(data(), input$y), {
    numeric_y <- Filter(function(v) is.numeric(data()[[v]]), input$y)
    updateSelectizeInput(session, "parametric",
      choices = numeric_y,
      selected = intersect(input$parametric, numeric_y)
    )
  })

  # Label boxes use index-based ids so unusual column names are safe.
  label_id <- function(var) paste0("label_", match(var, names(data())))

  label_vars <- reactive(c(group_var(), input$y))

  output$label_inputs <- renderUI({
    vars <- label_vars()
    req(length(vars) > 0)
    tagList(
      tags$label("Variable labels (optional)"),
      lapply(vars, function(v) {
        id <- label_id(v)
        textInput(id, label = v, value = isolate(input[[id]]) %||% "", placeholder = v)
      })
    )
  })

  labels <- reactive({
    vars <- label_vars()
    values <- vapply(vars, function(v) input[[label_id(v)]] %||% "", character(1))
    easyanalysis:::collect_labels(vars, values)
  })

  table <- reactive({
    df <- data()
    req(length(input$y) > 0)
    x <- group_var()

    tryCatch(
      easyanalysis::summary_table(
        x = x,
        y = input$y,
        data = df,
        ylab = labels(),
        p = isTRUE(input$p) && !is.null(x),
        caption = input$caption,
        span_header = if (nzchar(input$span_header)) input$span_header else NULL,
        mean = isTRUE(input$mean),
        parametric = input$parametric,
        flex = FALSE
      ),
      error = function(e) {
        validate(need(FALSE, paste("Could not build the table:", conditionMessage(e))))
      }
    )
  })

  output$preview <- renderUI({
    flextable::htmltools_value(easyanalysis:::as_report_flextable(table()))
  })

  format <- reactive(input$format %||% "docx")

  # Writes through save_report(); an error (e.g. no Chrome for PDF) is shown
  # to the user before the download fails.
  save_tables <- function(tables, file) {
    tryCatch(
      easyanalysis::save_report(tables, file, format = format()),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = NULL)
        stop(e)
      }
    )
  }

  output$download <- downloadHandler(
    filename = function() paste0("summary_table_", Sys.Date(), ".", format()),
    content = function(file) {
      title <- trimws(input$section_title %||% "")
      save_tables(stats::setNames(list(table()), if (nzchar(title)) title else "Summary table"),
                  file)
    }
  )

  # Tables collected for the multi-table report, named by section title.
  report <- reactiveVal(list())

  observeEvent(input$add_to_report, {
    tables <- report()
    title <- trimws(input$section_title %||% "")
    if (!nzchar(title)) title <- paste("Table", length(tables) + 1)
    tables[[length(tables) + 1]] <- table()
    names(tables)[length(tables)] <- title
    report(tables)
    updateTextInput(session, "section_title", value = "")
  })

  observeEvent(input$remove_last, {
    tables <- report()
    if (length(tables) > 0) report(tables[-length(tables)])
  })

  output$report_contents <- renderUI({
    tables <- report()
    if (length(tables) == 0) {
      return(helpText("No tables added yet."))
    }
    tags$ol(lapply(names(tables), tags$li))
  })

  output$download_report <- downloadHandler(
    filename = function() paste0("report_", Sys.Date(), ".", format()),
    content = function(file) {
      validate(need(length(report()) > 0, "Add at least one table to the report first."))
      save_tables(report(), file)
    }
  )
}

shinyApp(ui, server)
