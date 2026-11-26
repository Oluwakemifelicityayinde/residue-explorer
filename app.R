library(shiny)
library(dplyr)
library(ggplot2)

source("functions.R")

teal  <- "#2F7F7B"
cream <- "#FFFCF7"
blush <- "#A64D69"
sun   <- "#8A6600"

status_levels  <- c("Within limits",
                    "Flagged for investigation",
                    "Removed by analyst")
status_colours <- setNames(c("#009E73", "#D55E00", "#595959"), status_levels)
status_shapes  <- setNames(c(16, 17, 4), status_levels)

ug <- "µg"

app_css <- "
body {
  background-color: #FFFCF7;
  color: #2F7F7B;
  font-family: Nunito, 'Segoe UI', Arial, sans-serif;
}
h1, h2, h3, h4 { color: #2F7F7B; }
h2 { font-size: 22px; margin-top: 25px; }

.app-header {
  background-color: #2F7F7B;
  margin: 0 -15px 20px -15px;
  padding: 15px 25px;
}
.app-header h1 { color: #FFFFFF; margin: 0; font-weight: 700; }

.well {
  background-color: #A64D69;
  border-color: #A64D69;
  color: #FFFFFF;
}
.well h2 { font-size: 18px; color: #FFFFFF; }
.well label, .well p, .well .help-block, .well .checkbox label,
.well .shiny-output-error-validation { color: #FFFFFF; }

.form-control, .selectize-input, .selectize-dropdown, .table,
::placeholder { color: #2F7F7B; }

.btn-default, .btn-file {
  background-color: #8A6600;
  border: 2px solid #FFFFFF;
  color: #FFFFFF;
}
.btn-default:hover, .btn-default:focus,
.btn-file:hover, .btn-file:focus {
  background-color: #6E5200;
  color: #FFFFFF;
}

.shiny-output-error-validation { color: #2F7F7B; font-weight: 600; }

:focus-visible { outline: 3px solid #2F7F7B; outline-offset: 2px; }
.well :focus-visible { outline-color: #FFFFFF; }
"

ui <- fluidPage(
  title = "Residue Explorer - ThinTin Toy Traders",
  lang = "en",
  tags$head(tags$style(HTML(app_css))),

  div(class = "app-header", h1("Residue Explorer")),

  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Upload results file (CSV)",
                accept = c(".csv", "text/csv")),
      selectInput("product", "Product", choices = NULL),
      dateRangeInput("dates", "Date range", format = "dd/mm/yyyy"),

      h2("Investigation limits"),
      numericInput("single", paste0("Single result above (", ug, ")"),
                   value = 140, min = 0),
      numericInput("run_thr", paste0("Run of results above (", ug, ")"),
                   value = 70, min = 0),
      numericInput("run_len", "Run length (results in a row)",
                   value = 3, min = 1, step = 1),

      h2("Remove flagged points"),
      p("Tick a flagged point to remove it from the zero count, density plot",
        "and p-value. Untick it to put it back."),
      uiOutput("remove_ui")
    ),

    mainPanel(
      textOutput("intro"),

      h2("Summary"),
      div(`aria-live` = "polite", tableOutput("summary_table")),

      h2("Results over time"),
      p("Click a point to show its date and row number in the table below."),
      plotOutput("time_plot", click = "plot_click", height = "450px"),
      downloadButton("dl_time", "Download plot (PNG)"),

      h2("Points selected on the plot"),
      tableOutput("clicked_table"),
      actionButton("clear_clicked", "Clear selected points"),

      h2("Density of positive results"),
      plotOutput("density_plot", height = "380px"),
      downloadButton("dl_density", "Download plot (PNG)")
    )
  )
)

server <- function(input, output, session) {

  raw_data <- reactive({
    req(input$file)

    df <- tryCatch(
      read.csv(input$file$datapath, check.names = FALSE,
               stringsAsFactors = FALSE, na.strings = c("", "NA")),
      error = function(e) NULL
    )
    validate(
      need(!is.null(df), "The file could not be read. Please upload a CSV file."),
      need(ncol(df) >= 2,
           "The file needs a date column followed by at least one product column.")
    )

    dates <- as.Date(df[[1]],
                     tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d"),
                     optional = TRUE)
    validate(need(!anyNA(dates),
                  "Some dates in the first column could not be read (expected e.g. 2026-01-31)."))
    df[[1]] <- dates
    names(df)[1] <- "date"

    df$file_row <- seq_len(nrow(df)) + 1
    df
  })

  product_cols <- reactive({
    df <- raw_data()
    cols <- setdiff(names(df), c("date", "file_row"))
    cols[vapply(df[cols], function(x) is.numeric(x) && any(!is.na(x)), logical(1))]
  })

  observe({
    cols <- product_cols()
    updateSelectInput(session, "product", choices = cols, selected = cols[1])
    df <- raw_data()
    updateDateRangeInput(session, "dates",
                         start = min(df$date), end = max(df$date),
                         min = min(df$date), max = max(df$date))
  }) |>
    bindEvent(raw_data())

  output$intro <- renderText({
    if (is.null(input$file)) "Upload a results file to begin." else ""
  })

  product_data_all <- reactive({
    req(input$product %in% product_cols())
    df <- raw_data()
    data.frame(date = df$date,
               file_row = df$file_row,
               value = df[[input$product]]) |>
      filter(!is.na(value)) |>
      arrange(date)
  })

  limits_ok <- reactive({
    validate(
      need(!is.na(input$single), "Enter a number for the single-result limit."),
      need(!is.na(input$run_thr), "Enter a number for the run limit."),
      need(!is.na(input$run_len) && input$run_len >= 1 &&
             input$run_len == round(input$run_len),
           "The run length must be a whole number of 1 or more.")
    )
    TRUE
  })

  flagged_data <- reactive({
    limits_ok()
    d <- product_data_all()
    d$flagged <- flag_points(d$value,
                             run_threshold = input$run_thr,
                             run_length = input$run_len,
                             single_threshold = input$single)
    d
  })

  removed_rows <- reactiveVal(integer(0))
  clicked_rows <- reactiveVal(integer(0))

  observe({
    removed_rows(integer(0))
    clicked_rows(integer(0))
  }) |>
    bindEvent(input$file, input$product)

  in_range <- reactive({
    req(length(input$dates) == 2, !anyNA(input$dates))
    validate(need(input$dates[1] <= input$dates[2],
                  "The start date must be before the end date."))
    flagged_data() |>
      filter(date >= input$dates[1], date <= input$dates[2])
  })

  plot_data <- reactive({
    d <- in_range()
    validate(need(nrow(d) > 0,
                  "There are no results for this product in the selected date range."))
    d$status <- ifelse(d$flagged & d$file_row %in% removed_rows(), status_levels[3],
                       ifelse(d$flagged, status_levels[2], status_levels[1]))
    d$status <- factor(d$status, levels = status_levels)
    d
  })

  analysis_data <- reactive({
    plot_data() |> filter(status != status_levels[3])
  })

  output$remove_ui <- renderUI({
    d <- in_range() |> filter(flagged)
    if (nrow(d) == 0) return(p("No points are flagged in this date range."))
    checkboxGroupInput(
      "remove", "Remove from analysis:",
      choiceNames = paste0(format(d$date, "%d/%m/%Y"), " (row ", d$file_row,
                           "): ", d$value, " ", ug),
      choiceValues = d$file_row,
      selected = intersect(isolate(removed_rows()), d$file_row)
    )
  })

  observe({
    visible <- in_range()$file_row[in_range()$flagged]
    chosen <- as.integer(input$remove)
    removed_rows(union(setdiff(removed_rows(), visible), chosen))
  }) |>
    bindEvent(input$remove, ignoreNULL = FALSE, ignoreInit = TRUE)

  observe({
    hit <- nearPoints(plot_data(), input$plot_click,
                      xvar = "date", yvar = "value",
                      threshold = 10, maxpoints = 1)
    if (nrow(hit) > 0) clicked_rows(union(clicked_rows(), hit$file_row))
  }) |>
    bindEvent(input$plot_click)

  observe(clicked_rows(integer(0))) |>
    bindEvent(input$clear_clicked)

  output$clicked_table <- renderTable({
    validate(need(length(clicked_rows()) > 0,
                  "Click a point on the plot to see its date and row number here."))
    plot_data() |>
      filter(file_row %in% clicked_rows()) |>
      transmute(Date = format(date, "%d/%m/%Y"),
                `Row in uploaded file` = file_row,
                `Residue (µg)` = value,
                Status = as.character(status))
  })

  output$summary_table <- renderTable({
    d <- plot_data()
    a <- analysis_data()
    positive <- a$value[a$value > 0]

    p_value <- if (length(positive) >= 8) {
      tryCatch(format.pval(ad_pvalue(positive), digits = 3, eps = 1e-4),
               error = function(e) "Could not be calculated")
    } else {
      "Not available (needs at least 8 positive results)"
    }

    data.frame(
      Measure = c("Results in date range",
                  "Points flagged for investigation",
                  "Flagged points removed",
                  "Results used in analysis",
                  "Results with exactly zero residue",
                  "Results with positive residue",
                  "Anderson-Darling p-value (positive results)"),
      Value = c(nrow(d),
                sum(d$flagged),
                sum(d$status == status_levels[3]),
                nrow(a),
                sum(a$value == 0),
                length(positive),
                p_value)
    )
  })

  time_plot <- reactive({
    d <- plot_data()
    ggplot(d, aes(x = date, y = value)) +
      geom_line(colour = "grey70") +
      geom_hline(yintercept = input$run_thr, linetype = "dashed", colour = teal) +
      geom_hline(yintercept = input$single, linetype = "dotted", colour = teal,
                 linewidth = 1) +
      geom_point(aes(colour = status, shape = status), size = 3.5) +
      scale_colour_manual(values = status_colours, drop = FALSE, name = NULL) +
      scale_shape_manual(values = status_shapes, drop = FALSE, name = NULL) +
      labs(title = paste0(input$product, ": residue results, ",
                          format(input$dates[1], "%d/%m/%Y"), " to ",
                          format(input$dates[2], "%d/%m/%Y")),
           subtitle = paste0("Dashed line: run limit (", input$run_len,
                             " or more in a row above ", input$run_thr, " ", ug,
                             ").  Dotted line: single-result limit (",
                             input$single, " ", ug, ")."),
           x = "Date", y = paste0("Residue (", ug, " per part)")) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom",
            text = element_text(colour = teal),
            axis.text = element_text(colour = teal),
            plot.background = element_rect(fill = "white", colour = NA))
  })

  output$time_plot <- renderPlot(time_plot(), alt = reactive({
    d <- plot_data()
    paste0("Plot of ", nrow(d), " residue results for ", input$product,
           " over time, ranging from ", min(d$value), " to ", max(d$value),
           " micrograms per part. ", sum(d$status == status_levels[2]),
           " points are flagged for investigation and ",
           sum(d$status == status_levels[3]), " flagged points are removed.")
  }))

  density_plot <- reactive({
    positive <- analysis_data() |> filter(value > 0)
    validate(need(nrow(positive) >= 2,
                  "At least 2 positive results are needed for a density plot."))
    ggplot(positive, aes(x = value)) +
      geom_density(fill = teal, alpha = 0.3, colour = teal, linewidth = 1) +
      geom_rug(colour = teal) +
      labs(title = paste0(input$product, ": density of positive results (n = ",
                          nrow(positive), ")"),
           x = paste0("Residue (", ug, " per part)"), y = "Density") +
      theme_minimal(base_size = 14) +
      theme(text = element_text(colour = teal),
            axis.text = element_text(colour = teal),
            plot.background = element_rect(fill = "white", colour = NA))
  })

  output$density_plot <- renderPlot(density_plot(), alt = reactive({
    positive <- analysis_data()$value[analysis_data()$value > 0]
    if (length(positive) < 2) return("No density plot: too few positive results.")
    paste0("Density plot of ", length(positive), " positive residue results for ",
           input$product, ", ranging from ", min(positive), " to ",
           max(positive), " micrograms per part.")
  }))

  output$dl_time <- downloadHandler(
    filename = function() {
      paste0("residue_over_time_", input$product, "_", input$dates[1],
             "_to_", input$dates[2], ".png")
    },
    content = function(file) {
      ggsave(file, plot = time_plot(), device = "png",
             width = 9, height = 5, dpi = 300, bg = "white")
    }
  )

  output$dl_density <- downloadHandler(
    filename = function() {
      paste0("residue_density_", input$product, "_", input$dates[1],
             "_to_", input$dates[2], ".png")
    },
    content = function(file) {
      ggsave(file, plot = density_plot(), device = "png",
             width = 8, height = 5, dpi = 300, bg = "white")
    }
  )
}

shinyApp(ui = ui, server = server)
