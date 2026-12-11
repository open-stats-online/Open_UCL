# OPEN UCL ##############################################################
# R/mod_trenda.R
#
# "Trend Analysis" tab. Upload a CSV of repeat-sampling data, run a
# Mann-Kendall trend test per id/analyte combination, review the plots,
# and generate a PDF report (via TrendReportRev10.Rmd).
#
# This is a self-contained Shiny module: mod_trenda_ui() builds this
# tab's UI, mod_trenda_server() runs this tab's logic, wired together in
# app.R with a single shared id ("trenda").


# Mann-Kendall trend test for one id/analyte, returned as a one-row list.
# Fewer than 4 results: the test is not run (Aziz et al. need at least 4)
# and every value is NA. A test that fails for any other reason also gives NA.
mk_summary <- function(result) {
  empty <- list(z = NA_real_, p = NA_real_, S = NA_real_, varS = NA_real_, tau = NA_real_)
  if (length(result) < 4) {
    return(empty)
  }
  tryCatch({
    m <- mk.test(result, alternative = "two.sided", continuity = TRUE)
    list(
      z = unname(m$statistic[["z"]]),
      p = unname(m$p.value),
      S = unname(m$estimates[["S"]]),
      varS = unname(m$estimates[["varS"]]),
      tau = unname(m$estimates[["tau"]])
    )
  }, error = function(e) empty)
}

# The trend result, following Aziz et al. (see Trend_IH.md)
trend_result <- function(n, S, p, cov) {
  case_when(
    n < 4 ~ "TOO FEW RESULTS (n < 4)",
    S > 0 & p < 0.05 ~ "INCREASING",
    S < 0 & p < 0.05 ~ "DECREASING",
    S > 0 & p < 2 * 0.05 ~ "PROBABLY INCREASING",
    S < 0 & p < 2 * 0.05 ~ "PROBABLY DECREASING",
    S > 0 & p >= 2 * 0.05 ~ "NO CLEAR TREND",
    S <= 0 & p >= 2 * 0.05 & cov >= 1 ~ "NO CLEAR TREND",
    S <= 0 & p >= 2 * 0.05 & cov < 1 ~ "STABLE",
    S == 0 & p < 0.05 ~ "STABLE Case not covered by Aziz et al.", # This case is not captured by Aziz et al.
    S == 0 & p < 2 * 0.05 ~ "NO CLEAR TREND Case not covered by Aziz et al.", # This case is not captured by Aziz et al.
    S == 0 & is.nan(p) ~ "STABLE", # Catches the situation where all measurements are identical and p is an invalid calculation (NaN)
    TRUE ~ "LOGIC ERROR"
  )
}

# The two trend plots for one id/analyte
trend_plot_conc <- function(d) {
  ggplot(d, aes(date, result)) +
    geom_point() +
    geom_line() +
    geom_smooth(method = "loess", formula = y ~ x, colour = "blue", linewidth = 1, se = FALSE) +
    geom_smooth(method = "lm", formula = y ~ x, colour = "red", linewidth = 1, linetype = "dashed", se = TRUE) +
    theme_linedraw() +
    labs(title = "Concentration Over Time", subtitle = "LOWESS & Linear Trend Line & 95% Limits", x = "Date", y = "Concentration")
}
trend_plot_cumulative <- function(d) {
  d$cumulative <- cumsum(d$result)
  ggplot(d, aes(date, cumulative)) +
    geom_point() +
    geom_line() +
    geom_smooth(method = "loess", formula = y ~ x, colour = "blue", linewidth = 1, se = FALSE) +
    theme_linedraw() +
    labs(title = "Cumulative Concentration", subtitle = "LOWESS Trend Line", x = "Date", y = "Concentration")
}

# UI ----------------------------------------------------------------------
mod_trenda_ui <- function(id) {
  ns <- NS(id)

  # navset_card_tab() (bslib) replaces shinydashboard fluidRow(tabBox(...))
  navset_card_tab(
    id = ns("tabset_trend"),

    nav_panel("Trend Analysis", {
      sidebarLayout(
        sidebarPanel(
          textInput(
            ns("title_trend"),
            tags$b("Enter a title in box below:"),
            value = "Groundwater Trend Data"
          ),

          tags$b("Data Upload : "),

          HTML('<br>Data file must be comma separated value (csv).
            Less than symbols are ok ND is not.<br>
            <br>
            The expected layout:<p>
            Refer to Instructions and Help tab for details on the data format
            needed for trend analyses. Only CSV files will work.
            </p>'),

          fileInput(ns("file1_trend"), "", accept = ".csv"),

          tags$b("Non Detect : "),
          br(),
          radioButtons(
            ns("btn1_trend"),
            "",
            c(
              "Assume zero" = "zero",
              "Half of Detection Limit" = "half",
              "Detection Limit Value" = "same"
            ),
            selected = "same"
          ),
          br(),

          actionButton(ns("go_trend"), "Apply & Calculate"),
          br(),
          br(),
          uiOutput(ns("id_trend")),
          uiOutput(ns("analyte_trend")),
          br(),
          br(),
          tags$b("Data Review Panel: "),
          withSpinner(dataTableOutput(ns("contents_trend")))
        ),

        mainPanel(
          span(textOutput(ns("title_trend_out")), style = "font-weight:bold;font-size:20px;text-align: left"),
          div(textOutput(ns("value1_trend")), style = "color:red;font-weight:bold;font-size:20px;text-align: left"),
          div(textOutput(ns("value2_trend")), style = "color:red;font-weight:bold;font-size:20px;text-align: left"),
          # Warning about dates that could not be read
          uiOutput(ns("date_warning")),
          fluidRow(
            column(6, uiOutput(ns("column1_trend")))
          ),
          br(),
          withSpinner(plotOutput(ns("plot_trend"))),
          br(),
          br(),
          uiOutput(ns("btn2_trend")),
          uiOutput(ns("click1_trend"))
        )
      )
    }),

    nav_panel(
      "Instructions and Help",
      withMathJax(includeMarkdown("Trend_IH.md"))
    )
  )
}


# SERVER --------------------------------------------------------------------
mod_trenda_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    values <- reactiveValues(df_data_trend = NULL)

    # Read in the uploaded data file from the trend analysis tab (CSV only)
    observeEvent(input$file1_trend, {
      # Clear the results of any earlier file
      values$org_data_trend <- NULL
      values$df_l_trend <- NULL
      values$KTT <- NULL
      values$plot_data <- NULL
      values$date_msg <- NULL

      data <- tryCatch(read_data_file(input$file1_trend$datapath, allowed = "csv"), error = function(e) {
        showNotification(paste("The file could not be read:", conditionMessage(e)), duration = 10, type = "error")
        NULL
      })
      if (is.null(data)) {
        showNotification("Please upload a data file in csv format.", duration = 10, type = "message")
        return()
      }
      values$org_data_trend <- data
    })

    output$title_trend_out <- renderText({
      req(values$df_l_trend)
      input$title_trend
    })

    # Calculate all the stats when the "apply and calculate" button is pressed
    observeEvent(input$go_trend, {
      # Do nothing except give a message if no file has been loaded yet
      if (is.null(input$file1_trend) || is.null(values$org_data_trend)) {
        showNotification("Please upload a data file in csv format.", duration = 10, type = "message")
        return()
      }

      # Tidy the column headers. Column 1 is the date, column 2 is the id, and
      # every column after that is an analyte. Headers are trimmed of stray
      # spaces/tabs and an optional "analyte " prefix is removed, so files in the
      # old format ("analyte benzene") and the new format ("benzene") both work.
      df_trend <- values$org_data_trend
      if (ncol(df_trend) < 3) {
        showNotification("The data file needs a date column, an id column and at least one analyte column.", duration = 10, type = "message")
        return()
      }
      hdr <- trimws(names(df_trend))
      hdr <- trimws(sub("^analyte[[:space:]]+", "", hdr, ignore.case = TRUE))
      hdr[1:2] <- c("date", "id")
      names(df_trend) <- make.unique(hdr)
      analyte_cols <- names(df_trend)[-(1:2)]

      # Convert values in accordance with the selected method for managing non detects
      df_trend <- df_trend %>%
        mutate(across(all_of(analyte_cols), ~ convert_nd(.x, input$btn1_trend)))

      # Dates (dd/mm/yyyy). A CSV date already read as a date (e.g. 2011-08-01)
      # is kept. Rows whose date cannot be read are left out, with a warning.
      raw_date <- df_trend$date
      if (inherits(raw_date, c("Date", "POSIXt"))) {
        parsed <- as.Date(raw_date)
      } else {
        parsed <- dmy(as.character(raw_date), quiet = TRUE)
      }
      bad <- which(is.na(parsed))
      if (length(bad) > 0) {
        shown <- head(bad, 5)
        msg <- sprintf(
          "%d row(s) have a date that could not be read (dates must be dd/mm/yyyy) and were left out. Data row(s): %s%s.",
          length(bad),
          paste0(shown, " (\"", ifelse(is.na(raw_date[shown]), "blank", as.character(raw_date[shown])), "\")", collapse = ", "),
          if (length(bad) > 5) ", ..." else ""
        )
        showNotification(msg, duration = 20, type = "warning")
        values$date_msg <- msg
      } else {
        values$date_msg <- NULL
      }
      df_trend$date <- parsed
      df_trend <- df_trend[!is.na(df_trend$date), , drop = FALSE]

      # Collate the data. Convert submitted format to format that Kendall test likes
      df_l_trend <- df_trend %>%
        mutate(id = as.character(id)) %>%
        pivot_longer(
          cols = all_of(analyte_cols),
          names_to = "analyte",
          values_to = "result",
          values_drop_na = TRUE
        ) %>%
        # Make sure results are in date order
        arrange(date)

      if (nrow(df_l_trend) == 0) {
        showNotification("No results could be read from the file.", duration = 10, type = "error")
        return()
      }

      values$KTT <- df_l_trend %>%
        group_by(id, analyte) %>%
        summarise(
          n = n(),
          mk = list(mk_summary(result)),
          mean = mean(result),
          sd = sd(result),
          .groups = "drop"
        ) %>%
        mutate(
          z = map_dbl(mk, "z"),
          p = map_dbl(mk, "p"),
          S = map_dbl(mk, "S"),
          varS = map_dbl(mk, "varS"),
          tau = map_dbl(mk, "tau"),
          cov = sd / mean,
          results = trend_result(n, S, p, cov)
        ) %>%
        select(id, analyte, n, z, p, S, varS, tau, mean, sd, cov, results)

      values$plot_data <- df_l_trend %>%
        group_by(id, analyte) %>%
        summarise(
          plot1 = list(trend_plot_conc(pick(date, result))),
          plot2 = list(trend_plot_cumulative(pick(date, result))),
          .groups = "drop"
        )

      values$df_l_trend <- df_l_trend
    })

    # The results for the chosen id and analyte (NULL if that id has no such analyte)
    display_KTT <- reactive({
      req(values$KTT, input$id_trend, input$analyte_trend)
      values$KTT %>%
        filter(id == input$id_trend & analyte == input$analyte_trend) %>%
        select(-id, -analyte)
    })

    output$date_warning <- renderUI({
      req(values$date_msg)
      div(style = "color: #8a5300; margin: 6px 0 10px 0;", paste("Note:", values$date_msg))
    })

    output$plot_trend <- renderPlot({
      req(values$plot_data, input$id_trend, input$analyte_trend)
      sel <- values$plot_data %>%
        filter(id == input$id_trend & analyte == input$analyte_trend)
      req(nrow(sel) == 1)
      grid.arrange(sel$plot1[[1]], sel$plot2[[1]], ncol = 2)
    })

    output$contents_trend <- renderDataTable({
      req(values$df_l_trend, input$id_trend, input$analyte_trend)
      filtered_data_trend <- values$df_l_trend %>%
        filter(id == input$id_trend & analyte == input$analyte_trend)
      datatable(
        filtered_data_trend,
        options = list(paging = FALSE, scrollY = "20vh"),
        rownames = TRUE
      )
    })

    output$id_trend <- renderUI({
      req(values$df_l_trend)
      selectInput(session$ns("id_trend"), "Select Id : ", unique(values$df_l_trend$id))
    })

    # Only the analytes that the chosen id has results for
    output$analyte_trend <- renderUI({
      req(values$df_l_trend, input$id_trend)
      choices <- unique(values$df_l_trend$analyte[values$df_l_trend$id == input$id_trend])
      current <- isolate(input$analyte_trend)
      selectInput(session$ns("analyte_trend"), "Select Analyte : ", choices,
                  selected = if (!is.null(current) && current %in% choices) current else NULL)
    })

    output$click1_trend <- renderUI({
      req(values$KTT, input$id_trend)
      downloadButton(session$ns("generate_report_trend"), "Click to report")
    })

    output$btn2_trend <- renderUI({
      req(values$KTT, input$id_trend)
      radioButtons(
        session$ns("report_trend"),
        h3("Generate report", style = "font-weight:bold;"),
        c(
          "The current display" = "current",
          "All data" = "data"
        )
      )
    })

    output$generate_report_trend <- downloadHandler(
      filename = "OpenUCL_Report_Trend.pdf",
      content = function(file) {
        # Each report is made in its own new folder, so two people making a
        # report at the same time never overwrite each other's files
        report_dir <- tempfile("trend_report_")
        dir.create(report_dir)
        tempReport <- file.path(report_dir, "TrendReportRev10.Rmd")
        file.copy("TrendReportRev10.Rmd", tempReport, overwrite = TRUE)

        if (identical(input$report_trend, "current")) {
          KTT_data <- values$KTT %>% filter(id == input$id_trend & analyte == input$analyte_trend)
          plot_data <- values$plot_data %>% filter(id == input$id_trend & analyte == input$analyte_trend)
        } else {
          KTT_data <- values$KTT
          plot_data <- values$plot_data
        }

        # Details for printing
        params <- list(
          type = input$report_trend,
          KTT_data = KTT_data,
          plot_data = plot_data,
          title = input$title_trend,
          filename = input$file1_trend$name,
          date_note = if (is.null(values$date_msg)) "" else values$date_msg
        )

        tryCatch(
          rmarkdown::render(
            tempReport,
            output_file = file,
            intermediates_dir = report_dir,
            params = params,
            envir = new.env(parent = globalenv()),
            quiet = TRUE
          ),
          error = function(e) {
            showNotification(paste("The report could not be made:", conditionMessage(e)),
                             duration = 15, type = "error")
            stop(e)
          }
        )
      }
    )

    output$column1_trend <- renderUI({
      row <- display_KTT()
      req(nrow(row) == 1)
      vals <- format_trend_values(row)
      HTML(sprintf(
        '<table class="w3-table-all notranslate">
        <tbody>
        <tr><h4 style = "font-weight : bold;">Kendall Trend Test Results Continuous: </h4></tr>
        %s
        </tbody></table><br/>',
        paste0(
          sprintf(
            '<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
            htmltools::htmlEscape(names(vals)),
            htmltools::htmlEscape(unlist(vals))
          ),
          collapse = "\n"
        )
      ))
    })

    output$value1_trend <- renderText({
      req(values$df_l_trend, input$id_trend)
      input$id_trend
    })

    output$value2_trend <- renderText({
      req(values$df_l_trend, input$analyte_trend)
      input$analyte_trend
    })
  })
}
