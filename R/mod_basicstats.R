# OPEN UCL ##############################################################
# R/mod_basicstats.R
#
# "Basic Stats and UCL" tab. Upload a data file, review it, calculate
# descriptive statistics, normality tests and UCLs, and generate a
# PDF report (via UCLReportRev10.Rmd).
#
# This is a self-contained Shiny module: mod_basicstats_ui() builds this
# tab's UI, mod_basicstats_server() runs this tab's logic,
# they are wired together in app.R with a single shared id ("basicstats").
#
# Shared helpers used here (in global.R): read_data_file(), looks_numeric(),
# convert_nd(), count_unreadable(), safe_geomean(), sw_test(),
# display_round(), Land_HUCL(), Zou_UCL(), raincloud_box(), hist_density()
# and stat_groups (which statistics go in which table).

# UI ----------------------------------------------------------------------
mod_basicstats_ui <- function(id) {
  ns <- NS(id)

  # navset_card_tab() (bslib) replaces shinydashboard fluidRow(tabBox(...))
  navset_card_tab(
    id = ns("tabset_basicstats"),

    # Tabpanel 1: FILE INPUT, OPTIONS SELECTION AND OUTPUT DISPLAY
    nav_panel("Basic Stats and UCL", {
      sidebarLayout(
        sidebarPanel(
          textInput(
            ns("title"),
            tags$b("Enter a title in box below:"),
            value = "",
            placeholder = "eg: Natural Soil Data"
          ),
          tags$b("Data Upload : "),

          HTML('<br>Data file must be excel (xls or xlsx), comma separated value (csv) or open document spreadsheet (.ods).
            <br>Less than symbols are ok. ND is not.<br>The expected layout is:<p>
            <i>First Row:</i> Column headings/labels. eg: As, Hg, PAH <br>
            <i>Subsequent Rows:</i> Values. eg: 2.05, 1.10, <0.5 </p>'),

          fileInput(ns("file1"), "", accept = c(".xlsx", ".xls", ".csv", ".ods")),

          # Analyte columns: ticked = used. Columns that do not look like
          # numbers (e.g. a Sample ID column) start unticked.
          uiOutput(ns("columns_ui")),

          tags$b("Non Detect : "),
          br(),
          "How do you want to treat non-detect results (choose one only)",
          radioButtons(
            ns("btn1"),
            "",
            c(
              "Assume zero" = "zero",
              "Half of Detection Limit" = "half",
              "Detection Limit Value" = "same"
            ),
            selected = "same"
          ),
          br(),

          # Slider for confidence interval
          tags$b("Confidence Level : "),
          br(),
          "Select the desired level of confidence for UCL calculations. This does not affect the displayed values for the critical value of t, MOE or Z value calculations. These remain at alpha=0.05",
          sliderInput(ns("confidence"), "",
            min = 50, max = 99,
            value = 95
          ),
          br(),
          tags$b("Select Sample Group : "),
          uiOutput(ns("dropdown1")),

          actionButton(ns("go"), "Apply & Calculate"),
          br(),
          br(),

          # Optional guideline value - used for the Box & Whisker guideline line
          # and the UCL Support Data checks. Applied when "Apply & Calculate" is pressed.
          tags$b("Nominated Guideline Value : "),
          br(),
          "Optional. Enter a guideline value (same units as your data) and press Apply & Calculate.",
          numericInput(ns("guideline"), "", value = NA, min = 0),

          # Optional UCL reference lines on the Box & Whisker plots.
          # Drawn as dark blue dashed lines; updates as soon as boxes are ticked
          # (after Apply & Calculate has been run at least once).
          "Optional. Tick to draw UCL value(s) on the Box & Whisker plot (dark blue dashed line).",
          checkboxGroupInput(
            ns("ucl_lines"),
            "",
            choices = c(
              "Students t UCL" = "Students t UCL",
              "Lands HUCL" = "Lands HUCL",
              "Zou UCL" = "Zou UCL",
              "Tchebichef (Chebyshev) UCL" = "Tchebichef (Chebyshev) UCL"
            ),
            selected = character(0)
          ),
          br(),

          tags$b("Data Review Panel: "),
          withSpinner(dataTableOutput(ns("contents")))
        ),

        mainPanel(
          span(textOutput(ns("title_out")), style = "font-weight:bold;font-size:20px;text-align: left"),
          div(textOutput(ns("value")), style = "color:red;font-weight:bold;font-size:20px;text-align: left"),
          # Notes on the data: skipped columns, values that could not be read,
          # zero values that stop the log statistics, Land's H-UCL limit
          uiOutput(ns("notes")),
          fluidRow(
            column(6, uiOutput(ns("column1"))),
            column(6, uiOutput(ns("column2")))
          ),
          br(),
          withSpinner(plotOutput(ns("qq_plot"), height = "1000px")),
          uiOutput(ns("btn2")),
          uiOutput(ns("click1"))
        )
      )
    }),

    # Tabpanel 2: HELP AND INSTRUCTIONS
    nav_panel(
      "Instructions and Help",
      withMathJax(includeMarkdown("Basic_Stats_IH.md"))
    ),

    # Tabpanel 3: WHICH UCL TO USE
    nav_panel(
      "Which UCL to Use?",
      withMathJax(includeMarkdown("UCLInterpretation.md"))
    )
  )
}


# One results table (a group from stat_groups) as HTML, for one analyte.
#   row : the one-row results for the analyte
stats_table_html <- function(row, group) {
  stats <- stat_groups[[group]]
  vals <- vapply(stats, function(s) as.character(row[[s]][1]), character(1))
  vals[is.na(vals)] <- "NA"
  sprintf(
    '<table class="w3-table-all notranslate">
    <tbody>
    <tr><h4 style = "font-weight : bold;">%s : </h4></tr>
    %s
    </tbody></table><br/>',
    htmltools::htmlEscape(group),
    paste0(
      sprintf('<tr><td style="width:250px;">%s</td><td>%s</td></tr>',
              htmltools::htmlEscape(stats), htmltools::htmlEscape(vals)),
      collapse = "\n"
    )
  )
}


# SERVER --------------------------------------------------------------------
mod_basicstats_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    values <- reactiveValues(df_data = NULL)

    # Set UCL Confidence Intervals based on slider value
    observeEvent(input$confidence, {
      values$conf <- input$confidence / 100
      values$alpha <- 1 - values$conf
    })

    # Read in the uploaded data file
    observeEvent(input$file1, {
      # Clear the results of any earlier file, so old results are never shown
      # next to the new file's column names
      values$df_l <- NULL
      values$sum_stats <- NULL
      values$skipped <- NULL
      values$org_data <- NULL

      data <- tryCatch(read_data_file(input$file1$datapath), error = function(e) {
        showNotification(paste("The file could not be read:", conditionMessage(e)), duration = 10, type = "error")
        NULL
      })
      if (is.null(data)) {
        showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }
      values$numeric_cols <- names(data)[vapply(data, looks_numeric, logical(1))]
      values$org_data <- data
    })

    # Analyte column check boxes, shown once a file is loaded
    output$columns_ui <- renderUI({
      req(values$org_data)
      all_cols <- names(values$org_data)
      not_numeric <- setdiff(all_cols, values$numeric_cols)
      tagList(
        checkboxGroupInput(
          session$ns("analytes"),
          tags$b("Analyte columns (untick any column that is not an analyte):"),
          choices = all_cols,
          selected = values$numeric_cols
        ),
        if (length(not_numeric) > 0) {
          p(
            style = "font-size: 0.9em; color: #8a5300;",
            "Not ticked because they do not look like results: ",
            tags$b(paste(not_numeric, collapse = ", "))
          )
        }
      )
    })

    # Draw the data table (list of analyte values)
    output$contents <- renderDataTable({
      req(values$df_l, input$state)
      datatable(
        values$df_l %>% filter(name == input$state),
        options = list(paging = FALSE, scrollY = "20vh"),
        rownames = TRUE
      )
    })

    # Select whether to report for the current analyte or all analytes
    output$btn2 <- renderUI({
      req(values$sum_stats)
      radioButtons(
        session$ns("report"),
        h3(
          "Generate report",
          style = "font-weight:bold;"
        ),
        c(
          "The current display" = "current",
          "All data" = "data"
        )
      )
    })

    # Button for generating the report
    output$click1 <- renderUI({
      req(values$sum_stats)
      downloadButton(
        session$ns("generate_report"),
        "Click to report"
      )
    })

    # Code to generate the report PDF
    output$generate_report <- downloadHandler(
      filename = "OpenUCL_Report_UCL.pdf",
      content = function(file) {
        # Each report is made in its own new folder, so two people making a
        # report at the same time never overwrite each other's files
        report_dir <- tempfile("ucl_report_")
        dir.create(report_dir)
        tempReport <- file.path(report_dir, "UCLReportRev10.Rmd")
        file.copy("UCLReportRev10.Rmd", tempReport, overwrite = TRUE)

        tmp <- split(values$sum_stats, values$sum_stats$name)

        # Choose one or many analytes
        if (identical(input$report, "current")) {
          report_names <- input$state
        } else {
          report_names <- names(tmp)
        }
        plots <- all_plots()

        # Details for printing
        params <- list(
          type = input$report,
          data = tmp[report_names],
          title = input$title,
          filename = input$file1$name,
          dropdown = input$state,
          groups = stat_groups,
          notes = lapply(setNames(report_names, report_names), analyte_notes),
          my_qqplot = plots$qq[report_names],
          my_qqplotlog = plots$qqlog[report_names],
          my_boxplot = plots$box[report_names],
          my_hist = plots$hist[report_names],
          my_boxplotlog = plots$boxlog[report_names],
          my_histlog = plots$histlog[report_names]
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

    # Calculate all the stats when the "apply and calculate" button is pressed
    observeEvent(input$go, {
      if (is.null(input$file1) || is.null(values$org_data)) {
        showNotification("Please upload a data file in xls, xlsx, csv or ods format.", duration = 10, type = "message")
        return()
      }

      cols <- intersect(input$analytes, names(values$org_data))
      if (length(cols) == 0) {
        showNotification("Please tick at least one analyte column.", duration = 10, type = "message")
        return()
      }
      values$skipped <- setdiff(names(values$org_data), cols)

      # Convert values in accordance with the selected method for managing non detects
      org <- values$org_data[cols]
      df_data <- org %>% mutate(across(everything(), ~ convert_nd(.x, input$btn1)))
      values$df_data <- df_data

      # Filled-in cells that could not be read as numbers (e.g. "ND"), per analyte
      values$unreadable <- vapply(cols, function(cl) count_unreadable(org[[cl]], df_data[[cl]]), numeric(1))

      # Nominated guideline value (optional). Blank, zero or negative = not used.
      gv <- input$guideline
      guideline <- if (is.null(gv) || is.na(gv) || gv <= 0) NA_real_ else gv
      values$guideline <- guideline

      # Collate the data
      df_l <- pivot_longer(df_data, cols = everything())
      df_l <- df_l[complete.cases(df_l), ]
      if (nrow(df_l) == 0) {
        showNotification("No numbers could be read from the ticked columns.", duration = 10, type = "error")
        return()
      }

      conf <- values$conf
      alpha <- values$alpha

      # Calculate statistical parameters
      sum_stats <- df_l %>%
        group_by(name) %>%
        summarise(
          # DESCRIPTIVE STATS
          n = n(),
          min = min(value),
          max = max(value),
          range = max - min,
          mean = mean(value),
          gm = safe_geomean(value),
          median = median(value),
          # QUARTILES (Q2 = median, Q4 = maximum)
          `Q1 (25th percentile)` = unname(quantile(value, 0.25)),
          `Q2 (50th percentile)` = unname(quantile(value, 0.50)),
          `Q3 (75th percentile)` = unname(quantile(value, 0.75)),
          `Q4 (100th percentile)` = unname(quantile(value, 1.00)),
          `standard deviation (sd)` = sd(value),
          `standard error of mean (sem)` = sd(value) / sqrt(n()),
          `coefficient of variation (cv)` = sd(value) / mean(value),
          skewness = if (n() >= 3 && range > 0) EnvStats::skewness(value) else NA_real_,
          # LOG TRANSFORMED STATS (need every value above zero; NA otherwise,
          # and a note on screen and in the report says why)
          `Log min` = if (all(value > 0)) min(log(value)) else NA_real_,
          `Log max` = if (all(value > 0)) max(log(value)) else NA_real_,
          `Log mean` = if (all(value > 0)) mean(log(value)) else NA_real_,
          `Log sd` = if (all(value > 0)) sd(log(value)) else NA_real_,
          # NORMALITY TESTS (need 3 to 5000 values that are not all the same)
          `Shapiro-Wilk Value (raw)` = sw_test(value, "statistic"),
          `Shapiro-Wilk p (raw)` = sw_test(value, "p.value"),
          `Shapiro-Wilk Value (log)` = if (all(value > 0)) sw_test(log(value), "statistic") else NA_real_,
          `Shapiro-Wilk p (log)` = if (all(value > 0)) sw_test(log(value), "p.value") else NA_real_,
          # UPPER CONFIDENCE LIMITS
          `Confidence Level (%)` = conf * 100,
          `Students t UCL` = if (n() >= 2 && range > 0) t.test(value, conf.level = conf, alternative = "less")$conf.int[2] else NA_real_,
          `Lands HUCL` = if (range > 0) unname(Land_HUCL(value, conf)) else NA_real_,
          `Zou UCL` = if (range > 0) unname(Zou_UCL(value, conf)) else NA_real_
        ) %>%

        # Some additional mutated calculations
        mutate(
          `Tchebichef (Chebyshev) UCL` = mean + (`standard error of mean (sem)` * (sqrt((1 / alpha) - 1))),
          # MISCELLANEOUS STATS
          `CV High` = `coefficient of variation (cv)` > 1.0,
          `Normality Raw Data` = ifelse(`Shapiro-Wilk p (raw)` <= 0.05, "FALSE", "TRUE"),
          `Normality Log Data` = ifelse(`Shapiro-Wilk p (log)` <= 0.05, "FALSE", "TRUE"),
          `Critical t (95%) 2 Sided` = suppressWarnings(qt(1 - (0.05 / 2), n - 1)),
          `Margin of Error (MoE)` = `Critical t (95%) 2 Sided` * `standard error of mean (sem)`,
          `z score (max value)` = (max - mean) / `standard deviation (sd)`,
          `Max Probable Error (MPE%)` = (`Margin of Error (MoE)` / mean) * 100,
          `Relative Standard Deviation (%RSD)` = (100 * `standard deviation (sd)`) / abs(mean),
          # UCL SUPPORT DATA (only populated when a Nominated Guideline Value is entered)
          `Nominated Guideline Value` = guideline,
          `250% of Guideline` = guideline * 2.5,
          `250% Guideline vs Max` = case_when(
            is.na(`250% of Guideline`) ~ NA_character_,
            `250% of Guideline` > `Q4 (100th percentile)` ~ "OK",   # OK only if 250% of guideline exceeds Q4
            TRUE ~ "FAIL"
          ),
          `50% of Guideline` = guideline * 0.5,
          `50% Guideline vs SD` = case_when(
            is.na(`50% of Guideline`) ~ NA_character_,
            `50% of Guideline` > `standard deviation (sd)` ~ "OK",  # OK only if 50% of guideline exceeds SD
            TRUE ~ "FAIL"
          )
        ) %>%

        # Rounding for presentation (3 decimal places; 4 significant figures below 1)
        mutate(across(where(is.numeric), display_round)) %>%

        # Land's H-UCL is not calculated for more than 200 values: say so
        mutate(`Lands HUCL` = ifelse(n > 200, "not calculated for n > 200", as.character(`Lands HUCL`)))

      # Values of zero or below, per analyte (they stop the log statistics)
      values$nonpositive <- tapply(df_l$value <= 0, df_l$name, sum)
      values$df_l <- df_l
      values$sum_stats <- sum_stats
    })

    # The results for the analyte chosen in the drop down list
    show_stats <- reactive({
      req(values$sum_stats, input$state)
      values$sum_stats %>% filter(name == input$state)
    })

    # Notes for one analyte (text, one line each). Used on screen and in the report.
    analyte_notes <- function(nm) {
      notes <- character(0)
      unread <- unname(values$unreadable[nm])
      if (length(unread) == 1 && !is.na(unread) && unread > 0) {
        notes <- c(notes, sprintf(
          "%d value(s) could not be read as numbers (e.g. ND or other text) and were left out.", as.integer(unread)
        ))
      }
      nonpos <- unname(values$nonpositive[nm])
      if (length(nonpos) == 1 && !is.na(nonpos) && nonpos > 0) {
        notes <- c(notes, sprintf(
          paste("%d value(s) are zero or below (e.g. non-detects set to zero with \"Assume zero\").",
                "Log transformed stats, the log normality test, the geometric mean (gm), Land's H-UCL and",
                "Zou UCL need every value above zero, so they show as NA. The log plots leave those values out."),
          as.integer(nonpos)
        ))
      }
      row <- values$sum_stats[values$sum_stats$name == nm, , drop = FALSE]
      if (nrow(row) == 1 && row$n > 200) {
        notes <- c(notes, "Land's H-UCL is not calculated for more than 200 values.")
      }
      if (nrow(row) == 1 && row$n < 3) {
        notes <- c(notes, "The Shapiro-Wilk normality tests and Land's H-UCL need at least 3 values, so they show as NA.")
      }
      notes
    }

    output$notes <- renderUI({
      req(values$sum_stats, input$state)
      notes <- analyte_notes(input$state)
      if (length(values$skipped) > 0) {
        notes <- c(sprintf("Columns not used (unticked): %s.", paste(values$skipped, collapse = ", ")), notes)
      }
      if (length(notes) == 0) {
        return(NULL)
      }
      div(
        style = "color: #8a5300; margin: 6px 0 10px 0;",
        lapply(notes, function(nt) div(paste("Note:", nt)))
      )
    })

    # Display output table for first column
    output$column1 <- renderUI({
      row <- show_stats()
      req(nrow(row) == 1)
      HTML(paste0(
        stats_table_html(row, "Descriptive Stats"),
        stats_table_html(row, "Quantiles"),
        stats_table_html(row, "Log Transformed")
      ))
    })

    # Structure for second column of results
    output$column2 <- renderUI({
      row <- show_stats()
      req(nrow(row) == 1)
      # UCL SUPPORT DATA is only shown when a Nominated Guideline Value has been entered
      support <- if (!is.na(row$`Nominated Guideline Value`)) stats_table_html(row, "UCL Support Data") else ""
      HTML(paste0(
        stats_table_html(row, "Normality Tests"),
        stats_table_html(row, "Upper Conf Limits"),
        stats_table_html(row, "Other Results"),
        support
      ))
    })

    # Analyte selection dropdown: the analytes with results once calculated,
    # otherwise the ticked columns of the uploaded file
    output$dropdown1 <- renderUI({
      if (!is.null(values$sum_stats)) {
        val <- values$sum_stats$name
      } else if (!is.null(values$org_data)) {
        val <- intersect(input$analytes, names(values$org_data))
      } else {
        val <- character(0)
      }
      current <- isolate(input$state)
      selectInput(session$ns("state"), "", val,
                  selected = if (!is.null(current) && current %in% val) current else NULL)
    })

    output$value <- renderText({
      req(values$sum_stats)
      input$state
    })

    # Display the report title above the results
    output$title_out <- renderText({
      req(input$state, values$sum_stats)
      input$title
    })

    # Plots for every analyte. Built once each time the results, the guideline
    # or the ticked UCL lines change (not every time a different analyte is
    # picked), and used by both the screen and the PDF report.
    all_plots <- reactive({
      req(values$df_l)
      data <- split(values$df_l, values$df_l$name)
      gv <- values$guideline
      ucl_sel <- input$ucl_lines
      sum_stats <- values$sum_stats

      # Selected UCL values for one analyte (NULL when none are ticked).
      # Shared by the raw and log Box & Whisker plots.
      get_ucl_vals <- function(nm) {
        ucl_vals <- NULL
        if (length(ucl_sel) > 0 && !is.null(sum_stats)) {
          stats_row <- sum_stats[sum_stats$name == nm, , drop = FALSE]
          if (nrow(stats_row) == 1) {
            # (Lands HUCL may hold text, e.g. "not calculated for n > 200": that line is skipped)
            ucl_vals <- vapply(ucl_sel, function(col) suppressWarnings(as.numeric(stats_row[[col]])), numeric(1))
            names(ucl_vals) <- ucl_sel
          }
        }
        ucl_vals
      }

      list(
        # Plot1
        qq = lapply(data, function(x) {
          ggplot(x, mapping = aes(sample = value)) +
            stat_qq_band(alpha = 0.5) +
            stat_qq_line() +
            stat_qq_point() +
            theme_linedraw() +
            labs(title = "Q-Q Plot Raw Data", x = "Theoretical Quantiles", y = "Sample Quantiles")
        }),

        # Plot2 (zero values cannot be log transformed and are dropped)
        qqlog = lapply(data, function(x) {
          x <- x %>% filter(value > 0)
          ggplot(x, mapping = aes(sample = log(value))) +
            stat_qq_band(alpha = 0.5) +
            stat_qq_line() +
            stat_qq_point() +
            theme_linedraw() +
            labs(title = "Q-Q Plot Log Data", x = "Theoretical Quantiles", y = "Sample Quantiles")
        }),

        # Plot3 - Raincloud Box & Whisker plot (raw data), with optional guideline line
        # and optional UCL lines (selected via the ucl_lines check boxes)
        box = lapply(data, function(x) {
          nm <- unique(x$name)
          raincloud_box(x$value, nm, "Box & Whisker Plot", "Concentration", gv, get_ucl_vals(nm))
        }),

        # Plot4 - Histogram with density curve (raw data)
        hist = lapply(data, function(x) {
          hist_density(x$value, "Histogram Plot", "Concentration")
        }),

        # Plot5 - Raincloud Box & Whisker plot of the data on a log10 Y axis, with the
        # same optional guideline and UCL lines as Plot3
        # (zero values, e.g. non-detects set to zero, cannot go on a log axis and are dropped)
        boxlog = lapply(data, function(x) {
          nm <- unique(x$name)
          x <- x %>% filter(value > 0)
          raincloud_box(x$value, nm, "Box & Whisker Plot Log Data", "Concentration (log scale)",
                        gv, get_ucl_vals(nm), log_scale = TRUE)
        }),

        # Plot6 - Histogram with density curve (log transformed data)
        # (zero values cannot be log transformed and are dropped)
        histlog = lapply(data, function(x) {
          x <- x %>% filter(value > 0)
          hist_density(log(x$value), "Histogram Plot Log Data", "Log Concentration")
        })
      )
    })

    # Plots
    output$qq_plot <- renderPlot({
      req(input$state)
      plots <- all_plots()
      req(input$state %in% names(plots$qq))
      s <- input$state

      # Layout: left column = raw data plots, right column = log data plots
      #   Q-Q Plot Raw Data       | Q-Q Plot Log Data
      #   Box & Whisker Plot      | Box & Whisker Plot Log Data
      #   Histogram Plot          | Histogram Plot Log Data
      grid.arrange(
        plots$qq[[s]], plots$qqlog[[s]],
        plots$box[[s]], plots$boxlog[[s]],
        plots$hist[[s]], plots$histlog[[s]],
        ncol = 2,
        top = textGrob(" ")
      )
    })
  })
}
