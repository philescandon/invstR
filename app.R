# Market Movers Shiny Application
# Author: Phil
# Description: Track top market movers in tech, AI, and defense sectors

# Load required libraries
library(shiny)
library(tidyverse)
library(plotly)
library(DT)
library(rvest)
library(lubridate)
library(bslib)

# Source helper modules
source("R/data_scraper.R")
source("R/news_scraper.R")
source("R/movers_calculator.R")
source("R/predictions.R")
source("R/visualizations.R")
source("R/market_regime.R")

# Define default ticker list
DEFAULT_TICKERS <- c(
  "AAPL", "MSFT", "GOOGL", "AMZN", "META",  # Big Tech
  "NVDA", "AMD", "INTC",                      # Semiconductors/AI
  "TSLA", "ORCL",                             # Tech/EV
  "LMT", "NOC", "RTX", "BA",                  # Defense
  "PLTR"                                      # AI/Defense
)

# Define refresh times (EST)
REFRESH_TIMES <- c("08:00:00", "12:00:00", "18:00:00")

# UI Definition
ui <- page_navbar(
  title = "Market Movers Dashboard",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = FALSE,  # Allow pages to scroll naturally instead of viewport-locking

  # Main Dashboard Tab
  nav_panel(
    title = "Dashboard",
    layout_sidebar(
      sidebar = sidebar(
        h4("Settings"),
        selectInput(
          "prediction_method",
          "Prediction Method:",
          choices = c(
            "Technical Indicators" = "technical",
            "Sentiment Analysis" = "sentiment",
            "Time Series Forecast" = "timeseries",
            "Combined Analysis" = "combined"
          ),
          selected = "combined"
        ),
        hr(),
        h5("Last Update:"),
        textOutput("last_update"),
        hr(),
        h5("Next Scheduled Update:"),
        textOutput("next_update"),
        hr(),
        actionButton("manual_refresh", "Manual Refresh", class = "btn-primary")
      ),

      # Date controls - inline above dashboard content
      card(
        card_header("Date Selection"),
        fluidRow(
          column(
            6,
            dateInput(
              "selected_date",
              "Select Date:",
              value = Sys.Date(),
              max = Sys.Date(),
              min = Sys.Date() - 365,
              width = "100%"
            )
          ),
          column(
            6,
            radioButtons(
              "view_mode",
              "View Mode:",
              choices = c("Day" = "day", "Week (last 5 sessions)" = "week"),
              selected = "day",
              inline = TRUE
            )
          )
        ),
        fluidRow(
          column(
            6,
            actionButton(
              "apply_date",
              "Apply Date Selection",
              class = "btn-info btn-block",
              style = "width: 100%; margin-top: 5px;"
            )
          ),
          column(
            6,
            div(
              style = "margin-top: 10px; font-weight: bold;",
              textOutput("date_range_label")
            )
          )
        ),
        uiOutput("archive_dates")
      ),

      # Main content area
      card(
        card_header("Market Overview"),
        plotlyOutput("overview_plot", height = "400px")
      ),

      card(
        card_header(textOutput("movers_table_header")),
        DTOutput("movers_table")
      ),

      card(
        card_header("Volume vs Price Change"),
        plotlyOutput("volume_price_plot", height = "400px")
      )
    )
  ),

  # Dynamic tabs for top 3 movers (will be generated server-side)
  nav_panel(
    title = "Top Mover #1",
    id = "mover1_tab",
    uiOutput("mover1_content")
  ),

  nav_panel(
    title = "Top Mover #2",
    id = "mover2_tab",
    uiOutput("mover2_content")
  ),

  nav_panel(
    title = "Top Mover #3",
    id = "mover3_tab",
    uiOutput("mover3_content")
  ),

  # Market Risk Tab - macro regime, crash probability, positioning guidance
  # Plain divs instead of bslib cards: cards inside page_navbar are
  # html-fill-containers and clip tall content (tables, charts) to a fixed box.
  nav_panel(
    title = "Market Risk",
    div(
      class = "container-fluid py-3",
      style = "max-width: 1400px;",
      div(id = "risk_loading", class = "alert alert-info",
          "Loading macro data. The first open takes about a minute while 20 series are pulled from FRED and Yahoo. Later opens use a 6-hour cache."),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        value_box(title = "Composite risk", value = textOutput("risk_composite"), theme = "secondary"),
        value_box(title = "Stress (fast)", value = textOutput("risk_stress"), theme = "danger"),
        value_box(title = "Fragility (slow)", value = textOutput("risk_fragility"), theme = "warning"),
        value_box(title = "P(20%+ drop, next 12 mo)", value = textOutput("risk_prob"), theme = "dark")
      ),
      h4("What the indicators say right now", class = "mt-4"),
      DTOutput("risk_table"),
      p(class = "text-muted small mt-2", textOutput("risk_asof")),
      fluidRow(
        column(
          6,
          h4("Historical frequency by risk bucket", class = "mt-4"),
          DTOutput("risk_bucket_table"),
          p(class = "small mt-2", "Probability = share of months in each bucket that were followed by a 20%+ S&P 500 decline within 12 months.")
        ),
        column(
          6,
          h4("Positioning guidance", class = "mt-4"),
          uiOutput("risk_guidance")
        )
      ),
      h4("Market headlines", class = "mt-4"),
      p(class = "text-muted small", "Yahoo Finance news feed, pulled through the logged-in browser session on each refresh."),
      uiOutput("market_headlines"),
      h4("Risk score history (1960 to today)", class = "mt-4"),
      plotlyOutput("risk_history_plot", height = "600px"),
      h4("Method and limits", class = "mt-4"),
      HTML(commonmark::markdown_html(readLines("docs/REGIME_METHOD.md", warn = FALSE)))
    )
  ),

  # About Tab
  nav_panel(
    title = "About",
    card(
      card_header("About This App"),
      markdown("
### Market Movers Dashboard

This application tracks market movements for major tech, AI, and defense companies.

**Designer & Architect:**
Phillip Escandon
[Phillip.Escandon@pm.me](mailto:Phillip.Escandon@pm.me)

**Features:**
- Real-time tracking of 15 key stocks
- Automated refresh at 8 AM, 12 PM, and 6 PM EST
- Multiple prediction models (Technical, Sentiment, Time Series, Combined)
- Multi-source news integration for comprehensive coverage
- Interactive visualizations with Plotly

**Data Sources:**
- Stock prices: Yahoo Finance via quantmod package
- News: Google Finance, NY Times API, Yahoo Finance, Google News
- All data is publicly available

**Technical Stack:**
- R Shiny with bslib theming
- Tidyverse for data manipulation
- Plotly for interactive charts
- quantmod for financial data
- rvest for web scraping

**Note:** This app is for informational purposes only and should not be considered financial advice.
      ")
    )
  )
)

# Server Logic
server <- function(input, output, session) {

  # Reactive values to store data
  rv <- reactiveValues(
    stock_data = NULL,
    history = NULL,      # named list of 180-day OHLCV per ticker, fetched once per refresh
    news_data = NULL,
    movers_data = NULL,
    predictions = NULL,
    last_update = NULL,
    errors = character(),
    archive_version = 0   # bumped after each archive write so the dates list refreshes
  )

  # Dates with archived snapshots, shown under the date picker
  output$archive_dates <- renderUI({
    rv$archive_version
    dates <- list_archive_dates()
    if (nrow(dates) == 0) {
      return(p(class = "text-muted small", "No archived days yet. A snapshot is saved on every weekday refresh."))
    }
    recent <- dates %>% arrange(desc(date)) %>% head(10)
    labels <- map_chr(seq_len(nrow(recent)), function(i) {
      paste0(format(recent$date[i], "%b %d"), if (recent$has_news[i]) " (news)" else "")
    })
    p(class = "small",
      strong(sprintf("Archived days (%d): ", nrow(dates))),
      paste(labels, collapse = ", "),
      if (nrow(dates) > 10) " ...")
  })

  # Function to fetch and process all data
  # Archives a snapshot to data/archive/ on every weekday refresh
  fetch_all_data <- function(force_refresh = FALSE) {
    withProgress(message = 'Fetching market data...', value = 0, {

      # Clear previous errors
      rv$errors <- character()

      # Price history first: quotes use it for average volume, predictions
      # and charts use it after. Completed sessions do not change during the
      # day, so the Refresh button keeps the 6-hour history cache and only
      # forces fresh quotes and news. History refetches when the cache ages out.
      incProgress(0.1, detail = "Fetching price history...")
      rv$history <- fetch_history_for_tickers(DEFAULT_TICKERS, force_refresh = FALSE)

      # Fetch stock data
      incProgress(0.1, detail = "Getting stock prices...")
      stock_result <- safely_fetch_stock_data(DEFAULT_TICKERS, history = rv$history)
      rv$stock_data <- stock_result$data
      if (!is.null(stock_result$error)) {
        rv$errors <- c(rv$errors, stock_result$error)
      }

      # Calculate movers
      incProgress(0.2, detail = "Calculating big movers...")
      if (!is.null(rv$stock_data)) {
        rv$movers_data <- calculate_big_movers(rv$stock_data)
      }

      # Fetch news for top movers
      incProgress(0.2, detail = "Fetching news...")
      if (!is.null(rv$movers_data) && nrow(rv$movers_data) > 0) {
        top_tickers <- head(rv$movers_data$ticker, 3)
        rv$news_data <- safely_fetch_news(
          top_tickers,
          stock_data = rv$stock_data,
          force_refresh = force_refresh
        )
      }

      incProgress(0.2, detail = "Preparing predictions...")

      # Archive on every refresh (weekdays). Same-day refreshes overwrite the
      # day's file, so the archive always holds the latest snapshot for each
      # day the app was open. News cannot be re-fetched later, so this is the
      # only way to keep it.
      if (is_trading_day()) {
        incProgress(0, detail = "Archiving snapshot...")
        archive_daily_snapshot(rv$stock_data, rv$news_data)
        rv$archive_version <- rv$archive_version + 1
      }

      incProgress(0.2, detail = "Done!")
      rv$last_update <- Sys.time()
    })
  }

  # Initial data load (uses cache if available). once = TRUE so that nothing
  # read inside fetch_all_data can re-trigger the whole pipeline.
  observeEvent(TRUE, {
    fetch_all_data(force_refresh = FALSE)
  }, once = TRUE)

  # Predictions are a pure recompute over cached data. Changing the method
  # dropdown re-runs this and nothing else; no network calls.
  observe({
    req(rv$stock_data, rv$history)
    rv$predictions <- generate_predictions(
      rv$stock_data,
      method = input$prediction_method,
      news_by_ticker = rv$news_data,
      history = rv$history
    )
  })

  # Manual refresh handler (always fetches fresh data)
  observeEvent(input$manual_refresh, {
    fetch_all_data(force_refresh = TRUE)
  })

  # Scheduled refresh (check every minute, respects cache)
  observe({
    invalidateLater(60000, session)  # Check every 60 seconds

    current_time <- with_tz(Sys.time(), "America/New_York")
    current_hms <- format(current_time, "%H:%M:%S")

    # Check if current time matches any refresh time (within 1 minute window)
    for (refresh_time in REFRESH_TIMES) {
      if (abs(difftime(
        as.POSIXct(current_hms, format = "%H:%M:%S"),
        as.POSIXct(refresh_time, format = "%H:%M:%S"),
        units = "secs"
      )) < 60) {
        # Only refresh if last update was more than 5 minutes ago
        if (is.null(rv$last_update) ||
            difftime(Sys.time(), rv$last_update, units = "mins") > 5) {
          fetch_all_data(force_refresh = FALSE)
        }
      }
    }
  })

  # Output: Last update time
  output$last_update <- renderText({
    if (is.null(rv$last_update)) {
      "Never"
    } else {
      format(rv$last_update, "%Y-%m-%d %I:%M:%S %p %Z")
    }
  })

  # Output: Next scheduled update
  output$next_update <- renderText({
    tryCatch({
      current_time <- with_tz(Sys.time(), "America/New_York")
      current_hour <- as.numeric(format(current_time, "%H"))
      current_minute <- as.numeric(format(current_time, "%M"))
      current_seconds <- current_hour * 3600 + current_minute * 60

      # Parse refresh times into seconds
      refresh_seconds <- map_dbl(REFRESH_TIMES, function(time_str) {
        parts <- str_split(time_str, ":")[[1]]
        as.numeric(parts[1]) * 3600 + as.numeric(parts[2]) * 60
      })

      # Find next refresh time
      future_times <- refresh_seconds[refresh_seconds > current_seconds]

      if (length(future_times) > 0) {
        # Next refresh is today
        next_seconds <- min(future_times)
        next_hour <- floor(next_seconds / 3600)
        next_minute <- floor((next_seconds %% 3600) / 60)

        # Format as 12-hour time
        if (next_hour == 0) {
          time_str <- sprintf("12:%02d AM EST", next_minute)
        } else if (next_hour < 12) {
          time_str <- sprintf("%d:%02d AM EST", next_hour, next_minute)
        } else if (next_hour == 12) {
          time_str <- sprintf("12:%02d PM EST", next_minute)
        } else {
          time_str <- sprintf("%d:%02d PM EST", next_hour - 12, next_minute)
        }
        time_str
      } else {
        # Next refresh is tomorrow
        next_seconds <- min(refresh_seconds)
        next_hour <- floor(next_seconds / 3600)
        next_minute <- floor((next_seconds %% 3600) / 60)

        # Format as 12-hour time
        if (next_hour == 0) {
          time_str <- sprintf("12:%02d AM EST (tomorrow)", next_minute)
        } else if (next_hour < 12) {
          time_str <- sprintf("%d:%02d AM EST (tomorrow)", next_hour, next_minute)
        } else if (next_hour == 12) {
          time_str <- sprintf("12:%02d PM EST (tomorrow)", next_minute)
        } else {
          time_str <- sprintf("%d:%02d PM EST (tomorrow)", next_hour - 12, next_minute)
        }
        time_str
      }
    }, error = function(e) {
      "Next refresh: 8 AM, 12 PM, or 6 PM EST"
    })
  })

  # Output: Dynamic movers table header
  output$movers_table_header <- renderText({
    sel_date <- input$selected_date
    mode <- input$view_mode
    if (is.null(sel_date) || is.null(mode)) return("Top Movers Today")

    if (mode == "week") {
      paste0("Top Movers - Week Ending ", format(sel_date, "%b %d, %Y"))
    } else if (sel_date == Sys.Date()) {
      "Top Movers Today"
    } else {
      paste0("Top Movers - ", format(sel_date, "%b %d, %Y"))
    }
  })

  # Output: Overview plot
  output$overview_plot <- renderPlotly({
    req(rv$movers_data)
    plot_market_overview(rv$movers_data)
  })

  # Output: Movers table
  output$movers_table <- renderDT({
    req(rv$movers_data)
    create_movers_table(rv$movers_data, rv$predictions)
  })

  # Output: Volume vs Price plot
  output$volume_price_plot <- renderPlotly({
    req(rv$movers_data)
    plot_volume_vs_price(rv$movers_data)
  })

  # Dynamic content for Top Mover #1
  output$mover1_content <- renderUI({
    req(rv$movers_data)
    if (nrow(rv$movers_data) >= 1) {
      # Use news_data if available, empty list if not (historical dates without news)
      news <- if (!is.null(rv$news_data)) rv$news_data else list()
      create_mover_detail_ui(rv$movers_data[1, ], news, rv$stock_data, 1)
    } else {
      h3("No data available")
    }
  })

  # Dynamic content for Top Mover #2
  output$mover2_content <- renderUI({
    req(rv$movers_data)
    if (nrow(rv$movers_data) >= 2) {
      news <- if (!is.null(rv$news_data)) rv$news_data else list()
      create_mover_detail_ui(rv$movers_data[2, ], news, rv$stock_data, 2)
    } else {
      h3("No data available")
    }
  })

  # Dynamic content for Top Mover #3
  output$mover3_content <- renderUI({
    req(rv$movers_data)
    if (nrow(rv$movers_data) >= 3) {
      news <- if (!is.null(rv$news_data)) rv$news_data else list()
      create_mover_detail_ui(rv$movers_data[3, ], news, rv$stock_data, 3)
    } else {
      h3("No data available")
    }
  })

  # Date range label - shows what period is being viewed
  output$date_range_label <- renderText({
    # Default label
    sel_date <- input$selected_date
    mode <- input$view_mode
    if (is.null(sel_date)) return("")

    if (mode == "week") {
      paste0("Showing: last 5 sessions ending ", format(sel_date, "%b %d, %Y"),
             " vs the close before them")
    } else {
      paste0("Showing: ", format(sel_date, "%b %d, %Y"))
    }
  })

  # Handle date selection - fetch historical data when Apply is clicked
  # Priority: 1) archive snapshot, 2) Yahoo getSymbols, 3) warning
  observeEvent(input$apply_date, {
    selected_date <- input$selected_date
    view_mode <- input$view_mode

    # If today + day mode, use the existing live data
    if (selected_date == Sys.Date() && view_mode == "day") {
      if (!is.null(rv$stock_data)) {
        rv$movers_data <- calculate_big_movers(rv$stock_data)
      }
      return()
    }

    withProgress(message = 'Loading historical data...', value = 0, {

      hist_stock_data <- NULL
      hist_news_data <- NULL
      data_source <- "none"

      # Step 1: Check archive for this date
      incProgress(0.2, detail = "Checking archive...")
      if (view_mode == "day") {
        archived_stock <- load_archived_stock_data(selected_date)
        if (!is.null(archived_stock)) {
          hist_stock_data <- archived_stock
          data_source <- "archive"
          message(sprintf("Loaded stock archive for %s", selected_date))
        }
        # Also load archived news if it exists
        hist_news_data <- load_archived_news_data(selected_date)
      }

      # Step 2: If no archive, fetch from Yahoo via getSymbols
      if (is.null(hist_stock_data)) {
        incProgress(0.3, detail = "Fetching from Yahoo...")
        hist_stock_data <- if (view_mode == "week") {
          fetch_historical_weekly_data(DEFAULT_TICKERS, selected_date)
        } else {
          fetch_historical_daily_data(DEFAULT_TICKERS, selected_date)
        }
        if (!is.null(hist_stock_data)) data_source <- "yahoo"
      }

      # Step 3: Apply results
      incProgress(0.3, detail = "Calculating movers...")
      if (!is.null(hist_stock_data) && nrow(hist_stock_data) > 0) {
        rv$stock_data <- hist_stock_data
        rv$movers_data <- calculate_big_movers(hist_stock_data)

        # Use archived news if available, otherwise keep current news
        if (!is.null(hist_news_data)) {
          rv$news_data <- hist_news_data
        }

        # Notify user of data source
        source_label <- if (data_source == "archive") "archived snapshot" else "Yahoo Finance"
        showNotification(
          paste0("Loaded data from ", source_label, " for ", format(selected_date, "%b %d, %Y")),
          type = "message", duration = 4
        )
      } else {
        showNotification(
          "No trading data found for that date. Try a weekday.",
          type = "warning", duration = 5
        )
      }

      incProgress(0.2, detail = "Done!")
    })
  })

  # Dynamic chart rendering for top movers (30-day candlestick + 7-day line)
  observe({
    req(rv$movers_data)

    # Render charts for each top mover
    for (i in 1:min(3, nrow(rv$movers_data))) {
      local({
        rank <- i
        ticker <- rv$movers_data$ticker[rank]

        # 30-day candlestick chart
        output_name <- paste0("chart_", ticker, "_", rank)
        output[[output_name]] <- renderPlotly({
          plot_price_history(ticker, rv$history[[ticker]])
        })

        # 7-day line chart
        output_name_7day <- paste0("chart_7day_", ticker, "_", rank)
        output[[output_name_7day]] <- renderPlotly({
          plot_7day_price_history(ticker, rv$history[[ticker]])
        })
      })
    }
  })

  # Display errors if any
  observe({
    if (length(rv$errors) > 0) {
      showNotification(
        paste("Warnings:", paste(rv$errors, collapse = "; ")),
        type = "warning",
        duration = 10
      )
    }
  })

  # ---- Market Risk tab ----------------------------------------------------
  # Loaded once per session (6h disk cache). Independent of the ticker data.
  regime <- reactive({
    withProgress(message = "Loading macro risk data...", value = 0.5, {
      inputs <- load_regime_inputs()
      bt <- backtest_regime(inputs)
      list(bt = bt, cur = current_regime(bt))
    })
  })

  observe({
    regime()
    removeUI(selector = "#risk_loading")
  })

  # Front-page headlines come back from safely_fetch_news() under "MARKET".
  output$market_headlines <- renderUI({
    news <- rv$news_data[["MARKET"]]
    if (is.null(news) || nrow(news) == 0) {
      return(p(class = "text-muted", "No market headlines yet. Refresh data, or run /setup-browser-cookies for yahoo.com if the browser session has expired."))
    }
    tags$ul(
      class = "list-unstyled",
      lapply(seq_len(nrow(news)), function(i) {
        tags$li(
          class = "mb-1",
          tags$a(href = news$url[i], target = "_blank", news$title[i]),
          tags$span(class = "text-muted small ms-2",
                    sprintf("%s, %s", sub("^Yahoo Finance - ", "", news$source[i]),
                            format(news$published[i], "%b %d %H:%M")))
        )
      })
    )
  })

  output$risk_composite <- renderText({
    cur <- regime()$cur
    sprintf("%.0f / 100  (%s)", cur$composite, cur$bucket)
  })
  output$risk_stress <- renderText(sprintf("%.0f / 100", regime()$cur$stress_score))
  output$risk_fragility <- renderText(sprintf("%.0f / 100", regime()$cur$fragility_score))
  output$risk_prob <- renderText({
    cur <- regime()$cur
    sprintf("%.0f%%  (base rate %.0f%%)", 100 * cur$p_crash, 100 * cur$base_rate)
  })
  output$risk_asof <- renderText({
    cur <- regime()$cur
    sprintf("Indicator month: %s. Fragility-only view: %.0f%% of the %d historical months with fragility this high were followed by a 20%%+ drop (small sample; treat as directional).",
            format(cur$as_of, "%b %Y"), 100 * cur$p_crash_fragility, cur$n_fragility)
  })
  output$risk_table <- renderDT({
    tbl <- regime()$cur$table
    datatable(tbl, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = FALSE)) %>%
      formatStyle("Score", target = "row",
                  backgroundColor = styleEqual(c(0, 1, 2), c("#eafaf1", "#fef9e7", "#fdedec")))
  })
  output$risk_bucket_table <- renderDT({
    bt <- regime()$bt
    tbl <- bt$by_bucket %>%
      transmute(Bucket = bucket, Months = n_months, `Crashes followed` = n_crash,
                Probability = sprintf("%.0f%%", 100 * p_crash))
    caption <- sprintf("Base rate: %.0f%% of all %d months, %s to %s.",
                       100 * bt$base_rate, bt$n_months,
                       format(bt$sample_start, "%b %Y"), format(bt$sample_end, "%b %Y"))
    datatable(tbl, rownames = FALSE, caption = caption,
              options = list(dom = "t", paging = FALSE, ordering = FALSE))
  })
  output$risk_guidance <- renderUI({
    cur <- regime()$cur
    tagList(
      h5(sprintf("Bucket: %s", cur$bucket)),
      tags$ul(lapply(regime_guidance(cur$bucket), tags$li)),
      if (cur$fragility_score >= 50 && cur$stress_score < 20) {
        p(class = "text-warning",
          strong("Note: "), "fragility is high while stress is low. This is the 1999 and 2021 pattern: ",
          "the market can keep rising for months, but the eventual decline tends to be deep. ",
          "Protect against depth (size, leverage, concentration), not timing.")
      }
    )
  })
  output$risk_history_plot <- renderPlotly(plot_regime_history(regime()$bt))
}

# Run the application
shinyApp(ui = ui, server = server)
