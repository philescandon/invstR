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
              choices = c("Day" = "day", "Week (Rolling 7 days)" = "week"),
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
        )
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
    news_data = NULL,
    movers_data = NULL,
    predictions = NULL,
    last_update = NULL,
    errors = character()
  )

  # Function to fetch and process all data
  # archive_snapshot: if TRUE, saves timestamped copies to data/archive/
  fetch_all_data <- function(force_refresh = FALSE, archive_snapshot = FALSE) {
    withProgress(message = 'Fetching market data...', value = 0, {

      # Clear previous errors
      rv$errors <- character()

      # Fetch stock data
      incProgress(0.2, detail = "Getting stock prices...")
      stock_result <- safely_fetch_stock_data(DEFAULT_TICKERS)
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

      # Generate predictions
      incProgress(0.2, detail = "Generating predictions...")
      if (!is.null(rv$stock_data)) {
        rv$predictions <- generate_predictions(
          rv$stock_data,
          method = input$prediction_method
        )
      }

      # Auto-archive if requested (weekdays only)
      if (archive_snapshot && is_trading_day()) {
        incProgress(0, detail = "Archiving daily snapshot...")
        archive_daily_snapshot(rv$stock_data, rv$news_data)
      }

      incProgress(0.2, detail = "Done!")
      rv$last_update <- Sys.time()
    })
  }

  # Initial data load (uses cache if available)
  observe({
    fetch_all_data(force_refresh = FALSE)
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
          # Archive snapshot at the 6 PM close refresh (weekdays only)
          is_close_refresh <- (refresh_time == "18:00:00")
          fetch_all_data(force_refresh = FALSE, archive_snapshot = is_close_refresh)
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
      paste0("Showing: ", format(sel_date - 7, "%b %d"), " to ", format(sel_date, "%b %d, %Y"))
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
          plot_price_history(ticker)
        })

        # 7-day line chart
        output_name_7day <- paste0("chart_7day_", ticker, "_", rank)
        output[[output_name_7day]] <- renderPlotly({
          plot_7day_price_history(ticker)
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
}

# Run the application
shinyApp(ui = ui, server = server)
