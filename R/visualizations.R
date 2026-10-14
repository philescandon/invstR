# Visualizations Module
# Functions to create plotly charts and DT tables

library(tidyverse)
library(plotly)
library(DT)
library(htmltools)

#' Create market overview plot
#'
#' @param movers_data tibble from calculate_big_movers
#' @return plotly object
plot_market_overview <- function(movers_data) {

  if (is.null(movers_data) || nrow(movers_data) == 0) {
    return(plotly_empty())
  }

  # Create color scale based on change percentage
  movers_data <- movers_data %>%
    mutate(
      color = case_when(
        change_pct > 0 ~ "#00C853",  # Green for gains
        change_pct < 0 ~ "#D32F2F",  # Red for losses
        TRUE ~ "#757575"              # Gray for flat
      )
    )

  plot_ly(
    data = movers_data,
    x = ~ticker,
    y = ~change_pct,
    type = "bar",
    marker = list(color = ~color),
    text = ~paste0(
      ticker, "<br>",
      company_name, "<br>",
      "Change: ", round(change_pct, 2), "%<br>",
      "Price: $", round(price, 2), "<br>",
      "Mover Score: ", round(mover_score, 1)
    ),
    hoverinfo = "text"
  ) %>%
    layout(
      title = "Price Change % by Stock",
      xaxis = list(title = "Ticker", tickangle = -45),
      yaxis = list(title = "Change %", zeroline = TRUE),
      showlegend = FALSE,
      hovermode = "closest"
    ) %>%
    plotly::config(displayModeBar = FALSE)
}

#' Create volume vs price change scatter plot
#'
#' @param movers_data tibble from calculate_big_movers
#' @return plotly object
plot_volume_vs_price <- function(movers_data) {

  if (is.null(movers_data) || nrow(movers_data) == 0) {
    return(plotly_empty())
  }

  # Size by volatility
  movers_data <- movers_data %>%
    mutate(
      bubble_size = volatility * 3,
      color = case_when(
        change_pct > 0 ~ "#00C853",
        change_pct < 0 ~ "#D32F2F",
        TRUE ~ "#757575"
      )
    )

  plot_ly(
    data = movers_data,
    x = ~volume_change_pct,
    y = ~change_pct,
    type = "scatter",
    mode = "markers+text",
    marker = list(
      size = ~bubble_size,
      color = ~color,
      line = list(color = "white", width = 1)
    ),
    text = ~ticker,
    textposition = "top center",
    hovertext = ~paste0(
      ticker, " - ", company_name, "<br>",
      "Price Change: ", round(change_pct, 2), "%<br>",
      "Volume Change: ", round(volume_change_pct, 2), "%<br>",
      "Volatility: ", round(volatility, 2), "%<br>",
      "Mover Score: ", round(mover_score, 1)
    ),
    hoverinfo = "text"
  ) %>%
    layout(
      title = "Volume Change vs Price Change (bubble size = volatility)",
      xaxis = list(title = "Volume Change %", zeroline = TRUE),
      yaxis = list(title = "Price Change %", zeroline = TRUE),
      showlegend = FALSE,
      hovermode = "closest"
    ) %>%
    plotly::config(displayModeBar = TRUE, modeBarButtonsToRemove = c("select2d", "lasso2d"))
}

#' Create movers table with DT
#'
#' @param movers_data tibble from calculate_big_movers
#' @param predictions tibble with prediction data
#' @return DT datatable
create_movers_table <- function(movers_data, predictions = NULL) {

  if (is.null(movers_data) || nrow(movers_data) == 0) {
    return(datatable(data.frame(Message = "No data available")))
  }

  # Join with predictions if available
  if (!is.null(predictions)) {
    table_data <- movers_data %>%
      left_join(predictions, by = "ticker") %>%
      select(
        Rank = ticker,
        Ticker = ticker,
        Company = company_name,
        Price = price,
        `Change %` = change_pct,
        `Volume Chg %` = volume_change_pct,
        Volatility = volatility,
        `Mover Score` = mover_score,
        Prediction = prediction,
        Confidence = confidence
      )
  } else {
    table_data <- movers_data %>%
      select(
        Rank = ticker,
        Ticker = ticker,
        Company = company_name,
        Price = price,
        `Change %` = change_pct,
        `Volume Chg %` = volume_change_pct,
        Volatility = volatility,
        `Mover Score` = mover_score
      )
  }

  # Add rank column
  table_data <- table_data %>%
    mutate(Rank = row_number()) %>%
    relocate(Rank)

  # Format numeric columns
  table_data <- table_data %>%
    mutate(
      Price = round(Price, 2),
      `Change %` = round(`Change %`, 2),
      `Volume Chg %` = round(`Volume Chg %`, 2),
      Volatility = round(Volatility, 2),
      `Mover Score` = round(`Mover Score`, 1)
    )

  datatable(
    table_data,
    options = list(
      pageLength = 15,
      scrollX = TRUE,
      searching = TRUE,
      ordering = TRUE,
      dom = 'ftip'
    ),
    rownames = FALSE
  ) %>%
    formatStyle(
      'Change %',
      # Neutral band: tiny moves are not coloured (see NEUTRAL_BAND_PCT)
      backgroundColor = styleInterval(
        c(-NEUTRAL_BAND_PCT, NEUTRAL_BAND_PCT),
        c('#FFCDD2', '#FFFFFF', '#C8E6C9')
      )
    ) %>%
    formatStyle(
      'Mover Score',
      background = styleColorBar(range(table_data$`Mover Score`), '#1976D2'),
      backgroundSize = '100% 90%',
      backgroundRepeat = 'no-repeat',
      backgroundPosition = 'center'
    )
}

#' Create detail UI for a top mover
#'
#' @param mover_row Single row from movers_data
#' @param news_by_ticker List of news data
#' @param stock_data Full stock data
#' @param rank Rank of this mover (1, 2, or 3)
#' @return HTML UI elements
create_mover_detail_ui <- function(mover_row, news_by_ticker, stock_data, rank) {

  ticker <- mover_row$ticker

  # Get company profile
  profile <- fetch_company_profile(ticker)

  # Get news for this ticker
  ticker_news <- news_by_ticker[[ticker]]

  # Build UI
  tagList(
    h2(paste0("#", rank, " Top Mover: ", ticker, " - ", mover_row$company_name)),

    # Key metrics row 1
    fluidRow(
      column(
        3,
        card(
          card_header("Price"),
          h3(paste0("$", round(mover_row$price, 2))),
          p(
            span(
              paste0(
                ifelse(mover_row$change >= 0, "+", ""),
                round(mover_row$change, 2),
                " (",
                ifelse(mover_row$change_pct >= 0, "+", ""),
                round(mover_row$change_pct, 2),
                "%)"
              ),
              style = paste0(
                "color: ",
                ifelse(mover_row$change_pct >= 0, "#00C853", "#D32F2F"),
                "; font-weight: bold; font-size: 16px;"
              )
            )
          )
        )
      ),
      column(
        3,
        card(
          card_header("Volume Change"),
          h3(paste0(round(mover_row$volume_change_pct, 1), "%")),
          p(paste0("Volume: ", format(mover_row$volume, big.mark = ",")))
        )
      ),
      column(
        3,
        card(
          card_header("Volatility"),
          h3(paste0(round(mover_row$volatility, 2), "%")),
          p(paste0(
            "Range: $", round(mover_row$day_low, 2),
            " - $", round(mover_row$day_high, 2)
          ))
        )
      ),
      column(
        3,
        card(
          card_header("Mover Score"),
          h3(round(mover_row$mover_score, 1)),
          p(mover_row$movement_category)
        )
      )
    ),

    # Key metrics row 2 - Dividend and Split Info (if available)
    if ("dividend_yield" %in% names(mover_row) && "last_split_date" %in% names(mover_row)) {
      fluidRow(
        column(
          6,
          card(
            card_header("Dividend Yield"),
            h3(
              if (!is.null(mover_row$dividend_yield) && !is.na(mover_row$dividend_yield) && mover_row$dividend_yield > 0) {
                paste0(round(mover_row$dividend_yield, 2), "%")
              } else {
                "No Dividend"
              }
            ),
            p(
              if (!is.null(mover_row$annual_dividend) && !is.na(mover_row$annual_dividend) && mover_row$annual_dividend > 0) {
                paste0("Annual: $", round(mover_row$annual_dividend, 2))
              } else {
                "This stock does not pay dividends"
              }
            ),
            if (!is.null(mover_row$last_dividend_date) && !is.na(mover_row$last_dividend_date) && mover_row$last_dividend_date != "") {
              tags$small(paste0("Last payment: ", mover_row$last_dividend_date), style = "color: #888;")
            }
          )
        ),
        column(
          6,
          card(
            card_header("Stock Splits"),
            h3(
              if (!is.null(mover_row$last_split_date) && !is.na(mover_row$last_split_date) && mover_row$last_split_date != "") {
                as.character(mover_row$split_ratio)
              } else {
                "No Recent Splits"
              }
            ),
            p(
              if (!is.null(mover_row$last_split_date) && !is.na(mover_row$last_split_date) && mover_row$last_split_date != "") {
                paste0("Split date: ", mover_row$last_split_date)
              } else {
                "No splits in last 2 years"
              }
            )
          )
        )
      )
    },

    hr(),

    # Company profile
    card(
      card_header("Company Profile"),
      h4(profile$ticker),
      if (!is.na(profile$sector) && length(profile$sector) > 0) {
        p(strong("Sector: "), profile$sector)
      },
      if (!is.na(profile$industry) && length(profile$industry) > 0) {
        p(strong("Industry: "), profile$industry)
      },
      if (!is.na(profile$employees) && length(profile$employees) > 0) {
        p(strong("Employees: "), profile$employees)
      },
      if (!is.null(mover_row$market_cap) && length(mover_row$market_cap) > 0) {
        p(strong("Market Cap: "), mover_row$market_cap)
      },
      if (!is.na(profile$website) && length(profile$website) > 0) {
        p(strong("Website: "), a(profile$website, href = profile$website, target = "_blank"))
      },
      hr(),
      if (!is.na(profile$description) && nchar(profile$description) > 0) {
        p(profile$description)
      } else {
        p("Company description not available.")
      }
    ),

    hr(),

    # News section
    card(
      card_header(paste0("Recent News for ", ticker)),
      if (!is.null(ticker_news) && nrow(ticker_news) > 0) {
        create_news_list_ui(ticker_news)
      } else {
        p("No recent news articles found.")
      }
    ),

    hr(),

    # 7-day price chart
    card(
      card_header("Price History (Last 7 Days)"),
      plotlyOutput(paste0("chart_7day_", ticker, "_", rank), height = "300px")
    ),

    # 30-day candlestick chart
    card(
      card_header("Price History (Last 30 Days)"),
      plotlyOutput(paste0("chart_", ticker, "_", rank), height = "400px")
    )
  )
}

#' Create news list UI
#'
#' @param news_data tibble with news articles
#' @return HTML elements
create_news_list_ui <- function(news_data) {

  if (is.null(news_data) || nrow(news_data) == 0) {
    return(p("No news articles available."))
  }

  # Add sentiment analysis
  news_with_sentiment <- analyze_news_sentiment(news_data)

  news_items <- map(seq_len(min(nrow(news_with_sentiment), 10)), function(i) {
    article <- news_with_sentiment[i, ]

    # Sentiment badge color
    badge_color <- case_when(
      article$sentiment_label == "Positive" ~ "success",
      article$sentiment_label == "Negative" ~ "danger",
      TRUE ~ "secondary"
    )

    div(
      class = "news-item",
      style = "margin-bottom: 15px; padding: 10px; border-left: 3px solid #1976D2;",
      h5(
        a(article$title, href = article$url, target = "_blank"),
        span(
          article$sentiment_label,
          class = paste0("badge bg-", badge_color),
          style = "margin-left: 10px; font-size: 12px;"
        )
      ),
      p(
        tags$small(
          paste0(
            article$source, " • ",
            format(article$published, "%B %d, %Y %I:%M %p")
          )
        ),
        style = "color: #888; font-size: 12px;"
      ),
      if (nchar(article$snippet) > 0) {
        p(article$snippet, style = "color: #666;")
      }
    )
  })

  tagList(news_items)
}

#' Create historical price chart
#'
#' @param ticker Stock ticker
#' @return plotly object
plot_price_history <- function(ticker, historical = NULL) {

  # Reuse the 180-day history fetched at refresh; keep the last 30 days.
  if (is.null(historical)) historical <- fetch_historical_data(ticker, days = 30)
  historical <- historical %>% filter(date >= Sys.Date() - 30)

  if (is.null(historical) || nrow(historical) == 0) {
    return(plotly_empty())
  }

  plot_ly(
    data = historical,
    x = ~date,
    type = "candlestick",
    open = ~open,
    high = ~high,
    low = ~low,
    close = ~close,
    increasing = list(line = list(color = "#00C853")),
    decreasing = list(line = list(color = "#D32F2F"))
  ) %>%
    layout(
      title = paste("Price History -", ticker),
      xaxis = list(title = "Date", rangeslider = list(visible = FALSE)),
      yaxis = list(title = "Price ($)"),
      hovermode = "x unified"
    ) %>%
    plotly::config(displayModeBar = TRUE)
}

#' Create 7-day price line chart for Top Mover detail pages
#'
#' @param ticker Stock ticker symbol
#' @return plotly object
# Colour dead band: moves inside +/- this % are shown grey, not green/red.
# A 27-cent move on a $183 stock is noise, not a signal.
NEUTRAL_BAND_PCT <- 0.5

#' Colour for a percent change with a neutral band
direction_color <- function(change_pct, band = NEUTRAL_BAND_PCT) {
  if (is.na(change_pct) || abs(change_pct) <= band) "#9E9E9E"
  else if (change_pct > 0) "#00C853" else "#D32F2F"
}

#' One-trading-week chart: the last 5 sessions plus the session before them
#' as the reference close. A fixed count of sessions means the window does
#' not jump at midnight or over weekends the way a 7-calendar-day window did.
plot_7day_price_history <- function(ticker, historical = NULL, sessions = 5) {

  if (is.null(historical)) historical <- fetch_historical_data(ticker, days = 30)
  if (is.null(historical) || nrow(historical) == 0) return(plotly_empty())

  # Reference close + 5 sessions = 6 bars. The first bar is the comparison point.
  recent <- historical %>% arrange(date) %>% tail(sessions + 1)
  if (nrow(recent) < 2) return(plotly_empty())

  ref_price <- first(recent$close)
  ref_date <- first(recent$date)
  end_price <- last(recent$close)
  change_pct <- 100 * (end_price / ref_price - 1)
  line_color <- direction_color(change_pct)
  fill_color <- sprintf("rgba(%s,0.12)", paste(col2rgb(line_color), collapse = ","))

  plot_ly(
    data = recent,
    x = ~date,
    y = ~close,
    type = "scatter",
    mode = "lines+markers",
    line = list(color = line_color, width = 3),
    marker = list(size = 8, color = line_color),
    fill = "tozeroy",
    fillcolor = fill_color,
    text = ~paste0(
      "$", round(close, 2), "<br>",
      format(date, "%b %d"), "<br>",
      "Vol: ", format(volume, big.mark = ",")
    ),
    hoverinfo = "text"
  ) %>%
    layout(
      title = list(text = sprintf(
        "%s - last %d sessions: %+.2f%% vs %s close of $%.2f",
        ticker, sessions, change_pct, format(ref_date, "%b %d"), ref_price
      ), font = list(size = 14)),
      xaxis = list(title = "", tickformat = "%b %d"),
      yaxis = list(title = "Price ($)"),
      hovermode = "x unified",
      shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                         y0 = ref_price, y1 = ref_price,
                         line = list(color = "#757575", dash = "dot", width = 1)))
    ) %>%
    plotly::config(displayModeBar = FALSE)
}

#' Create volume chart
#'
#' @param ticker Stock ticker
#' @return plotly object
plot_volume_history <- function(ticker, historical = NULL) {

  # Reuse the 180-day history fetched at refresh; keep the last 30 days.
  if (is.null(historical)) historical <- fetch_historical_data(ticker, days = 30)
  historical <- historical %>% filter(date >= Sys.Date() - 30)

  if (is.null(historical) || nrow(historical) == 0) {
    return(plotly_empty())
  }

  plot_ly(
    data = historical,
    x = ~date,
    y = ~volume,
    type = "bar",
    marker = list(color = "#1976D2")
  ) %>%
    layout(
      title = paste("Volume History -", ticker),
      xaxis = list(title = "Date"),
      yaxis = list(title = "Volume"),
      hovermode = "x unified"
    ) %>%
    plotly::config(displayModeBar = FALSE)
}

#' Helper function to create empty plotly chart
#'
#' @return plotly object
plotly_empty <- function() {
  plot_ly() %>%
    layout(
      title = "No data available",
      xaxis = list(showgrid = FALSE, showticklabels = FALSE, zeroline = FALSE),
      yaxis = list(showgrid = FALSE, showticklabels = FALSE, zeroline = FALSE)
    )
}
