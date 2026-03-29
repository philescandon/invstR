# Big Movers Calculator Module
# Functions to identify and rank market movers

library(tidyverse)

#' Calculate composite mover score
#'
#' Combines price change %, volume change %, and volatility into a single score
#'
#' @param stock_data tibble with stock data
#' @param price_weight Weight for price change (default 0.4)
#' @param volume_weight Weight for volume change (default 0.3)
#' @param volatility_weight Weight for volatility (default 0.3)
#' @return tibble with mover scores
calculate_big_movers <- function(stock_data,
                                   price_weight = 0.4,
                                   volume_weight = 0.3,
                                   volatility_weight = 0.3) {

  if (is.null(stock_data) || nrow(stock_data) == 0) {
    return(NULL)
  }

  stock_data %>%
    mutate(
      # Normalize each component (0-100 scale)
      # Use absolute value for price change to capture both up and down movers
      price_score = abs(change_pct) / max(abs(change_pct), na.rm = TRUE) * 100,

      # Volume change score (higher is more significant)
      volume_score = case_when(
        is.na(volume_change_pct) ~ 0,
        volume_change_pct < 0 ~ 0,  # Ignore below-average volume
        TRUE ~ pmin(volume_change_pct / 100 * 100, 100)  # Cap at 100
      ),

      # Volatility score (higher range = more movement)
      volatility_score = case_when(
        is.na(volatility) ~ 0,
        TRUE ~ volatility / max(volatility, na.rm = TRUE) * 100
      ),

      # Composite mover score (weighted average)
      mover_score = (
        price_score * price_weight +
        volume_score * volume_weight +
        volatility_score * volatility_weight
      ),

      # Direction of movement
      direction = case_when(
        change_pct > 0 ~ "Up",
        change_pct < 0 ~ "Down",
        TRUE ~ "Flat"
      ),

      # Movement category
      movement_category = case_when(
        mover_score >= 75 ~ "Strong Mover",
        mover_score >= 50 ~ "Moderate Mover",
        mover_score >= 25 ~ "Light Mover",
        TRUE ~ "Minimal Movement"
      )
    ) %>%
    arrange(desc(mover_score)) %>%
    select(
      ticker, company_name, price, change, change_pct,
      volume, avg_volume, volume_change_pct,
      volatility, direction, movement_category,
      price_score, volume_score, volatility_score, mover_score,
      market_cap, day_low, day_high, timestamp
    )
}

#' Get top movers by different criteria
#'
#' @param movers_data tibble from calculate_big_movers
#' @param n Number of top movers to return
#' @param criteria Criteria to sort by: "composite", "price", "volume", "volatility"
#' @return tibble with top n movers
get_top_movers <- function(movers_data, n = 10, criteria = "composite") {

  if (is.null(movers_data) || nrow(movers_data) == 0) {
    return(NULL)
  }

  sort_column <- case_when(
    criteria == "price" ~ "price_score",
    criteria == "volume" ~ "volume_score",
    criteria == "volatility" ~ "volatility_score",
    TRUE ~ "mover_score"
  )

  movers_data %>%
    arrange(desc(.data[[sort_column]])) %>%
    head(n)
}

#' Categorize movers into gainers and losers
#'
#' @param movers_data tibble from calculate_big_movers
#' @return List with gainers and losers
categorize_movers <- function(movers_data) {

  if (is.null(movers_data) || nrow(movers_data) == 0) {
    return(list(gainers = NULL, losers = NULL))
  }

  list(
    gainers = movers_data %>%
      filter(direction == "Up") %>%
      arrange(desc(mover_score)),

    losers = movers_data %>%
      filter(direction == "Down") %>%
      arrange(desc(mover_score))
  )
}

#' Generate summary statistics for market movers
#'
#' @param movers_data tibble from calculate_big_movers
#' @return List with summary statistics
summarize_market <- function(movers_data) {

  if (is.null(movers_data) || nrow(movers_data) == 0) {
    return(NULL)
  }

  categorized <- categorize_movers(movers_data)

  list(
    total_stocks = nrow(movers_data),
    gainers_count = nrow(categorized$gainers),
    losers_count = nrow(categorized$losers),
    flat_count = sum(movers_data$direction == "Flat"),

    avg_price_change = mean(movers_data$change_pct, na.rm = TRUE),
    avg_volume_change = mean(movers_data$volume_change_pct, na.rm = TRUE),
    avg_volatility = mean(movers_data$volatility, na.rm = TRUE),

    max_gainer = if (nrow(categorized$gainers) > 0) {
      categorized$gainers %>%
        slice_max(change_pct, n = 1) %>%
        select(ticker, change_pct)
    } else {
      NULL
    },

    max_loser = if (nrow(categorized$losers) > 0) {
      categorized$losers %>%
        slice_min(change_pct, n = 1) %>%
        select(ticker, change_pct)
    } else {
      NULL
    },

    highest_volume = movers_data %>%
      slice_max(volume_change_pct, n = 1) %>%
      select(ticker, volume_change_pct),

    most_volatile = movers_data %>%
      slice_max(volatility, n = 1) %>%
      select(ticker, volatility)
  )
}

#' Compare current data to previous session
#'
#' @param current_data Current stock data
#' @param previous_data Previous stock data (from cache)
#' @return tibble with comparison metrics
compare_to_previous <- function(current_data, previous_data) {

  if (is.null(current_data) || is.null(previous_data)) {
    return(NULL)
  }

  current_data %>%
    select(ticker, price, volume, volatility) %>%
    inner_join(
      previous_data %>%
        select(ticker, prev_price = price, prev_volume = volume, prev_volatility = volatility),
      by = "ticker"
    ) %>%
    mutate(
      price_change_vs_prev = ((price - prev_price) / prev_price) * 100,
      volume_change_vs_prev = ((volume - prev_volume) / prev_volume) * 100,
      volatility_change_vs_prev = ((volatility - prev_volatility) / prev_volatility) * 100,

      trend = case_when(
        price_change_vs_prev > 2 ~ "Accelerating Up",
        price_change_vs_prev > 0 ~ "Continuing Up",
        price_change_vs_prev < -2 ~ "Accelerating Down",
        price_change_vs_prev < 0 ~ "Continuing Down",
        TRUE ~ "Stable"
      )
    )
}

#' Generate market assessment text
#'
#' @param movers_data tibble from calculate_big_movers
#' @return Character vector with assessment
generate_market_assessment <- function(movers_data) {

  if (is.null(movers_data) || nrow(movers_data) == 0) {
    return("No market data available for assessment.")
  }

  summary <- summarize_market(movers_data)
  categorized <- categorize_movers(movers_data)

  # Market sentiment
  sentiment <- if (summary$gainers_count > summary$losers_count) {
    "bullish"
  } else if (summary$losers_count > summary$gainers_count) {
    "bearish"
  } else {
    "mixed"
  }

  # Build assessment text
  assessment <- paste0(
    "**Market Overview:**\n\n",
    "The market shows a **", sentiment, "** sentiment today with ",
    summary$gainers_count, " stocks advancing and ",
    summary$losers_count, " declining.\n\n",

    "**Key Metrics:**\n",
    "- Average price change: ", round(summary$avg_price_change, 2), "%\n",
    "- Average volume change: ", round(summary$avg_volume_change, 2), "%\n",
    "- Average volatility: ", round(summary$avg_volatility, 2), "%\n\n"
  )

  # Top gainer
  if (!is.null(summary$max_gainer)) {
    assessment <- paste0(
      assessment,
      "**Top Gainer:** ", summary$max_gainer$ticker, " (+",
      round(summary$max_gainer$change_pct, 2), "%)\n"
    )
  }

  # Top loser
  if (!is.null(summary$max_loser)) {
    assessment <- paste0(
      assessment,
      "**Top Loser:** ", summary$max_loser$ticker, " (",
      round(summary$max_loser$change_pct, 2), "%)\n"
    )
  }

  # Highest volume
  if (!is.null(summary$highest_volume)) {
    assessment <- paste0(
      assessment,
      "**Highest Volume:** ", summary$highest_volume$ticker, " (+",
      round(summary$highest_volume$volume_change_pct, 2), "% vs avg)\n"
    )
  }

  # Most volatile
  if (!is.null(summary$most_volatile)) {
    assessment <- paste0(
      assessment,
      "**Most Volatile:** ", summary$most_volatile$ticker, " (",
      round(summary$most_volatile$volatility, 2), "% daily range)\n"
    )
  }

  return(assessment)
}
