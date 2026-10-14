# Predictions Module
# Functions for technical analysis, sentiment analysis, and forecasting

library(tidyverse)
library(lubridate)
library(TTR)  # RSI, MACD, ADX, stochastic (Wilder smoothing etc.)

#' Calculate technical indicators
#'
#' @param historical_data tibble with historical price data
#' @return List with technical indicators
calculate_technical_indicators <- function(historical_data) {

  if (is.null(historical_data) || nrow(historical_data) < 14) {
    return(NULL)
  }

  # Sort by date
  data <- historical_data %>%
    arrange(date)

  n <- nrow(data)

  # Simple Moving Averages
  sma_5 <- if (n >= 5) mean(tail(data$close, 5)) else NA
  sma_10 <- if (n >= 10) mean(tail(data$close, 10)) else NA
  sma_20 <- if (n >= 20) mean(tail(data$close, 20)) else NA

  current_price <- tail(data$close, 1)

  # RSI (Relative Strength Index) - 14 day
  rsi <- calculate_rsi(data$close, period = 14)

  # MACD (Moving Average Convergence Divergence)
  macd <- calculate_macd(data$close)

  # Momentum (rate of change)
  momentum <- if (n >= 10) {
    ((current_price - data$close[n - 9]) / data$close[n - 9]) * 100
  } else {
    NA
  }

  # Bollinger Bands (20-day)
  bollinger <- calculate_bollinger_bands(data$close, period = 20)

  # Volume trend
  volume_trend <- if (n >= 5) {
    recent_vol <- mean(tail(data$volume, 5))
    older_vol <- mean(head(tail(data$volume, 10), 5))
    ((recent_vol - older_vol) / older_vol) * 100
  } else {
    NA
  }

  # ATR (Average True Range) - volatility indicator
  atr <- calculate_atr(data$high, data$low, data$close, period = 14)

  # ADX (Average Directional Index) - trend strength
  adx_data <- calculate_adx(data$high, data$low, data$close, period = 14)

  # Stochastic Oscillator - momentum indicator
  stoch <- calculate_stochastic(data$high, data$low, data$close, period = 14)

  list(
    current_price = current_price,
    sma_5 = sma_5,
    sma_10 = sma_10,
    sma_20 = sma_20,
    rsi = rsi,
    macd_line = macd$macd_line,
    macd_signal = macd$signal_line,
    macd_histogram = macd$histogram,
    momentum = momentum,
    bollinger_upper = bollinger$upper,
    bollinger_middle = bollinger$middle,
    bollinger_lower = bollinger$lower,
    volume_trend = volume_trend,
    # New indicators
    atr = atr,
    adx = adx_data$adx,
    adx_plus_di = adx_data$plus_di,
    adx_minus_di = adx_data$minus_di,
    stoch_k = stoch$k,
    stoch_d = stoch$d
  )
}

#' Calculate RSI (Relative Strength Index)
#'
#' @param prices Vector of closing prices
#' @param period RSI period (default 14)
#' @return RSI value
calculate_rsi <- function(prices, period = 14) {

  if (length(prices) < period + 1) {
    return(NA)
  }

  # TTR::RSI uses Wilder smoothing, the standard RSI definition
  rsi <- as.numeric(tail(TTR::RSI(prices, n = period), 1))

}

#' Calculate MACD (Moving Average Convergence Divergence)
#'
#' @param prices Vector of closing prices
#' @return List with MACD components
calculate_macd <- function(prices) {

  if (length(prices) < 26) {
    return(list(macd_line = NA, signal_line = NA, histogram = NA))
  }

  # TTR::MACD builds the real signal line (9-period EMA of the MACD series)
  m <- TTR::MACD(prices, nFast = 12, nSlow = 26, nSig = 9)
  macd_line <- as.numeric(tail(m[, "macd"], 1))
  signal_line <- as.numeric(tail(m[, "signal"], 1))
  histogram <- macd_line - signal_line

  list(
    macd_line = macd_line,
    signal_line = signal_line,
    histogram = histogram
  )
}

#' Calculate EMA (Exponential Moving Average)
#'
#' @param prices Vector of prices
#' @param period EMA period
#' @return Vector of EMA values
calculate_ema <- function(prices, period) {

  if (length(prices) < period) {
    return(rep(NA, length(prices)))
  }

  alpha <- 2 / (period + 1)
  # NA (not 0) before the first full window so early values can't leak into math
  ema <- rep(NA_real_, length(prices))

  # Start with SMA for first value
  ema[period] <- mean(prices[1:period])

  # Calculate EMA for remaining values
  for (i in seq_along(prices)[-seq_len(period)]) {
    ema[i] <- prices[i] * alpha + ema[i - 1] * (1 - alpha)
  }

  return(ema)
}

#' Calculate Bollinger Bands
#'
#' @param prices Vector of closing prices
#' @param period Period (default 20)
#' @param num_sd Number of standard deviations (default 2)
#' @return List with upper, middle, and lower bands
calculate_bollinger_bands <- function(prices, period = 20, num_sd = 2) {

  if (length(prices) < period) {
    return(list(upper = NA, middle = NA, lower = NA))
  }

  recent_prices <- tail(prices, period)
  middle <- mean(recent_prices)
  std_dev <- sd(recent_prices)

  list(
    upper = middle + (num_sd * std_dev),
    middle = middle,
    lower = middle - (num_sd * std_dev)
  )
}

#' Calculate ATR (Average True Range)
#'
#' @param high Vector of high prices
#' @param low Vector of low prices
#' @param close Vector of closing prices
#' @param period ATR period (default 14)
#' @return ATR value
calculate_atr <- function(high, low, close, period = 14) {

  if (length(high) < period + 1) {
    return(NA)
  }

  # Calculate True Range
  tr <- numeric(length(high))

  for (i in 2:length(high)) {
    tr[i] <- max(
      high[i] - low[i],                    # High - Low
      abs(high[i] - close[i - 1]),         # High - Previous Close
      abs(low[i] - close[i - 1])           # Low - Previous Close
    )
  }

  # Calculate ATR as moving average of True Range
  atr <- mean(tail(tr, period))

  return(atr)
}

#' Calculate ADX (Average Directional Index)
#'
#' @param high Vector of high prices
#' @param low Vector of low prices
#' @param close Vector of closing prices
#' @param period ADX period (default 14)
#' @return List with ADX, +DI, and -DI values
calculate_adx <- function(high, low, close, period = 14) {

  if (length(high) < period + 1) {
    return(list(adx = NA, plus_di = NA, minus_di = NA))
  }

  # TTR::ADX applies Wilder smoothing; ADX needs roughly 2 * period bars to settle
  hlc <- cbind(high = high, low = low, close = close)
  res <- TTR::ADX(hlc, n = period)
  last <- tail(res, 1)

  list(
    adx = as.numeric(last[, "ADX"]),
    plus_di = as.numeric(last[, "DIp"]),
    minus_di = as.numeric(last[, "DIn"])
  )
}

#' Calculate Stochastic Oscillator
#'
#' @param high Vector of high prices
#' @param low Vector of low prices
#' @param close Vector of closing prices
#' @param period Stochastic period (default 14)
#' @return List with %K and %D values
calculate_stochastic <- function(high, low, close, period = 14) {

  if (length(high) < period) {
    return(list(k = NA, d = NA))
  }

  # %K over the full series, %D = 3-period SMA of %K (TTR::stoch default)
  hlc <- cbind(high = high, low = low, close = close)
  st <- TTR::stoch(hlc, nFastK = period, nFastD = 3, nSlowD = 3,
                   maType = "SMA", smooth = 1)
  k <- as.numeric(tail(st[, "fastK"], 1)) * 100
  d <- as.numeric(tail(st[, "fastD"], 1)) * 100

  list(
    k = k,
    d = d
  )
}

#' Generate technical analysis prediction
#'
#' @param ticker Stock ticker
#' @param stock_data Current stock data
#' @return List with prediction and signals
predict_technical <- function(ticker, stock_data, historical = NULL) {

  # Use pre-fetched history when the caller has it; fall back to a fetch.
  if (is.null(historical)) historical <- fetch_historical_data(ticker)

  if (is.null(historical)) {
    return(list(
      ticker = ticker,
      prediction = "Neutral",
      confidence = "Low",
      signals = "Insufficient data",
      direction = 0
    ))
  }

  indicators <- calculate_technical_indicators(historical)

  if (is.null(indicators)) {
    return(list(
      ticker = ticker,
      prediction = "Neutral",
      confidence = "Low",
      signals = "Insufficient data",
      direction = 0
    ))
  }

  # Analyze signals
  signals <- character()
  signal_scores <- numeric()

  # SMA signals
  if (!is.na(indicators$sma_5) && !is.na(indicators$sma_20)) {
    if (indicators$current_price > indicators$sma_5 && indicators$sma_5 > indicators$sma_20) {
      signals <- c(signals, "Bullish SMA alignment")
      signal_scores <- c(signal_scores, 1)
    } else if (indicators$current_price < indicators$sma_5 && indicators$sma_5 < indicators$sma_20) {
      signals <- c(signals, "Bearish SMA alignment")
      signal_scores <- c(signal_scores, -1)
    }
  }

  # RSI signals
  if (!is.na(indicators$rsi)) {
    if (indicators$rsi > 70) {
      signals <- c(signals, paste0("Overbought (RSI: ", round(indicators$rsi, 1), ")"))
      signal_scores <- c(signal_scores, -0.5)
    } else if (indicators$rsi < 30) {
      signals <- c(signals, paste0("Oversold (RSI: ", round(indicators$rsi, 1), ")"))
      signal_scores <- c(signal_scores, 0.5)
    } else if (indicators$rsi > 50) {
      signals <- c(signals, "Bullish momentum (RSI > 50)")
      signal_scores <- c(signal_scores, 0.5)
    } else {
      signals <- c(signals, "Bearish momentum (RSI < 50)")
      signal_scores <- c(signal_scores, -0.5)
    }
  }

  # MACD signals
  if (!is.na(indicators$macd_histogram)) {
    if (indicators$macd_histogram > 0) {
      signals <- c(signals, "Bullish MACD")
      signal_scores <- c(signal_scores, 0.5)
    } else {
      signals <- c(signals, "Bearish MACD")
      signal_scores <- c(signal_scores, -0.5)
    }
  }

  # Bollinger Bands signals
  if (!is.na(indicators$bollinger_upper) && !is.na(indicators$bollinger_lower)) {
    if (indicators$current_price > indicators$bollinger_upper) {
      signals <- c(signals, "Above upper Bollinger Band")
      signal_scores <- c(signal_scores, -0.3)
    } else if (indicators$current_price < indicators$bollinger_lower) {
      signals <- c(signals, "Below lower Bollinger Band")
      signal_scores <- c(signal_scores, 0.3)
    }
  }

  # ADX signals (trend strength)
  if (!is.na(indicators$adx)) {
    if (indicators$adx > 25) {
      # Strong trend - check direction with DI
      if (!is.na(indicators$adx_plus_di) && !is.na(indicators$adx_minus_di)) {
        if (indicators$adx_plus_di > indicators$adx_minus_di) {
          signals <- c(signals, paste0("Strong uptrend (ADX: ", round(indicators$adx, 1), ")"))
          signal_scores <- c(signal_scores, 0.8)
        } else {
          signals <- c(signals, paste0("Strong downtrend (ADX: ", round(indicators$adx, 1), ")"))
          signal_scores <- c(signal_scores, -0.8)
        }
      }
    } else if (indicators$adx < 20) {
      signals <- c(signals, "Weak trend (ranging market)")
      signal_scores <- c(signal_scores, 0)
    }
  }

  # Stochastic signals
  if (!is.na(indicators$stoch_k)) {
    if (indicators$stoch_k > 80) {
      signals <- c(signals, paste0("Overbought (Stoch: ", round(indicators$stoch_k, 1), ")"))
      signal_scores <- c(signal_scores, -0.5)
    } else if (indicators$stoch_k < 20) {
      signals <- c(signals, paste0("Oversold (Stoch: ", round(indicators$stoch_k, 1), ")"))
      signal_scores <- c(signal_scores, 0.5)
    } else if (indicators$stoch_k > 50) {
      signals <- c(signals, "Bullish momentum (Stoch > 50)")
      signal_scores <- c(signal_scores, 0.3)
    } else {
      signals <- c(signals, "Bearish momentum (Stoch < 50)")
      signal_scores <- c(signal_scores, -0.3)
    }
  }

  # ATR signal (volatility context)
  if (!is.na(indicators$atr) && !is.na(indicators$current_price)) {
    atr_pct <- (indicators$atr / indicators$current_price) * 100
    if (atr_pct > 3) {
      signals <- c(signals, paste0("High volatility (ATR: ", round(atr_pct, 1), "%)"))
    } else if (atr_pct < 1) {
      signals <- c(signals, paste0("Low volatility (ATR: ", round(atr_pct, 1), "%)"))
    }
    # ATR doesn't add to signal_scores, it's contextual
  }

  # Calculate overall direction
  # No usable signals: return neutral instead of NaN from mean(numeric(0))
  if (length(signal_scores) == 0) {
    return(list(
      ticker = ticker,
      prediction = "Hold",
      confidence = "Low",
      signals = "No usable signals",
      direction = 0,
      indicators = indicators
    ))
  }

  avg_score <- mean(signal_scores)

  prediction <- case_when(
    avg_score > 0.3 ~ "Bullish",
    avg_score < -0.3 ~ "Bearish",
    TRUE ~ "Neutral"
  )

  confidence <- case_when(
    abs(avg_score) > 0.7 ~ "High",
    abs(avg_score) > 0.3 ~ "Medium",
    TRUE ~ "Low"
  )

  list(
    ticker = ticker,
    prediction = prediction,
    confidence = confidence,
    signals = paste(signals, collapse = "; "),
    direction = avg_score,
    indicators = indicators
  )
}

#' Generate sentiment-based prediction
#'
#' @param ticker Stock ticker
#' @param news_by_ticker List of news data
#' @return List with sentiment prediction
predict_sentiment <- function(ticker, news_by_ticker) {

  sentiment <- get_ticker_sentiment(ticker, news_by_ticker)

  prediction <- sentiment$sentiment_label

  confidence <- case_when(
    sentiment$article_count >= 5 ~ "High",
    sentiment$article_count >= 2 ~ "Medium",
    TRUE ~ "Low"
  )

  direction <- sentiment$avg_sentiment

  list(
    ticker = ticker,
    prediction = prediction,
    confidence = confidence,
    signals = paste0(
      sentiment$article_count, " articles analyzed: ",
      sentiment$positive_count, " positive, ",
      sentiment$negative_count, " negative, ",
      sentiment$neutral_count, " neutral"
    ),
    direction = direction,
    article_count = sentiment$article_count
  )
}

#' Simple time series forecast
#'
#' @param ticker Stock ticker
#' @param stock_data Current stock data
#' @return List with forecast
predict_timeseries <- function(ticker, stock_data, historical = NULL) {

  if (is.null(historical)) historical <- fetch_historical_data(ticker)

  if (is.null(historical) || nrow(historical) < 7) {
    return(list(
      ticker = ticker,
      prediction = "Neutral",
      confidence = "Low",
      signals = "Insufficient historical data",
      direction = 0
    ))
  }

  # Simple linear trend on last 7 days
  recent_data <- tail(historical, 7) %>%
    mutate(day_index = row_number())

  # Fit on log(price) so the trend is in percentage terms
  model <- lm(log(close) ~ day_index, data = recent_data)

  slope <- coef(model)[2]
  current_price <- tail(recent_data$close, 1)

  # Predict next day
  next_day_pred <- exp(predict(model, newdata = data.frame(day_index = 8)))

  change_pct <- ((next_day_pred - current_price) / current_price) * 100

  prediction <- case_when(
    change_pct > 1 ~ "Bullish",
    change_pct < -1 ~ "Bearish",
    TRUE ~ "Neutral"
  )

  # Calculate R-squared for confidence
  r_squared <- summary(model)$r.squared

  confidence <- case_when(
    r_squared > 0.7 ~ "High",
    r_squared > 0.4 ~ "Medium",
    TRUE ~ "Low"
  )

  list(
    ticker = ticker,
    prediction = prediction,
    confidence = confidence,
    signals = paste0(
      "7-day trend projects ",
      ifelse(change_pct > 0, "+", ""),
      round(change_pct, 2),
      "% move (R²=", round(r_squared, 2), ")"
    ),
    # Scale to roughly -1..1 and clamp so outliers can't dominate the combined score
    direction = pmax(-1, pmin(1, change_pct / 10)),
    forecast_price = next_day_pred
  )
}

#' Generate combined prediction from all methods
#'
#' @param ticker Stock ticker
#' @param stock_data Current stock data
#' @param news_by_ticker News data
#' @return List with combined prediction
predict_combined <- function(ticker, stock_data, news_by_ticker, historical = NULL) {

  # Fetch once here so technical and time-series share the same bars.
  if (is.null(historical)) historical <- fetch_historical_data(ticker)
  tech <- predict_technical(ticker, stock_data, historical)
  sent <- predict_sentiment(ticker, news_by_ticker)
  time <- predict_timeseries(ticker, stock_data, historical)

  # Weight the predictions
  tech_weight <- case_when(
    tech$confidence == "High" ~ 0.4,
    tech$confidence == "Medium" ~ 0.3,
    TRUE ~ 0.2
  )

  sent_weight <- case_when(
    sent$confidence == "High" ~ 0.3,
    sent$confidence == "Medium" ~ 0.2,
    TRUE ~ 0.1
  )

  time_weight <- case_when(
    time$confidence == "High" ~ 0.3,
    time$confidence == "Medium" ~ 0.2,
    TRUE ~ 0.1
  )

  # Normalize weights
  total_weight <- tech_weight + sent_weight + time_weight
  tech_weight <- tech_weight / total_weight
  sent_weight <- sent_weight / total_weight
  time_weight <- time_weight / total_weight

  # Combined direction score
  combined_direction <- (
    tech$direction * tech_weight +
    sent$direction * sent_weight +
    time$direction * time_weight
  )

  prediction <- case_when(
    combined_direction > 0.3 ~ "Bullish",
    combined_direction < -0.3 ~ "Bearish",
    TRUE ~ "Neutral"
  )

  confidence <- case_when(
    abs(combined_direction) > 0.6 ~ "High",
    abs(combined_direction) > 0.3 ~ "Medium",
    TRUE ~ "Low"
  )

  list(
    ticker = ticker,
    prediction = prediction,
    confidence = confidence,
    signals = paste0(
      "Technical: ", tech$prediction, " (", tech$confidence, "); ",
      "Sentiment: ", sent$prediction, " (", sent$confidence, "); ",
      "Time Series: ", time$prediction, " (", time$confidence, ")"
    ),
    direction = combined_direction,
    technical = tech,
    sentiment = sent,
    timeseries = time
  )
}

#' Generate predictions for all stocks
#'
#' @param stock_data Current stock data
#' @param method Prediction method
#' @param news_by_ticker News data (optional)
#' @return tibble with predictions
# history: named list of per-ticker OHLCV tibbles from fetch_history_for_tickers().
# When supplied, no method triggers a network call.
generate_predictions <- function(stock_data, method = "combined", news_by_ticker = NULL,
                                 history = NULL) {

  if (is.null(stock_data) || nrow(stock_data) == 0) {
    return(NULL)
  }

  predictions <- map(stock_data$ticker, function(ticker) {
    tryCatch({
      hist <- history[[ticker]]
      result <- switch(method,
        "technical" = predict_technical(ticker, stock_data, hist),
        "sentiment" = predict_sentiment(ticker, news_by_ticker),
        "timeseries" = predict_timeseries(ticker, stock_data, hist),
        "combined" = predict_combined(ticker, stock_data, news_by_ticker, hist),
        predict_combined(ticker, stock_data, news_by_ticker, hist)
      )

      tibble(
        ticker = ticker,
        prediction = result$prediction,
        confidence = result$confidence,
        signals = result$signals,
        direction = result$direction
      )
    }, error = function(e) {
      tibble(
        ticker = ticker,
        prediction = "Neutral",
        confidence = "Low",
        signals = paste("Error:", e$message),
        direction = 0
      )
    })
  })

  bind_rows(predictions)
}
