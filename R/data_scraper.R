# Data Scraper Module
# Functions to scrape stock market data from public sources

library(tidyverse)
library(rvest)
library(httr)
library(jsonlite)
library(lubridate)
library(quantmod)

#' Fetch stock data for a single ticker using quantmod
#'
#' @param ticker Stock ticker symbol
#' @return tibble with stock data or NULL if error
# ---- Volume helpers -------------------------------------------------------
# One definition of "volume change" for every mode: the session's volume
# against the mean of the prior N completed sessions. For a live, in-progress
# session the average is pro-rated by the fraction of the 6.5-hour session
# that has elapsed, so 9:45 AM is not compared with a full day.
VOLUME_AVG_SESSIONS <- 20

# Fraction of the regular NYSE session (09:30-16:00 ET) elapsed right now.
session_fraction <- function(now = Sys.time()) {
  et <- lubridate::with_tz(now, "America/New_York")
  mins <- as.numeric(difftime(et, lubridate::floor_date(et, "day"), units = "mins")) - 570
  pmin(pmax(mins / 390, 0.1), 1)  # floor at 10% so the first minutes do not explode
}

# Mean volume of the N sessions strictly before `before_date`.
avg_volume_before <- function(hist, before_date, n = VOLUME_AVG_SESSIONS) {
  if (is.null(hist) || nrow(hist) == 0) return(NA_real_)
  v <- hist %>% filter(date < before_date) %>% arrange(date) %>% slice_tail(n = n) %>% pull(volume)
  if (length(v) == 0) NA_real_ else mean(v, na.rm = TRUE)
}

volume_change_vs_avg <- function(volume, avg_volume, fraction = 1) {
  if (is.na(volume) || is.na(avg_volume) || avg_volume <= 0) return(NA_real_)
  (volume / (avg_volume * fraction) - 1) * 100
}

fetch_single_ticker <- function(ticker, history = NULL, quote_row = NULL, fundamentals = NULL) {
  tryCatch({
    # fetch_stock_data() supplies quote_row from one batched getQuote() call.
    # A direct call is kept so a bare ticker still works.
    quote_data <- quote_row
    if (is.null(quote_data)) suppressWarnings(quote_data <- getQuote(ticker, src = "yahoo"))

    if (is.null(quote_data) || nrow(quote_data) == 0) {
      return(NULL)
    }

    # Extract data from quantmod quote
    price <- as.numeric(quote_data$Last)
    change <- as.numeric(quote_data$Change)
    change_pct <- as.numeric(quote_data$`% Change`)
    volume <- as.numeric(quote_data$Volume)
    day_low <- as.numeric(quote_data$Low)
    day_high <- as.numeric(quote_data$High)
    prev_close <- price - change

    # Get company name from quote or use ticker
    company_name <- if(!is.null(rownames(quote_data))) {
      rownames(quote_data)[1]
    } else {
      ticker
    }

    # Simplify company name if it's just the ticker
    if (company_name == ticker || is.na(company_name)) {
      company_name <- ticker
    }

    # Calculate volatility (day range as % of price)
    volatility <- if (!is.na(day_high) && !is.na(day_low) && !is.na(price) && price > 0) {
      ((day_high - day_low) / price) * 100
    } else {
      NA
    }

    # Average volume of the prior 20 completed sessions. Uses the history
    # already fetched for predictions when available (saves a Yahoo call).
    hist_for_avg <- history
    if (is.null(hist_for_avg)) hist_for_avg <- fetch_historical_data(ticker, days = 45)
    trade_date <- as.Date(quote_data$`Trade Time`)
    if (length(trade_date) == 0 || is.na(trade_date)) trade_date <- Sys.Date()
    avg_volume <- avg_volume_before(hist_for_avg, trade_date)

    # Pro-rate only while this session is still in progress.
    session_live <- trade_date == Sys.Date() && session_fraction() < 1
    volume_change_pct <- volume_change_vs_avg(
      volume, avg_volume, if (session_live) session_fraction() else 1
    )

    # Market cap, dividends and splits change rarely, so they come from a
    # 24-hour disk cache (fundamentals_for_tickers) instead of three network
    # calls per ticker per refresh.
    f <- fundamentals
    if (is.null(f)) f <- fetch_fundamentals(ticker)
    market_cap <- f$market_cap
    dividend_data <- f$dividend
    dividend_data$dividend_yield <- if (!is.na(price) && price > 0) dividend_data$annual_dividend / price * 100 else 0
    split_data <- f$split

    # Return as tibble
    tibble(
      ticker = ticker,
      company_name = company_name,
      price = price,
      change = change,
      change_pct = change_pct,
      prev_close = prev_close,
      volume = volume,
      avg_volume = avg_volume,
      volume_change_pct = volume_change_pct,
      day_low = day_low,
      day_high = day_high,
      volatility = volatility,
      market_cap = ifelse(is.na(market_cap), "N/A", market_cap),
      # Dividend data
      annual_dividend = round(dividend_data$annual_dividend, 2),
      dividend_yield = round(dividend_data$dividend_yield, 2),
      last_dividend_date = dividend_data$last_dividend_date,
      # Split data
      last_split_date = split_data$last_split_date,
      split_ratio = split_data$split_ratio,
      timestamp = Sys.time()
    )

  }, error = function(e) {
    message(paste("Error fetching data for", ticker, ":", e$message))
    return(NULL)
  })
}

# ---- Fundamentals (slow-changing, cached 24h) --------------------------------
FUNDAMENTALS_CACHE <- "data/fundamentals_cache.rds"
FUNDAMENTALS_CACHE_HOURS <- 24

# Market cap from the quote page, dividends over the last year, latest split.
fetch_fundamentals <- function(ticker) {
  market_cap <- tryCatch({
    page <- read_html(paste0("https://finance.yahoo.com/quote/", ticker))
    mc <- page %>% html_nodes('fin-streamer[data-field="marketCap"]') %>% html_text() %>% first()
    if (length(mc) == 0 || is.na(mc) || mc == "") "N/A" else mc
  }, error = function(e) "N/A")

  dividend <- tryCatch({
    divs <- suppressWarnings(getDividends(ticker, from = Sys.Date() - 365, to = Sys.Date()))
    if (!is.null(divs) && length(divs) > 0) {
      list(annual_dividend = sum(divs), dividend_yield = 0,
           last_dividend_date = as.character(tail(index(divs), 1)))
    } else list(annual_dividend = 0, dividend_yield = 0, last_dividend_date = NA)
  }, error = function(e) list(annual_dividend = 0, dividend_yield = 0, last_dividend_date = NA))

  split <- tryCatch({
    splits <- suppressWarnings(getSplits(ticker, from = Sys.Date() - 730, to = Sys.Date()))
    if (!is.null(splits) && length(splits) > 0) {
      latest <- tail(splits, 1)
      list(last_split_date = as.character(index(latest)), split_ratio = as.character(latest[1]))
    } else list(last_split_date = NA, split_ratio = NA)
  }, error = function(e) list(last_split_date = NA, split_ratio = NA))

  list(market_cap = market_cap, dividend = dividend, split = split)
}

# Named list of fundamentals per ticker, refreshed once a day per ticker.
fundamentals_for_tickers <- function(tickers, force_refresh = FALSE) {
  cached <- if (!force_refresh && file.exists(FUNDAMENTALS_CACHE)) readRDS(FUNDAMENTALS_CACHE) else list()
  fresh_enough <- function(entry) {
    !is.null(entry) &&
      as.numeric(difftime(Sys.time(), entry$fetched_at, units = "hours")) < FUNDAMENTALS_CACHE_HOURS
  }
  out <- map(tickers, function(t) {
    if (fresh_enough(cached[[t]])) return(cached[[t]])
    c(fetch_fundamentals(t), list(fetched_at = Sys.time()))
  })
  names(out) <- tickers
  dir.create(dirname(FUNDAMENTALS_CACHE), showWarnings = FALSE, recursive = TRUE)
  saveRDS(modifyList(cached, out), FUNDAMENTALS_CACHE)
  out
}

#' Fetch stock data for multiple tickers
#'
#' @param tickers Vector of ticker symbols
#' @return tibble with combined stock data
fetch_stock_data <- function(tickers, history = NULL) {
  # One getQuote() call covers every ticker (about 1s for 15) instead of a
  # call plus a sleep per ticker. Fundamentals come from the daily cache.
  quotes <- tryCatch(suppressWarnings(getQuote(tickers, src = "yahoo")), error = function(e) NULL)
  fundamentals <- fundamentals_for_tickers(tickers)
  results <- map(tickers, function(ticker) {
    row <- if (!is.null(quotes) && ticker %in% rownames(quotes)) quotes[ticker, , drop = FALSE] else NULL
    fetch_single_ticker(ticker, history = history[[ticker]], quote_row = row,
                        fundamentals = fundamentals[[ticker]])
  })

  # Combine results, filtering out NULLs
  results <- compact(results)

  if (length(results) == 0) {
    return(NULL)
  }

  bind_rows(results)
}

#' Safely fetch stock data with error handling
#'
#' @param tickers Vector of ticker symbols
#' @return List with data and error message
safely_fetch_stock_data <- function(tickers, history = NULL) {
  result <- list(data = NULL, error = NULL)

  tryCatch({
    data <- fetch_stock_data(tickers, history = history)

    if (is.null(data) || nrow(data) == 0) {
      result$error <- "Failed to fetch any stock data"

      # Try to load cached data
      cache_file <- "data/stock_cache.rds"
      if (file.exists(cache_file)) {
        result$data <- readRDS(cache_file)
        result$error <- paste(result$error, "- Using cached data")
      }
    } else {
      result$data <- data

      # Cache the data
      dir.create("data", showWarnings = FALSE, recursive = TRUE)
      saveRDS(data, "data/stock_cache.rds")

      # Report if some tickers failed
      failed_tickers <- setdiff(tickers, data$ticker)
      if (length(failed_tickers) > 0) {
        result$error <- paste("Failed to fetch:", paste(failed_tickers, collapse = ", "))
      }
    }

  }, error = function(e) {
    result$error <- paste("Critical error:", e$message)

    # Try to load cached data
    cache_file <- "data/stock_cache.rds"
    if (file.exists(cache_file)) {
      result$data <- readRDS(cache_file)
      result$error <- paste(result$error, "- Using cached data")
    }
  })

  return(result)
}

# ============================================================================
# Daily Archive System
# Saves timestamped snapshots of stock + news data for historical review
# ============================================================================

ARCHIVE_DIR <- "data/archive"

#' Save a daily snapshot of stock and news data
#' Files are timestamped by trading date, not wall-clock date
#'
#' @param stock_data tibble from fetch_stock_data
#' @param news_data list from safely_fetch_news
#' @param archive_date Date to stamp the archive (default: today)
#' @return Invisible TRUE on success, FALSE on failure
archive_daily_snapshot <- function(stock_data, news_data = NULL, archive_date = Sys.Date()) {
  tryCatch({
    dir.create(ARCHIVE_DIR, showWarnings = FALSE, recursive = TRUE)

    date_str <- format(archive_date, "%Y-%m-%d")

    # Save stock data
    if (!is.null(stock_data) && nrow(stock_data) > 0) {
      stock_file <- file.path(ARCHIVE_DIR, paste0("stock_", date_str, ".rds"))
      saveRDS(stock_data, stock_file)
      message(sprintf("Archived stock data for %s (%d tickers)", date_str, nrow(stock_data)))
    }

    # Save news data
    if (!is.null(news_data) && length(news_data) > 0) {
      news_file <- file.path(ARCHIVE_DIR, paste0("news_", date_str, ".rds"))
      saveRDS(news_data, news_file)
      message(sprintf("Archived news data for %s (%d tickers)", date_str, length(news_data)))
    }

    invisible(TRUE)
  }, error = function(e) {
    message(paste("Error archiving snapshot for", archive_date, ":", e$message))
    invisible(FALSE)
  })
}

#' Load archived stock data for a specific date
#'
#' @param target_date Date to load
#' @return tibble with stock data, or NULL if no archive exists
load_archived_stock_data <- function(target_date) {
  date_str <- format(target_date, "%Y-%m-%d")
  stock_file <- file.path(ARCHIVE_DIR, paste0("stock_", date_str, ".rds"))

  if (file.exists(stock_file)) {
    message(sprintf("Loading archived stock data for %s", date_str))
    return(readRDS(stock_file))
  }

  return(NULL)
}

#' Load archived news data for a specific date
#'
#' @param target_date Date to load
#' @return list of news by ticker, or NULL if no archive exists
load_archived_news_data <- function(target_date) {
  date_str <- format(target_date, "%Y-%m-%d")
  news_file <- file.path(ARCHIVE_DIR, paste0("news_", date_str, ".rds"))

  if (file.exists(news_file)) {
    message(sprintf("Loading archived news data for %s", date_str))
    return(readRDS(news_file))
  }

  return(NULL)
}

#' List all dates that have archived data
#'
#' @return tibble with date, has_stock, has_news columns
list_archive_dates <- function() {
  if (!dir.exists(ARCHIVE_DIR)) {
    return(tibble(date = as.Date(character()), has_stock = logical(), has_news = logical()))
  }

  files <- list.files(ARCHIVE_DIR, pattern = "\\.rds$")
  if (length(files) == 0) {
    return(tibble(date = as.Date(character()), has_stock = logical(), has_news = logical()))
  }

  # Extract dates from filenames
  stock_dates <- str_extract(files[str_starts(files, "stock_")], "\\d{4}-\\d{2}-\\d{2}")
  news_dates <- str_extract(files[str_starts(files, "news_")], "\\d{4}-\\d{2}-\\d{2}")

  all_dates <- unique(c(stock_dates, news_dates))
  all_dates <- all_dates[!is.na(all_dates)]

  if (length(all_dates) == 0) {
    return(tibble(date = as.Date(character()), has_stock = logical(), has_news = logical()))
  }

  tibble(
    date = as.Date(all_dates),
    has_stock = all_dates %in% stock_dates,
    has_news = all_dates %in% news_dates
  ) %>%
    arrange(desc(date))
}

#' Check if today is a weekday (Mon-Fri)
#' Used to guard against archiving stale weekend data
#'
#' @param date Date to check (default: today)
#' @return TRUE if weekday, FALSE if weekend
is_trading_day <- function(date = Sys.Date()) {
  wday <- wday(date, week_start = 1)  # 1=Mon, 7=Sun
  wday <= 5
}

# Built-in company profile data - no external dependency, always available
COMPANY_PROFILES <- list(
  AAPL = list(
    ticker = "AAPL", sector = "Technology", industry = "Consumer Electronics",
    employees = "164,000+", website = "https://www.apple.com",
    description = "Apple Inc. designs, manufactures, and markets smartphones, personal computers, tablets, wearables, and accessories. Products include iPhone, Mac, iPad, Apple Watch, and AirPods. The company also operates services including the App Store, Apple Music, Apple TV+, iCloud, and Apple Pay."
  ),
  MSFT = list(
    ticker = "MSFT", sector = "Technology", industry = "Software - Infrastructure",
    employees = "228,000+", website = "https://www.microsoft.com",
    description = "Microsoft Corporation develops and supports software, services, devices, and solutions. Key products include Windows, Office 365, Azure cloud platform, LinkedIn, GitHub, and Xbox gaming. Azure is a major cloud infrastructure provider and the company is heavily invested in AI through its partnership with OpenAI."
  ),
  GOOGL = list(
    ticker = "GOOGL", sector = "Technology", industry = "Internet Content & Information",
    employees = "182,000+", website = "https://www.google.com",
    description = "Alphabet Inc. is the parent company of Google. Core businesses include Google Search, YouTube, Android, Google Cloud Platform, and Waymo autonomous vehicles. The company generates most revenue from advertising and is a major investor in AI research through DeepMind and Gemini."
  ),
  AMZN = list(
    ticker = "AMZN", sector = "Technology", industry = "Internet Retail",
    employees = "1,500,000+", website = "https://www.amazon.com",
    description = "Amazon.com Inc. operates as an online retailer and cloud computing company. Amazon Web Services (AWS) is the largest cloud infrastructure provider. The company also operates Prime Video, Alexa, Whole Foods, and a large logistics and delivery network."
  ),
  META = list(
    ticker = "META", sector = "Technology", industry = "Internet Content & Information",
    employees = "67,000+", website = "https://about.meta.com",
    description = "Meta Platforms Inc. operates social networking platforms including Facebook, Instagram, WhatsApp, and Messenger. The company is also investing in Reality Labs for augmented and virtual reality hardware and the metaverse. Meta is a major player in AI with its LLaMA large language models."
  ),
  NVDA = list(
    ticker = "NVDA", sector = "Technology", industry = "Semiconductors",
    employees = "29,000+", website = "https://www.nvidia.com",
    description = "NVIDIA Corporation designs and manufactures graphics processing units (GPUs) and system-on-chip units. The company dominates the AI training and inference accelerator market with its data center GPUs (H100, H200, Blackwell architecture). Also serves gaming, professional visualization, and automotive markets."
  ),
  AMD = list(
    ticker = "AMD", sector = "Technology", industry = "Semiconductors",
    employees = "26,000+", website = "https://www.amd.com",
    description = "Advanced Micro Devices Inc. designs and manufactures microprocessors, GPUs, and adaptive computing solutions. Competes with NVIDIA in the AI accelerator market with its Instinct MI series. Also produces Ryzen CPUs and EPYC server processors. Acquired Xilinx for adaptive computing capabilities."
  ),
  INTC = list(
    ticker = "INTC", sector = "Technology", industry = "Semiconductors",
    employees = "110,000+", website = "https://www.intel.com",
    description = "Intel Corporation designs and manufactures semiconductor chips. Historically dominant in PC and server CPUs, the company is investing in foundry services (Intel Foundry) and AI accelerators (Gaudi). Major recipient of CHIPS Act funding for domestic manufacturing expansion."
  ),
  TSLA = list(
    ticker = "TSLA", sector = "Consumer Cyclical", industry = "Auto Manufacturers",
    employees = "140,000+", website = "https://www.tesla.com",
    description = "Tesla Inc. designs, manufactures, and sells electric vehicles, energy storage systems, and solar products. Vehicle lineup includes Model S, 3, X, Y, Cybertruck, and Semi. Also develops Full Self-Driving autonomous technology and operates a Supercharger network."
  ),
  ORCL = list(
    ticker = "ORCL", sector = "Technology", industry = "Software - Infrastructure",
    employees = "164,000+", website = "https://www.oracle.com",
    description = "Oracle Corporation provides database software, cloud infrastructure, and enterprise applications. Oracle Cloud Infrastructure (OCI) is growing rapidly as an AI and general-purpose cloud platform. The company also offers ERP, HCM, and CX cloud applications."
  ),
  LMT = list(
    ticker = "LMT", sector = "Industrials", industry = "Aerospace & Defense",
    employees = "122,000+", website = "https://www.lockheedmartin.com",
    description = "Lockheed Martin Corporation is a global aerospace and defense company. Major programs include the F-35 fighter jet, C-130 Hercules, Black Hawk helicopter (via Sikorsky), Aegis Combat System, and THAAD missile defense. Also operates in space systems including satellite and launch vehicle programs."
  ),
  NOC = list(
    ticker = "NOC", sector = "Industrials", industry = "Aerospace & Defense",
    employees = "95,000+", website = "https://www.northropgrumman.com",
    description = "Northrop Grumman Corporation is a global aerospace and defense company. Key programs include the B-21 Raider stealth bomber, James Webb Space Telescope, Global Hawk unmanned aircraft, and various missile defense and space systems. Strong position in autonomous systems and cyber capabilities."
  ),
  RTX = list(
    ticker = "RTX", sector = "Industrials", industry = "Aerospace & Defense",
    employees = "185,000+", website = "https://www.rtx.com",
    description = "RTX Corporation (formerly Raytheon Technologies) is an aerospace and defense conglomerate. Comprises Collins Aerospace (avionics, interiors), Pratt & Whitney (jet engines), and Raytheon (missiles, defense electronics). Key programs include Patriot missile defense, Stinger missiles, and F135 engine."
  ),
  BA = list(
    ticker = "BA", sector = "Industrials", industry = "Aerospace & Defense",
    employees = "170,000+", website = "https://www.boeing.com",
    description = "The Boeing Company is a major aerospace manufacturer and defense contractor. Commercial aircraft include the 737, 767, 777, and 787 Dreamliner. Defense programs include F/A-18, KC-46 tanker, Apache helicopter, and satellite systems. Also provides services and support for commercial and military fleets."
  ),
  PLTR = list(
    ticker = "PLTR", sector = "Technology", industry = "Software - Infrastructure",
    employees = "3,800+", website = "https://www.palantir.com",
    description = "Palantir Technologies Inc. builds software platforms for data integration and analysis. Gotham serves government and defense customers for intelligence and operations. Foundry serves commercial enterprises. AIP (Artificial Intelligence Platform) is the company's AI-powered decision platform driving rapid commercial adoption."
  )
)

#' Fetch company profile information
#' Uses built-in data first, falls back to Yahoo Finance scraping only if needed
#'
#' @param ticker Stock ticker symbol
#' @return List with company information
fetch_company_profile <- function(ticker) {

  # Use built-in profile data (always available, no network dependency)
  if (ticker %in% names(COMPANY_PROFILES)) {
    return(COMPANY_PROFILES[[ticker]])
  }

  # Fallback: try Yahoo Finance scraping for unknown tickers
  tryCatch({
    url <- paste0("https://finance.yahoo.com/quote/", ticker, "/profile")
    page <- read_html(url)

    description <- page %>%
      html_nodes('[data-test="qsp-profile"] p, .quote-sub-section p') %>%
      html_text() %>%
      paste(collapse = " ") %>%
      str_trim()

    sector <- page %>%
      html_nodes('[data-test="SECTOR"]') %>%
      html_text()

    industry <- page %>%
      html_nodes('[data-test="INDUSTRY"]') %>%
      html_text()

    employees <- page %>%
      html_nodes('[data-test="EMPLOYEES"]') %>%
      html_text()

    website <- page %>%
      html_nodes('a[href^="http"]') %>%
      html_attr("href") %>%
      first()

    list(
      ticker = ticker,
      description = description,
      sector = sector,
      industry = industry,
      employees = employees,
      website = website
    )

  }, error = function(e) {
    message(paste("Note: No built-in profile for", ticker, ", web lookup also failed"))
    list(
      ticker = ticker,
      description = paste(ticker, "- profile information not available for this ticker."),
      sector = NA,
      industry = NA,
      employees = NA,
      website = NA
    )
  })
}

#' Fetch historical OHLCV data for multiple tickers over a date range
#'
#' @param tickers Vector of ticker symbols
#' @param from_date Start date
#' @param to_date End date
#' @return tibble with date, ticker, OHLCV
fetch_historical_range_data <- function(tickers, from_date, to_date) {
  results <- map(tickers, function(ticker) {
    tryCatch({
      Sys.sleep(0.3)
      suppressWarnings({
        data <- getSymbols(ticker, src = "yahoo", auto.assign = FALSE,
                          from = from_date, to = to_date + 1)
      })
      if (is.null(data) || nrow(data) == 0) return(NULL)

      data.frame(
        date = index(data),
        open = as.numeric(Op(data)),
        high = as.numeric(Hi(data)),
        low = as.numeric(Lo(data)),
        close = as.numeric(Cl(data)),
        volume = as.numeric(Vo(data))
      ) %>%
        as_tibble() %>%
        mutate(ticker = ticker)
    }, error = function(e) {
      message(paste("Error fetching historical range for", ticker, ":", e$message))
      NULL
    })
  })

  results <- compact(results)
  if (length(results) == 0) return(NULL)
  bind_rows(results)
}

#' Build stock data in standard format from historical daily data
#' Returns same column structure as fetch_stock_data() so calculate_big_movers works
#'
#' @param tickers Vector of ticker symbols
#' @param target_date Date to calculate daily movers for
#' @return tibble matching fetch_stock_data output format
fetch_historical_daily_data <- function(tickers, target_date) {
  from_date <- target_date - 45  # enough for 20 prior sessions
  hist_data <- fetch_historical_range_data(tickers, from_date, target_date)
  if (is.null(hist_data)) return(NULL)

  hist_data %>%
    group_by(ticker) %>%
    arrange(date) %>%
    filter(date <= target_date) %>%
    mutate(avg_volume_prior = avg_volume_before(pick(date, volume), max(date))) %>%
    slice_tail(n = 2) %>%
    filter(n() >= 2) %>%
    summarise(
      company_name = ticker[1],
      price = last(close),
      change = last(close) - first(close),
      change_pct = ((last(close) - first(close)) / first(close)) * 100,
      prev_close = first(close),
      volume = last(volume),
      avg_volume = first(avg_volume_prior),
      volume_change_pct = volume_change_vs_avg(volume, avg_volume),
      day_low = last(low),
      day_high = last(high),
      volatility = ((last(high) - last(low)) / last(close)) * 100,
      market_cap = "N/A",
      annual_dividend = 0,
      dividend_yield = 0,
      last_dividend_date = NA_character_,
      last_split_date = NA_character_,
      split_ratio = NA_character_,
      timestamp = as.POSIXct(last(date)),
      .groups = "drop"
    )
}

#' Build stock data in standard format from rolling 7 calendar day data
#'
#' @param tickers Vector of ticker symbols
#' @param end_date End date of the 7-day window
#' @return tibble matching fetch_stock_data output format
# "Week" = the last 5 trading sessions ending on end_date, measured against
# the close of the session before them. A calendar window (end_date - 7)
# changed its reference day at midnight and over weekends, which flipped
# colours while prices stood still.
fetch_historical_weekly_data <- function(tickers, end_date, sessions = 5) {
  from_date <- end_date - 45  # 6 sessions for the window + 20 prior for volume
  hist_data <- fetch_historical_range_data(tickers, from_date, end_date)
  if (is.null(hist_data)) return(NULL)

  hist_data %>%
    group_by(ticker) %>%
    arrange(date) %>%
    filter(date <= end_date) %>%
    mutate(week_start = nth(date, max(n() - sessions, 1)),
           avg_volume_prior = avg_volume_before(pick(date, volume), week_start)) %>%
    slice_tail(n = sessions + 1) %>%
    filter(n() >= 2) %>%
    summarise(
      company_name = ticker[1],
      price = last(close),
      change = last(close) - first(close),
      change_pct = ((last(close) - first(close)) / first(close)) * 100,
      prev_close = first(close),
      volume = mean(volume[-1]),                 # mean daily volume of the 5 sessions
      avg_volume = first(avg_volume_prior),      # mean of the 20 sessions before them
      volume_change_pct = volume_change_vs_avg(volume, avg_volume),  # uses the two columns above
      day_low = min(low),
      day_high = max(high),
      volatility = ((max(high) - min(low)) / last(close)) * 100,
      market_cap = "N/A",
      annual_dividend = 0,
      dividend_yield = 0,
      last_dividend_date = NA_character_,
      last_split_date = NA_character_,
      split_ratio = NA_character_,
      timestamp = as.POSIXct(last(date)),
      .groups = "drop"
    )
}

#' Fetch historical data for technical analysis (default 180 calendar days)
#'
#' 180 days (~125 sessions) lets EMA26/MACD/Bollinger converge.
#'
#' @param ticker Stock ticker symbol
#' @param days Calendar days of history to pull (default 180)
#' @return tibble with historical prices
# Fetch history for many tickers once and return a named list keyed by ticker.
# Everything downstream (predictions, charts) reads from this list instead of
# hitting Yahoo again.
HISTORY_CACHE <- "data/history_cache.rds"
HISTORY_CACHE_HOURS <- 6

fetch_history_for_tickers <- function(tickers, days = 180, force_refresh = FALSE) {
  # Disk cache so an app restart mid-day does not refetch 15 tickers.
  if (!force_refresh && file.exists(HISTORY_CACHE)) {
    cached <- readRDS(HISTORY_CACHE)
    age_h <- as.numeric(difftime(Sys.time(), cached$fetched_at, units = "hours"))
    if (age_h < HISTORY_CACHE_HOURS && setequal(names(cached$history), tickers)) {
      message(sprintf("Using history cache (%.1f h old)", age_h))
      return(cached$history)
    }
  }
  # Incremental update: when the cache has aged out, fetch only from the last
  # cached session forward (that day is re-fetched in case it was a partial
  # intraday bar), append, and drop rows older than the window. A ticker with
  # no cached rows gets the full window.
  old <- if (!force_refresh && file.exists(HISTORY_CACHE)) readRDS(HISTORY_CACHE)$history else list()
  window_start <- Sys.Date() - days
  out <- map(tickers, function(t) {
    prev <- old[[t]]
    if (is.null(prev) || nrow(prev) == 0) return(fetch_historical_data(t, days = days))
    last_day <- max(prev$date)
    new_rows <- fetch_historical_data(t, from = last_day)
    if (is.null(new_rows)) return(prev)   # Yahoo failed: keep what we have
    bind_rows(filter(prev, date < last_day), new_rows) %>%
      filter(date >= window_start) %>%
      arrange(date)
  })
  names(out) <- tickers
  dir.create(dirname(HISTORY_CACHE), showWarnings = FALSE, recursive = TRUE)
  saveRDS(list(history = out, fetched_at = Sys.time()), HISTORY_CACHE)
  out
}

# Daily bars from Yahoo. `from` overrides the days window (used for the
# incremental cache update).
fetch_historical_data <- function(ticker, days = 180, from = NULL) {
  tryCatch({
    if (is.null(from)) from <- Sys.Date() - days
    suppressWarnings({
      data <- getSymbols(ticker, src = "yahoo", auto.assign = FALSE,
                        from = from, to = Sys.Date())
    })

    if (is.null(data) || nrow(data) == 0) {
      return(NULL)
    }

    # Convert xts to tibble
    df <- data.frame(
      date = index(data),
      open = as.numeric(Op(data)),
      high = as.numeric(Hi(data)),
      low = as.numeric(Lo(data)),
      close = as.numeric(Cl(data)),
      volume = as.numeric(Vo(data)),
      ticker = ticker
    )

    return(as_tibble(df))

  }, error = function(e) {
    message(paste("Error fetching historical data for", ticker, ":", e$message))
    return(NULL)
  })
}
