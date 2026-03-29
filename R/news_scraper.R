# News Scraper Module
# Functions to scrape news articles from public sources and NY Times API

library(tidyverse)
library(rvest)
library(httr)
library(jsonlite)
library(lubridate)

# Configuration
# NY Times API Key - Load from environment variable or leave empty to skip NYT
NYT_API_KEY <- Sys.getenv("NYT_API_KEY", unset = "")

# Cache Configuration
# Set NEWS_CACHE_HOURS to control how long cached news is valid
# - For testing: Set to a high number (e.g., 24) to avoid repeated API calls
# - For production: Set to 4-6 hours for reasonable freshness
# - Set to 0 to disable time-based caching (always fetch fresh)
NEWS_CACHE_HOURS <- as.numeric(Sys.getenv("NEWS_CACHE_HOURS", unset = "4"))

#' Fetch news from NY Times Article Search API
#'
#' @param query Search query (e.g., company name or ticker)
#' @param days_back Number of days to look back (default 7)
#' @return tibble with news articles
fetch_nyt_news <- function(query, days_back = 7) {
  # Skip if no API key is set
  if (NYT_API_KEY == "") {
    return(NULL)
  }

  tryCatch({
    # NY Times Article Search API
    base_url <- "https://api.nytimes.com/svc/search/v2/articlesearch.json"

    # Date range
    begin_date <- format(Sys.Date() - days_back, "%Y%m%d")
    end_date <- format(Sys.Date(), "%Y%m%d")

    # Build query
    response <- GET(
      base_url,
      query = list(
        q = query,
        "api-key" = NYT_API_KEY,
        begin_date = begin_date,
        end_date = end_date,
        sort = "relevance",
        fl = "web_url,headline,pub_date,abstract,snippet,source,byline"
      )
    )

    if (status_code(response) != 200) {
      message(paste("NYT API error for query:", query, "- Status:", status_code(response)))
      return(NULL)
    }

    content <- content(response, "text", encoding = "UTF-8") %>%
      fromJSON()

    if (is.null(content$response$docs) || length(content$response$docs) == 0) {
      return(NULL)
    }

    docs <- content$response$docs

    # Extract headline - it's a data.frame with a 'main' column
    headlines <- if (is.data.frame(docs$headline) && "main" %in% names(docs$headline)) {
      docs$headline$main
    } else {
      rep("", nrow(docs))
    }

    # Handle snippet - might be NULL for some articles
    snippets <- if ("snippet" %in% names(docs) && !is.null(docs$snippet)) {
      docs$snippet
    } else if ("abstract" %in% names(docs) && !is.null(docs$abstract)) {
      docs$abstract
    } else {
      rep("", nrow(docs))
    }

    tibble(
      title = headlines,
      url = docs$web_url,
      published = as.POSIXct(docs$pub_date, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
      snippet = snippets,
      source = "NY Times",
      query = query
    )

  }, error = function(e) {
    message(paste("Error fetching NYT news for", query, ":", e$message))
    return(NULL)
  })
}

#' Fetch news from Yahoo Finance
#'
#' @param ticker Stock ticker symbol
#' @return tibble with news articles
fetch_yahoo_news <- function(ticker) {
  tryCatch({
    url <- paste0("https://finance.yahoo.com/quote/", ticker, "/news")
    page <- read_html(url)

    # Try multiple selectors as Yahoo's structure changes frequently
    news_items <- page %>%
      html_nodes('h3 a, [data-test="news-item"] a, .js-content-viewer a')

    if (length(news_items) == 0) {
      message(paste("No news items found for", ticker, "via Yahoo Finance"))
      return(NULL)
    }

    titles <- news_items %>%
      html_text() %>%
      str_trim()

    links <- news_items %>%
      html_attr("href")

    # Filter out empty titles and links
    valid_indices <- which(nchar(titles) > 0 & !is.na(links))

    if (length(valid_indices) == 0) {
      return(NULL)
    }

    titles <- titles[valid_indices]
    links <- links[valid_indices]

    # Make relative URLs absolute
    links <- map_chr(links, function(link) {
      if (is.na(link)) {
        return(NA)
      }
      if (str_starts(link, "/")) {
        paste0("https://finance.yahoo.com", link)
      } else if (!str_starts(link, "http")) {
        paste0("https://finance.yahoo.com/", link)
      } else {
        link
      }
    })

    # Remove any NA links
    valid_links <- !is.na(links)
    titles <- titles[valid_links]
    links <- links[valid_links]

    if (length(titles) == 0) {
      return(NULL)
    }

    tibble(
      title = titles,
      url = links,
      published = Sys.time(),  # Yahoo doesn't always show dates easily
      snippet = "",
      source = "Yahoo Finance",
      query = ticker
    )

  }, error = function(e) {
    message(paste("Error fetching Yahoo news for", ticker, ":", e$message))
    return(NULL)
  })
}

#' Fetch news from Google Finance stock page
#'
#' @param ticker Stock ticker symbol
#' @return tibble with news articles
fetch_google_finance_news <- function(ticker) {
  tryCatch({
    # Google Finance stock page URL - try NASDAQ first
    search_url <- paste0(
      "https://www.google.com/finance/quote/",
      ticker,
      ":NASDAQ"
    )

    # Add user agent to avoid blocking
    page <- read_html(search_url, user_agent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36")

    # Extract all links with substantial text (news articles typically have 20+ chars)
    all_links <- page %>%
      html_nodes('a')

    # Filter to news-like links
    results <- map_df(all_links, function(link) {
      href <- html_attr(link, 'href')
      text <- html_text(link) %>% str_trim()

      # Check if this looks like a news article
      # - Has substantial text (>20 chars)
      # - Has an external URL (http)
      # - Not a Google internal link
      if (!is.na(href) &&
          nchar(text) > 20 &&
          str_detect(href, "^http") &&
          !str_detect(href, "google\\.com/(finance|search|accounts)")) {

        # Try to extract source from the beginning of the text
        source_match <- str_extract(text, "^[A-Za-z0-9 .]+(?=\\w{3,})")
        if (is.na(source_match) || nchar(source_match) < 3) {
          # Try to extract from URL domain
          source_match <- str_extract(href, "https?://(?:www\\.)?([^/]+)") %>%
            str_remove("https?://(?:www\\.)?") %>%
            str_remove("\\.com.*$") %>%
            str_to_title()
        }

        tibble(
          title = text,
          url = href,
          published = Sys.time(),
          snippet = "",
          source = paste0("Google Finance - ", source_match %||% "Unknown"),
          query = ticker
        )
      }
    })

    # If no results, try NYSE exchange
    if (is.null(results) || nrow(results) == 0) {
      search_url <- paste0("https://www.google.com/finance/quote/", ticker, ":NYSE")
      page <- read_html(search_url, user_agent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36")

      all_links <- page %>% html_nodes('a')

      results <- map_df(all_links, function(link) {
        href <- html_attr(link, 'href')
        text <- html_text(link) %>% str_trim()

        if (!is.na(href) &&
            nchar(text) > 20 &&
            str_detect(href, "^http") &&
            !str_detect(href, "google\\.com/(finance|search|accounts)")) {

          source_match <- str_extract(href, "https?://(?:www\\.)?([^/]+)") %>%
            str_remove("https?://(?:www\\.)?") %>%
            str_remove("\\.com.*$") %>%
            str_to_title()

          tibble(
            title = text,
            url = href,
            published = Sys.time(),
            snippet = "",
            source = paste0("Google Finance - ", source_match %||% "Unknown"),
            query = ticker
          )
        }
      })
    }

    if (is.null(results) || nrow(results) == 0) {
      message(paste("No news items found for", ticker, "via Google Finance"))
      return(NULL)
    }

    # Remove duplicates and limit to top 10
    results %>%
      distinct(title, .keep_all = TRUE) %>%
      head(10)

  }, error = function(e) {
    message(paste("Error fetching Google Finance news for", ticker, ":", e$message))
    return(NULL)
  })
}

#' Fetch news from Google News via scraping
#'
#' @param query Search query (company name or ticker)
#' @return tibble with news articles
fetch_google_news <- function(query) {
  tryCatch({
    # Google News search URL
    search_url <- paste0(
      "https://news.google.com/search?q=",
      URLencode(query),
      "&hl=en-US&gl=US&ceid=US:en"
    )

    # Add user agent to avoid blocking
    page <- read_html(search_url, user_agent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36")

    # Extract article elements
    articles <- page %>%
      html_nodes('article')

    if (length(articles) == 0) {
      return(NULL)
    }

    # Extract titles
    titles <- articles %>%
      html_nodes('h3, h4') %>%
      html_text() %>%
      str_trim()

    # Extract links
    links <- articles %>%
      html_nodes('a[href^="./articles/"]') %>%
      html_attr('href') %>%
      map_chr(~paste0("https://news.google.com/", str_remove(.x, "^\\.")))

    # Extract time
    times <- articles %>%
      html_nodes('time') %>%
      html_attr('datetime')

    # Parse times
    if (length(times) > 0) {
      published <- as.POSIXct(times, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    } else {
      published <- rep(Sys.time(), length(titles))
    }

    # Ensure all vectors are same length
    min_length <- min(length(titles), length(links), length(published))
    if (min_length == 0) {
      return(NULL)
    }

    tibble(
      title = head(titles, min_length),
      url = head(links, min_length),
      published = head(published, min_length),
      snippet = "",
      source = "Google News",
      query = query
    )

  }, error = function(e) {
    message(paste("Error fetching Google news for", query, ":", e$message))
    return(NULL)
  })
}

#' Fetch news from all sources for a single ticker
#'
#' @param ticker Stock ticker symbol
#' @param company_name Company name for better search results
#' @return tibble with combined news from all sources
fetch_news_for_ticker <- function(ticker, company_name = NULL) {

  # Use company name if provided, otherwise use ticker
  search_query <- company_name %||% ticker

  # Try Google Finance first - most reliable for stock news
  google_finance_news <- fetch_google_finance_news(ticker)
  Sys.sleep(0.5)

  # Add small delays between requests
  nyt_news <- fetch_nyt_news(search_query)
  Sys.sleep(0.5)

  yahoo_news <- fetch_yahoo_news(ticker)
  Sys.sleep(0.5)

  google_news <- fetch_google_news(search_query)
  Sys.sleep(0.5)

  # Combine all sources - Google Finance first priority
  all_news <- bind_rows(google_finance_news, nyt_news, yahoo_news, google_news)

  # Check if we have any data
  if (is.null(all_news) || nrow(all_news) == 0) {
    return(NULL)
  }

  all_news <- all_news %>%
    filter(!is.na(title), nchar(title) > 0) %>%
    arrange(desc(published)) %>%
    distinct(title, .keep_all = TRUE) %>%  # Remove duplicates
    head(10)  # Keep top 10 most recent

  if (nrow(all_news) == 0) {
    return(NULL)
  }

  all_news %>%
    mutate(ticker = ticker)
}

#' Safely fetch news for multiple tickers with smart caching
#'
#' @param tickers Vector of ticker symbols
#' @param stock_data Optional stock data with company names
#' @param force_refresh Force refresh even if cache is valid (default FALSE)
#' @return List with news data by ticker
safely_fetch_news <- function(tickers, stock_data = NULL, force_refresh = FALSE) {

  cache_file <- "data/news_cache.rds"
  cache_meta_file <- "data/news_cache_meta.rds"

  # Check if we should use cached data
  use_cache <- FALSE

  if (!force_refresh && NEWS_CACHE_HOURS > 0) {
    if (file.exists(cache_file) && file.exists(cache_meta_file)) {
      tryCatch({
        cache_meta <- readRDS(cache_meta_file)
        cache_age_hours <- as.numeric(difftime(Sys.time(), cache_meta$timestamp, units = "hours"))

        if (cache_age_hours < NEWS_CACHE_HOURS) {
          use_cache <- TRUE
          message(sprintf("Using cached news data (%.1f hours old, valid for %d hours)",
                         cache_age_hours, NEWS_CACHE_HOURS))
        } else {
          message(sprintf("Cache expired (%.1f hours old, max %d hours) - fetching fresh data",
                         cache_age_hours, NEWS_CACHE_HOURS))
        }
      }, error = function(e) {
        message("Error reading cache metadata - will fetch fresh data")
      })
    }
  } else if (force_refresh) {
    message("Force refresh requested - fetching fresh data")
  }

  # Load from cache if valid
  if (use_cache) {
    return(readRDS(cache_file))
  }

  # Otherwise fetch fresh data
  news_by_ticker <- list()

  for (ticker in tickers) {
    # Get company name if available
    company_name <- NULL
    if (!is.null(stock_data)) {
      company_row <- stock_data %>% filter(ticker == !!ticker)
      if (nrow(company_row) > 0) {
        company_name <- company_row$company_name[1]
      }
    }

    tryCatch({
      news <- fetch_news_for_ticker(ticker, company_name)
      if (!is.null(news) && nrow(news) > 0) {
        news_by_ticker[[ticker]] <- news
      }
    }, error = function(e) {
      message(paste("Error fetching news for", ticker, ":", e$message))
    })

    # Be respectful with request rate
    Sys.sleep(1)
  }

  # Try to load old cached news if nothing was fetched
  if (length(news_by_ticker) == 0) {
    if (file.exists(cache_file)) {
      message("No news fetched - falling back to old cache")
      news_by_ticker <- readRDS(cache_file)
    }
  } else {
    # Save the fresh news data and metadata
    dir.create("data", showWarnings = FALSE, recursive = TRUE)
    saveRDS(news_by_ticker, cache_file)
    saveRDS(list(timestamp = Sys.time(), tickers = tickers), cache_meta_file)
    message(sprintf("Cached %d tickers of news data", length(news_by_ticker)))
  }

  return(news_by_ticker)
}

#' Perform basic sentiment analysis on news headlines
#'
#' @param news_data tibble with news articles
#' @return tibble with sentiment scores
analyze_news_sentiment <- function(news_data) {

  # Simple sentiment word lists
  positive_words <- c(
    "surge", "soar", "jump", "gain", "rise", "up", "high", "beat",
    "profit", "growth", "strong", "success", "win", "bull", "record",
    "breakthrough", "innovation", "boom", "rally", "upgrade", "outperform"
  )

  negative_words <- c(
    "fall", "drop", "plunge", "decline", "loss", "down", "low", "miss",
    "weak", "concern", "worry", "risk", "bear", "crash", "slump",
    "disappoint", "cut", "downgrade", "underperform", "lawsuit", "investigation"
  )

  news_data %>%
    mutate(
      title_lower = str_to_lower(title),
      snippet_lower = str_to_lower(snippet),
      combined_text = paste(title_lower, snippet_lower),

      # Count positive and negative words
      positive_count = map_int(combined_text, function(text) {
        sum(str_detect(text, positive_words))
      }),

      negative_count = map_int(combined_text, function(text) {
        sum(str_detect(text, negative_words))
      }),

      # Calculate sentiment score (-1 to 1)
      sentiment_score = case_when(
        positive_count + negative_count == 0 ~ 0,
        TRUE ~ (positive_count - negative_count) / (positive_count + negative_count)
      ),

      sentiment_label = case_when(
        sentiment_score > 0.2 ~ "Positive",
        sentiment_score < -0.2 ~ "Negative",
        TRUE ~ "Neutral"
      )
    ) %>%
    select(-title_lower, -snippet_lower, -combined_text)
}

#' Get aggregated sentiment for a ticker
#'
#' @param ticker Stock ticker symbol
#' @param news_by_ticker List of news data by ticker
#' @return List with sentiment metrics
get_ticker_sentiment <- function(ticker, news_by_ticker) {

  if (is.null(news_by_ticker[[ticker]]) || nrow(news_by_ticker[[ticker]]) == 0) {
    return(list(
      ticker = ticker,
      avg_sentiment = 0,
      sentiment_label = "Neutral",
      article_count = 0
    ))
  }

  news_with_sentiment <- analyze_news_sentiment(news_by_ticker[[ticker]])

  list(
    ticker = ticker,
    avg_sentiment = mean(news_with_sentiment$sentiment_score, na.rm = TRUE),
    sentiment_label = case_when(
      mean(news_with_sentiment$sentiment_score, na.rm = TRUE) > 0.2 ~ "Positive",
      mean(news_with_sentiment$sentiment_score, na.rm = TRUE) < -0.2 ~ "Negative",
      TRUE ~ "Neutral"
    ),
    article_count = nrow(news_with_sentiment),
    positive_count = sum(news_with_sentiment$sentiment_label == "Positive"),
    negative_count = sum(news_with_sentiment$sentiment_label == "Negative"),
    neutral_count = sum(news_with_sentiment$sentiment_label == "Neutral")
  )
}
