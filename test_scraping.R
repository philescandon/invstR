# Test Script for Data Scraping Functionality
# This script tests the core data fetching modules

library(tidyverse)

# Source the modules
source("R/data_scraper.R")

cat("Testing Market Movers Dashboard Data Scraping...\n\n")

# Test with a small set of tickers
test_tickers <- c("AAPL", "MSFT", "NVDA")

cat("Fetching data for test tickers:", paste(test_tickers, collapse = ", "), "\n\n")

# Test stock data fetching
cat("1. Testing stock data fetching...\n")
result <- safely_fetch_stock_data(test_tickers)

if (!is.null(result$data)) {
  cat("✓ Successfully fetched data for", nrow(result$data), "tickers\n")
  print(result$data %>% select(ticker, company_name, price, change_pct, volume))
  cat("\n")
} else {
  cat("✗ Failed to fetch stock data\n")
  if (!is.null(result$error)) {
    cat("Error:", result$error, "\n")
  }
}

# Test company profile
cat("\n2. Testing company profile fetching...\n")
profile <- fetch_company_profile("AAPL")
cat("Company:", profile$ticker, "\n")
cat("Sector:", profile$sector, "\n")
cat("Description length:", nchar(profile$description), "characters\n")

# Test historical data
cat("\n3. Testing historical data fetching...\n")
historical <- fetch_historical_data("AAPL")
if (!is.null(historical)) {
  cat("✓ Successfully fetched", nrow(historical), "days of historical data\n")
  cat("Date range:", min(historical$date), "to", max(historical$date), "\n")
} else {
  cat("✗ Failed to fetch historical data\n")
}

cat("\n==============================================\n")
cat("Data scraping test complete!\n")
cat("==============================================\n")
