# Market Movers Dashboard

A comprehensive R Shiny application for tracking market movements in tech, AI, and defense sectors.

## Market Risk tab (added 2026-10-14)

Macro crash-risk gauge built from FRED and Yahoo data. Ten indicators in two layers (fast "stress", slow "fragility"), scored against fixed thresholds, with an empirical probability of a 20%+ S&P 500 drawdown in the next 12 months computed from 1960-present history. Method and limits: `docs/REGIME_METHOD.md`. Hand-sourced context the app cannot fetch (CAPE, margin debt, concentration): `docs/MARKET_CONTEXT.md`. Open issues: `todo.md`.

## Features

- **Real-time Market Tracking**: Monitor 15 key stocks across tech, AI, and defense sectors
- **Big Movers Analysis**: Identify top market movers based on price change, volume, and volatility
- **Multiple Prediction Models**:
  - Technical indicators (RSI, MACD, Moving Averages, Bollinger Bands)
  - Sentiment analysis from news articles
  - Time series forecasting
  - Combined analysis
- **News Integration**: Automatically fetch and analyze news from NY Times, Yahoo Finance, and Google News
- **Interactive Visualizations**: Built with Plotly for dynamic, responsive charts
- **Scheduled Updates**: Auto-refresh at 8 AM, 12 PM, and 6 PM EST
- **Detailed Company Profiles**: Deep dive into top 3 movers with company background and news

## Tracked Companies

**Big Tech:**
- AAPL (Apple)
- MSFT (Microsoft)
- GOOGL (Alphabet/Google)
- AMZN (Amazon)
- META (Meta/Facebook)

**Semiconductors/AI:**
- NVDA (NVIDIA)
- AMD (Advanced Micro Devices)
- INTC (Intel)

**Tech/EV:**
- TSLA (Tesla)
- ORCL (Oracle)

**Defense:**
- LMT (Lockheed Martin)
- NOC (Northrop Grumman)
- RTX (Raytheon Technologies)
- BA (Boeing)
- PLTR (Palantir)

## Installation

### Prerequisites

```r
# Run the automated install script
source("install_packages.R")

# Or install manually:
install.packages(c(
  "shiny",
  "tidyverse",
  "plotly",
  "DT",
  "rvest",
  "lubridate",
  "bslib",
  "httr",
  "jsonlite",
  "janitor",
  "readr",
  "quantmod",
  "xml2"
))
```

### Setup

1. Clone or download this repository
2. Open R or RStudio
3. Set working directory to the project folder:
   ```r
   setwd("/path/to/invstR")
   ```

## Running the App

### Locally

```r
library(shiny)
runApp()
```

Or in RStudio, open `app.R` and click "Run App"

### Deploy to shinyapps.io

1. Install rsconnect:
   ```r
   install.packages("rsconnect")
   ```

2. Configure your shinyapps.io account:
   ```r
   library(rsconnect)
   rsconnect::setAccountInfo(
     name = "your-account-name",
     token = "your-token",
     secret = "your-secret"
   )
   ```

3. Deploy the app:
   ```r
   rsconnect::deployApp(
     appDir = "/path/to/invstR",
     appName = "market-movers-dashboard",
     forceUpdate = TRUE
   )
   ```

## Project Structure

```
invstR/
├── app.R                    # Main Shiny application
├── R/                       # R modules
│   ├── data_scraper.R      # Stock data scraping functions
│   ├── news_scraper.R      # News scraping and sentiment analysis
│   ├── movers_calculator.R # Big movers calculation logic
│   ├── predictions.R       # Prediction models
│   └── visualizations.R    # Plotly charts and DT tables
├── data/                    # Cached data (auto-generated)
├── www/                     # Static assets (optional)
└── README.md               # This file
```

## How It Works

### Data Collection

1. **Stock Data**: Retrieved using the `quantmod` package from Yahoo Finance
   - Current price, change, volume
   - Day's range, market cap
   - Historical data for technical analysis (30 days)
   - Real-time quotes and OHLCV data

2. **News Data**:
   - NY Times Article Search API (optional, requires API key)
   - Yahoo Finance news pages (web scraping)
   - Google News search results (web scraping)

### Big Movers Calculation

The app calculates a composite "mover score" based on:
- **Price Change %** (40% weight): Absolute percentage change
- **Volume Change %** (30% weight): Volume vs 3-month average
- **Volatility** (30% weight): Day's range as % of current price

Stocks are ranked by this composite score to identify the biggest movers.

### Prediction Methods

1. **Technical Indicators**:
   - Simple Moving Averages (5, 10, 20-day)
   - RSI (Relative Strength Index)
   - MACD (Moving Average Convergence Divergence)
   - Bollinger Bands
   - Momentum indicators

2. **Sentiment Analysis**:
   - Analyzes news headlines and snippets
   - Counts positive/negative keywords
   - Generates sentiment score (-1 to 1)

3. **Time Series Forecast**:
   - Linear regression on recent 7-day trend
   - Projects next-day price movement
   - Includes R-squared confidence metric

4. **Combined Analysis**:
   - Weighted average of all three methods
   - Confidence-based weighting
   - Provides comprehensive prediction

### Scheduled Refresh

The app automatically checks the time every minute and refreshes data at:
- **8:00 AM EST** - Pre-market update
- **12:00 PM EST** - Mid-day update
- **6:00 PM EST** - Post-market update

You can also manually refresh at any time using the "Manual Refresh" button.

## API Keys (Optional)

The app can use the NY Times Article Search API for additional news data. This is **optional** - the app will work without it using Google News and Yahoo Finance.

### To use NY Times API:

1. Get a free API key at https://developer.nytimes.com/

2. Create a `.Renviron` file in the project root (copy from `.Renviron.example`):
   ```bash
   cp .Renviron.example .Renviron
   ```

3. Add your API key to `.Renviron`:
   ```
   NYT_API_KEY=your_actual_api_key_here
   ```

**For deployment to shinyapps.io**:

1. Go to your app settings on shinyapps.io
2. Navigate to "Advanced" → "Environment Variables"
3. Add: `NYT_API_KEY = your_actual_api_key_here`

**Note**: If no API key is set, the app will skip NY Times and use only Google News and Yahoo Finance.

## Error Handling

The app includes robust error handling:
- **Failed data fetches**: Uses cached data from previous run
- **Missing tickers**: Skips and continues with available data
- **News API errors**: Falls back to web scraping only
- **Prediction errors**: Returns "Neutral" with low confidence

All errors are logged and displayed as notifications to the user.

## Caching

Data is automatically cached to `data/` directory:
- `stock_cache.rds` - Stock data
- `news_cache.rds` - News articles

Cache is used when fresh data cannot be fetched, ensuring the app always has data to display.

## Customization

### Change Tracked Tickers

Edit `DEFAULT_TICKERS` in `app.R`:

```r
DEFAULT_TICKERS <- c("AAPL", "MSFT", "GOOGL", ...)  # Add/remove tickers
```

### Adjust Refresh Times

Edit `REFRESH_TIMES` in `app.R`:

```r
REFRESH_TIMES <- c("08:00:00", "12:00:00", "18:00:00")  # 24-hour format
```

### Change Mover Score Weights

Edit weights in `R/movers_calculator.R`:

```r
calculate_big_movers <- function(stock_data,
                                   price_weight = 0.4,      # Adjust these
                                   volume_weight = 0.3,     # Adjust these
                                   volatility_weight = 0.3) # Adjust these
```

## Troubleshooting

### "No data available"

- Check your internet connection
- Verify Yahoo Finance is accessible
- Check R console for error messages
- Try manual refresh

### NY Times API errors

- Verify API key is valid
- Check API rate limits (10 requests/minute for free tier)
- Ensure `httr` and `jsonlite` packages are installed

### Slow performance

- Reduce number of tracked tickers
- Increase delay between requests in scraper functions
- Clear cached data in `data/` directory

### Deployment issues

- Ensure all packages are listed in app dependencies
- Check shinyapps.io logs for specific errors
- Verify file paths are relative, not absolute
- Test locally before deploying

## Best Practices

1. **Respect rate limits**: The app includes delays between requests to avoid overwhelming servers
2. **Use cached data**: Don't refresh too frequently - scheduled 3x/day is reasonable
3. **Monitor API usage**: NY Times API has rate limits
4. **Test locally first**: Always test changes locally before deploying

## Disclaimer

**This application is for informational and educational purposes only.**

- Not financial advice
- Data may be delayed or inaccurate
- Do not use for making investment decisions
- Predictions are for educational purposes only
- Always consult with a qualified financial advisor

## License

This project is open source and available for personal and educational use.

## Support

For issues or questions:
1. Check this README
2. Review error messages in R console
3. Check shinyapps.io logs (if deployed)
4. Verify all dependencies are installed

## Author

Built with R Shiny, Tidyverse, and Plotly following best practices from [Mastering Shiny](https://mastering-shiny.org/).
