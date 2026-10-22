# Market Regime / Crash-Risk Module
# Designed and Architected by: Phillip Escandon
#
# Purpose: pull a small set of well-known macro and market stress indicators,
# score each against documented thresholds, and turn the composite score into
# an EMPIRICAL probability of a >= 20% S&P 500 drawdown over the next 12 months.
#
# Design decisions (kept simple on purpose):
# - Data comes from FRED CSV endpoints (no API key) and Yahoo via quantmod.
# - Every threshold is in one table (REGIME_RULES) so it can be audited/changed.
# - The probability is NOT a guess. It is the historical frequency of a 20%
#   drawdown in the 12 months following months whose composite score was in the
#   same bucket as today. See backtest_regime().

library(quantmod)
library(tidyverse)
library(lubridate)

REGIME_CACHE <- "data/regime_cache.rds"
REGIME_CACHE_HOURS <- 6

# FRED series used. All free, no key.
FRED_SERIES <- c(
  vix        = "VIXCLS",        # CBOE VIX close
  t10y2y     = "T10Y2Y",        # 10y-2y Treasury spread (pct pts)
  t10y3m     = "T10Y3M",        # 10y-3m Treasury spread (pct pts)
  hy_oas     = "BAMLH0A0HYM2",  # ICE BofA US High Yield OAS (pct pts); FRED keeps ~3 years
  baa10y     = "BAA10Y",        # Moody's Baa yield minus 10y Treasury (since 1986); HY proxy
  sahm       = "SAHMREALTIME",  # Sahm rule real-time indicator (pct pts)
  unrate     = "UNRATE",        # Unemployment rate
  fedfunds   = "DFF",           # Effective fed funds rate
  dgs10      = "DGS10",         # 10-year Treasury yield
  real10y    = "DFII10",        # 10-year TIPS real yield (since 2003)
  ig_oas     = "BAMLC0A0CM",    # ICE BofA US Corporate (IG) OAS; FRED keeps ~3 years
  corp_eq    = "NCBEILQ027S",   # Nonfinancial corporate equities, liability ($M, quarterly)
  gdp        = "GDP"            # Nominal GDP ($B, quarterly)
)

# Fetch a FRED series as a tibble(date, value). Retries once because FRED's
# HTTP/2 endpoint occasionally resets the stream.
fetch_fred <- function(series_id, from = as.Date("1960-01-01")) {
  url <- sprintf(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=%s&cosd=%s",
    series_id, format(from, "%Y-%m-%d")
  )
  read_once <- function() {
    df <- read.csv(url, stringsAsFactors = FALSE, na.strings = c(".", "NA", ""))
    tibble(date = as.Date(df[[1]]), value = suppressWarnings(as.numeric(df[[2]]))) %>%
      filter(!is.na(value))
  }
  tryCatch(read_once(), error = function(e) {
    Sys.sleep(1)
    tryCatch(read_once(), error = function(e2) {
      warning(sprintf("FRED fetch failed for %s: %s", series_id, conditionMessage(e2)))
      tibble(date = as.Date(character()), value = numeric())
    })
  })
}

# Fetch S&P 500 daily closes from Yahoo (long history for the backtest).
fetch_sp500 <- function(from = as.Date("1950-01-01")) {
  x <- tryCatch(
    getSymbols("^GSPC", src = "yahoo", from = from, auto.assign = FALSE),
    error = function(e) NULL
  )
  if (is.null(x)) return(tibble(date = as.Date(character()), close = numeric()))
  tibble(date = as.Date(index(x)), close = as.numeric(Cl(x))) %>% filter(!is.na(close))
}

# Equal-weight vs cap-weight ratio (RSP/SPY). Falling ratio = narrow leadership
# (concentration risk). Available since 2003.
fetch_breadth_ratio <- function(from = as.Date("2003-05-01")) {
  get1 <- function(s) tryCatch(getSymbols(s, src = "yahoo", from = from, auto.assign = FALSE),
                               error = function(e) NULL)
  rsp <- get1("RSP"); spy <- get1("SPY")
  if (is.null(rsp) || is.null(spy)) return(tibble(date = as.Date(character()), value = numeric()))
  m <- merge(Ad(rsp), Ad(spy), join = "inner")
  tibble(date = as.Date(index(m)), value = as.numeric(m[, 1] / m[, 2]))
}

# ICE BofAML MOVE index: implied volatility of Treasury options. The bond
# market's VIX. Yahoo history starts late 2002.
fetch_move <- function(from = as.Date("2002-01-01")) {
  x <- tryCatch(suppressWarnings(getSymbols("^MOVE", src = "yahoo", from = from, auto.assign = FALSE)),
                error = function(e) NULL)
  if (is.null(x)) return(tibble(date = as.Date(character()), value = numeric()))
  tibble(date = as.Date(index(x)), value = as.numeric(Cl(x))) %>% filter(!is.na(value))
}

# Load every input series, cached for REGIME_CACHE_HOURS.
load_regime_inputs <- function(force_refresh = FALSE) {
  if (!force_refresh && file.exists(REGIME_CACHE)) {
    cached <- readRDS(REGIME_CACHE)
    age_h <- as.numeric(difftime(Sys.time(), cached$fetched_at, units = "hours"))
    if (age_h < REGIME_CACHE_HOURS) return(cached)
  }
  fred <- map(FRED_SERIES, fetch_fred)
  out <- list(
    fred = fred,
    sp500 = fetch_sp500(),
    breadth = fetch_breadth_ratio(),
    move = fetch_move(),
    fetched_at = Sys.time()
  )
  dir.create(dirname(REGIME_CACHE), showWarnings = FALSE, recursive = TRUE)
  saveRDS(out, REGIME_CACHE)
  out
}

# Build a MONTHLY panel of indicator values (month-end observation of each).
# Derived columns:
#   sp_vs_200dma : % distance of S&P from its 200-day moving average
#   sp_dd_12m    : current drawdown from trailing 12-month high (%)
#   hy_chg_3m    : 3-month change in HY OAS (pct pts) - widening spreads lead crashes
#   breadth_chg_6m: 6-month % change in RSP/SPY ratio
#   curve_uninvert: TRUE if 10y-3m is positive now but was negative in last 12 months
safe_min <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)

build_monthly_panel <- function(inputs) {
  month_end <- function(df, col = "value") {
    df %>% mutate(month = floor_date(date, "month")) %>%
      group_by(month) %>% slice_tail(n = 1) %>% ungroup() %>%
      select(month, !!col := all_of(col))
  }
  sp <- inputs$sp500 %>%
    arrange(date) %>%
    mutate(
      sma200 = zoo::rollmeanr(close, 200, fill = NA),
      sp_vs_200dma = 100 * (close / sma200 - 1),
      high_12m = zoo::rollmaxr(close, 252, fill = NA),
      sp_dd_12m = 100 * (close / high_12m - 1)
    ) %>%
    mutate(month = floor_date(date, "month")) %>%
    group_by(month) %>% slice_tail(n = 1) %>% ungroup() %>%
    select(month, sp_close = close, sp_vs_200dma, sp_dd_12m)

  f <- inputs$fred
  # "Buffett indicator": corporate equity market value / nominal GDP, in %.
  # Equity liability is in $ millions, GDP in $ billions.
  buffett_q <- inner_join(f$corp_eq, f$gdp, by = "date", suffix = c("_eq", "_gdp")) %>%
    transmute(month = floor_date(date, "month"), buffett = value_eq / 1000 / value_gdp * 100)
  panel <- sp %>%
    left_join(month_end(f$vix) %>% rename(vix = value), by = "month") %>%
    left_join(month_end(f$t10y2y) %>% rename(t10y2y = value), by = "month") %>%
    left_join(month_end(f$t10y3m) %>% rename(t10y3m = value), by = "month") %>%
    left_join(month_end(f$hy_oas) %>% rename(hy_oas = value), by = "month") %>%
    left_join(month_end(f$baa10y) %>% rename(baa10y = value), by = "month") %>%
    left_join(month_end(f$sahm) %>% rename(sahm = value), by = "month") %>%
    left_join(month_end(f$unrate) %>% rename(unrate = value), by = "month") %>%
    left_join(month_end(f$fedfunds) %>% rename(fedfunds = value), by = "month") %>%
    left_join(month_end(f$dgs10) %>% rename(dgs10 = value), by = "month") %>%
    left_join(month_end(f$real10y) %>% rename(real10y = value), by = "month") %>%
    left_join(month_end(f$ig_oas) %>% rename(ig_oas = value), by = "month") %>%
    left_join(month_end(inputs$move) %>% rename(move = value), by = "month") %>%
    left_join(buffett_q, by = "month") %>%
    left_join(month_end(inputs$breadth) %>% rename(breadth = value), by = "month") %>%
    arrange(month) %>%
    # Monthly/quarterly series publish with a lag; carry the last known value
    # forward so the current month is not blank.
    fill(sahm, unrate, fedfunds, buffett, .direction = "down")
  # FRED only serves the ICE BofA HY OAS for the last ~3 years. Before that,
  # stand in Moody's Baa-minus-10y spread scaled by the HY/Baa ratio measured
  # over the months where both exist. Without this the stress layer is blind
  # to credit in 2008, 2020 and 2022, and the composite denominator changes
  # when the HY series starts.
  overlap <- panel %>% filter(!is.na(hy_oas), !is.na(baa10y))
  hy_per_baa <- if (nrow(overlap) >= 12) mean(overlap$hy_oas) / mean(overlap$baa10y) else 1.9
  panel <- panel %>%
    mutate(
      hy_is_proxy = is.na(hy_oas) & !is.na(baa10y),
      hy_oas = coalesce(hy_oas, baa10y * hy_per_baa),
      hy_chg_3m = hy_oas - lag(hy_oas, 3),
      breadth_chg_6m = 100 * (breadth / lag(breadth, 6) - 1),
      dgs10_chg_12m = dgs10 - lag(dgs10, 12),
      real10y_chg_12m = real10y - lag(real10y, 12),
      ig_chg_3m = ig_oas - lag(ig_oas, 3),
      fedfunds_chg_12m = fedfunds - lag(fedfunds, 12),
      sp_vs_10y = 100 * (sp_close / zoo::rollmeanr(sp_close, 120, fill = NA) - 1),
      curve_min_12m = zoo::rollapplyr(t10y3m, 12, safe_min, fill = NA),
      curve_uninvert = !is.na(t10y3m) & t10y3m > 0 & !is.na(curve_min_12m) & curve_min_12m < 0
    )
  panel
}

# Scoring rules. Each indicator earns 0 (calm), 1 (watch), or 2 (danger).
# Thresholds are the commonly cited ones; they are documented here so they can
# be challenged. Sources for the thresholds are in docs/REGIME_METHOD.md.
# Two layers:
#   stress    - fast-moving. Tells you a decline is UNDERWAY or imminent.
#   fragility - slow-moving valuation/leverage. Tells you how FAR a decline
#               can go once it starts. 2000 and 2022 had calm stress gauges
#               and extreme fragility; 2008 had both.
REGIME_RULES <- tribble(
  ~indicator,       ~layer,      ~label,                                 ~watch,  ~danger, ~direction,
  "vix",            "stress",    "VIX",                                    20,      30,     "above",
  "hy_oas",         "stress",    "High-yield OAS (pct pts)",               4.0,     5.5,    "above",
  "hy_chg_3m",      "stress",    "HY OAS 3-month change (pct pts)",        0.5,     1.5,    "above",
  "sahm",           "stress",    "Sahm rule (pct pts)",                    0.3,     0.5,    "above",
  "curve_uninvert", "stress",    "Curve un-inverting after inversion",     NA,      NA,     "flag",
  "sp_vs_200dma",   "stress",    "S&P vs 200-day MA (%)",                  0,      -5,      "below",
  "breadth_chg_6m", "stress",    "Equal-weight vs cap-weight, 6-mo (%)",  -3,      -8,      "below",
  "move",           "stress",    "MOVE index (bond volatility)",           120,     150,    "above",
  "ig_oas",         "stress",    "Investment-grade OAS (pct pts)",         1.5,     2.5,    "above",
  "ig_chg_3m",      "stress",    "IG OAS 3-month change (pct pts)",        0.3,     0.75,   "above",
  "buffett",        "fragility", "Corp. equity / GDP (%)",                 150,     200,    "above",
  "sp_vs_10y",      "fragility", "S&P vs 10-year avg price (%)",           60,      90,     "above",
  "dgs10_chg_12m",  "fragility", "10y yield 12-month change (pct pts)",    0.75,    1.5,    "above",
  "real10y",        "fragility", "10y real yield, TIPS (%)",               2.0,     2.5,    "above",
  "real10y_chg_12m","fragility", "10y real yield 12-month change (pct pts)", 0.5,   1.0,    "above",
  "fedfunds_chg_12m","fragility","Fed funds 12-month change (pct pts)",    0.5,     1.5,    "above"
)

score_one <- function(value, watch, danger, direction) {
  if (is.na(value)) return(NA_real_)
  if (direction == "flag") return(if (isTRUE(value)) 2 else 0)
  if (direction == "above") return(if (value >= danger) 2 else if (value >= watch) 1 else 0)
  if (value <= danger) 2 else if (value <= watch) 1 else 0
}

# Score every month in the panel. Composite = mean score across available
# indicators, scaled to 0-100. Using the mean (not sum) keeps early history
# comparable when some series (HY OAS, breadth) did not exist yet.
score_panel <- function(panel) {
  scores <- map_dfc(seq_len(nrow(REGIME_RULES)), function(i) {
    r <- REGIME_RULES[i, ]
    col <- panel[[r$indicator]]
    tibble(!!paste0("s_", r$indicator) :=
             map_dbl(col, score_one, watch = r$watch, danger = r$danger, direction = r$direction))
  })
  sm <- as.matrix(scores)
  layer_score <- function(layer) {
    cols <- paste0("s_", REGIME_RULES$indicator[REGIME_RULES$layer == layer])
    m <- sm[, cols, drop = FALSE]
    ifelse(rowSums(!is.na(m)) >= 2, 100 * rowMeans(m, na.rm = TRUE) / 2, NA_real_)
  }
  panel %>%
    bind_cols(scores) %>%
    mutate(
      n_scored = rowSums(!is.na(sm)),
      stress_score = layer_score("stress"),
      fragility_score = layer_score("fragility"),
      composite = ifelse(n_scored >= 5, 100 * rowMeans(sm, na.rm = TRUE) / 2, NA_real_),
      bucket = cut(composite, breaks = c(-1, 15, 30, 45, 100),
                   labels = c("Low", "Elevated", "High", "Severe"))
    )
}

# Forward outcome: did the S&P fall >= `threshold` % from the current close
# at any point in the next `horizon_m` months?
add_forward_drawdown <- function(scored, inputs, horizon_m = 12, threshold = 20) {
  sp <- inputs$sp500 %>% arrange(date)
  fwd_min <- map_dbl(scored$month, function(m) {
    start <- ceiling_date(m, "month") - 1  # month end
    end <- start %m+% months(horizon_m)
    w <- sp$close[sp$date > start & sp$date <= end]
    if (length(w) < 200) return(NA_real_)  # horizon not yet complete
    min(w)
  })
  scored %>%
    mutate(
      fwd_min = fwd_min,
      fwd_max_dd = 100 * (fwd_min / sp_close - 1),
      crash_next = fwd_max_dd <= -threshold
    )
}

# Backtest: P(>=20% drawdown in next 12m | bucket). Returns a summary table and
# the full scored history.
backtest_regime <- function(inputs, horizon_m = 12, threshold = 20) {
  scored <- build_monthly_panel(inputs) %>% score_panel() %>%
    add_forward_drawdown(inputs, horizon_m, threshold)
  usable <- scored %>% filter(!is.na(composite), !is.na(crash_next))
  by_bucket <- usable %>%
    group_by(bucket) %>%
    summarise(n_months = n(), n_crash = sum(crash_next),
              p_crash = n_crash / n_months, .groups = "drop")
  # Second cut: by fragility alone. Useful when stress is calm but valuations
  # are extreme (the 2000 / 2022 pattern).
  by_fragility <- usable %>%
    filter(!is.na(fragility_score)) %>%
    mutate(frag_bucket = cut(fragility_score, breaks = c(-1, 25, 50, 100),
                             labels = c("Low (0-25)", "Mid (26-50)", "High (51-100)"))) %>%
    group_by(frag_bucket) %>%
    summarise(n_months = n(), n_crash = sum(crash_next),
              p_crash = n_crash / n_months,
              median_fwd_dd = median(fwd_max_dd), .groups = "drop")
  base_rate <- mean(usable$crash_next)
  list(scored = scored, by_bucket = by_bucket, by_fragility = by_fragility, base_rate = base_rate,
       n_months = nrow(usable), horizon_m = horizon_m, threshold = threshold,
       sample_start = min(usable$month), sample_end = max(usable$month))
}

# Current snapshot: latest value and score for each indicator, plus the
# empirical probability for today's bucket.
current_regime <- function(bt) {
  latest <- bt$scored %>% filter(!is.na(composite)) %>% slice_tail(n = 1)
  rows <- map_dfr(seq_len(nrow(REGIME_RULES)), function(i) {
    r <- REGIME_RULES[i, ]
    val <- latest[[r$indicator]]
    tibble(
      Layer = r$layer,
      Indicator = r$label,
      Value = if (r$direction == "flag") ifelse(isTRUE(val), "Yes", "No") else sprintf("%.2f", val),
      Watch = ifelse(is.na(r$watch), "-", as.character(r$watch)),
      Danger = ifelse(is.na(r$danger), "-", as.character(r$danger)),
      Score = latest[[paste0("s_", r$indicator)]]
    )
  })
  p_row <- bt$by_bucket %>% filter(bucket == latest$bucket)
  frag_lab <- cut(latest$fragility_score, breaks = c(-1, 25, 50, 100),
                  labels = c("Low (0-25)", "Mid (26-50)", "High (51-100)"))
  f_row <- bt$by_fragility %>% filter(frag_bucket == frag_lab)
  list(
    p_crash_fragility = if (nrow(f_row)) f_row$p_crash else NA_real_,
    n_fragility = if (nrow(f_row)) f_row$n_months else 0L,
    as_of = latest$month,
    table = rows,
    composite = latest$composite,
    stress_score = latest$stress_score,
    fragility_score = latest$fragility_score,
    bucket = as.character(latest$bucket),
    p_crash = if (nrow(p_row)) p_row$p_crash else NA_real_,
    n_bucket = if (nrow(p_row)) p_row$n_months else 0L,
    base_rate = bt$base_rate,
    sp_dd_12m = latest$sp_dd_12m,
    sp_vs_200dma = latest$sp_vs_200dma
  )
}

# Plain-language positioning guidance keyed to bucket. Deliberately generic:
# the app does not know the user's holdings or tax situation.
regime_guidance <- function(bucket) {
  switch(bucket,
    "Low" = c(
      "Stay invested. Risk indicators are calm.",
      "Rebalance to target weights; trim positions that have grown past their limits.",
      "Keep a 6-12 month cash reserve so you never sell equities under duress."
    ),
    "Elevated" = c(
      "Hold core positions but stop adding to the most crowded names.",
      "Review stop-loss or trailing-stop levels on concentrated single stocks.",
      "Raise cash modestly (e.g. 5-10%) from the largest winners; short T-bills now pay a real yield."
    ),
    "High" = c(
      "Reduce single-stock concentration; move toward broad or equal-weight exposure.",
      "Shift part of equity to Treasuries, T-bills, or short-duration bonds.",
      "Build a shopping list of quality names and the prices you would buy at. Crashes reward prepared buyers."
    ),
    "Severe" = c(
      "Prioritize capital preservation: higher cash and Treasury allocation.",
      "Avoid leverage and margin. Forced selling is how drawdowns become permanent.",
      "Deploy the cash reserve in tranches (e.g. at -20%, -30%, -40%) rather than all at once."
    ),
    c("Insufficient data to produce guidance.")
  )
}

# Composite score over time, with the outcome shown two ways:
#   - grey bands: months when the S&P 500 was 20% or more below its prior peak
#     (an actual bear market in progress)
#   - red strip at the top: months whose composite score was followed by a
#     20%+ decline within 12 months (what the model is trying to predict)
# The S&P 500 itself is on the right axis (log scale) so you can line up
# score peaks with price tops.
plot_regime_history <- function(bt) {
  d <- bt$scored %>% filter(!is.na(composite)) %>%
    mutate(peak = cummax(sp_close), dd_from_peak = 100 * (sp_close / peak - 1),
           in_bear = dd_from_peak <= -20,
           in_corr = dd_from_peak <= -10 & !in_bear)
  # Collapse consecutive months in a state into shaded rectangles
  run_shapes <- function(flag, fill) {
    runs <- rle(flag)
    ends <- cumsum(runs$lengths); starts <- ends - runs$lengths + 1
    map2(starts[runs$values], ends[runs$values], function(a, b) {
      list(type = "rect", xref = "x", yref = "paper", x0 = d$month[a], x1 = d$month[b],
           y0 = 0, y1 = 1, fillcolor = fill, line = list(width = 0))
    })
  }
  shapes <- c(run_shapes(d$in_corr, "rgba(120,120,120,0.08)"),
              run_shapes(d$in_bear, "rgba(120,120,120,0.22)"))
  crash_months <- d %>% filter(crash_next %in% TRUE)
  # Stress and fragility are the signal; the composite averages them and so
  # hides a one-layer extreme (stress-only in 2020, fragility-only now).
  plotly::plot_ly() %>%
    plotly::add_lines(data = d, x = ~month, y = ~sp_close, name = "S&P 500 (right, log)",
                      yaxis = "y2", line = list(color = "#95a5a6", width = 1.5),
                      hovertemplate = "S&P %{y:,.0f}<extra></extra>") %>%
    plotly::add_lines(data = d, x = ~month, y = ~fragility_score, name = "Fragility (how far)",
                      line = list(color = "#e67e22", width = 2)) %>%
    plotly::add_lines(data = d, x = ~month, y = ~stress_score, name = "Stress (how soon)",
                      line = list(color = "#c0392b", width = 2)) %>%
    plotly::add_lines(data = d, x = ~month, y = ~composite, name = "Composite",
                      line = list(color = "#2c3e50", width = 1, dash = "dot")) %>%
    plotly::add_markers(data = crash_months, x = ~month, y = 98,
                        name = "20%+ drop within next 12 mo",
                        marker = list(color = "#c0392b", size = 5, symbol = "square"),
                        hovertemplate = "%{x|%b %Y}: 20%+ drop followed<extra></extra>") %>%
    plotly::layout(
      shapes = shapes,
      yaxis = list(title = "Risk score (0-100)", range = c(0, 100)),
      yaxis2 = list(title = "S&P 500", overlaying = "y", side = "right", type = "log",
                    tickvals = c(100, 300, 1000, 3000, 8000), showgrid = FALSE),
      xaxis = list(title = ""),
      legend = list(orientation = "h", y = -0.12),
      hovermode = "x unified",
      annotations = list(list(x = 0.01, y = 1.04, xref = "paper", yref = "paper",
                              text = "Grey bands = S&P 500 at least 10% (light) or 20% (dark) below its prior peak",
                              showarrow = FALSE, font = list(size = 11, color = "#7f8c8d")))
    )
}
