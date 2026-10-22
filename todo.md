# todo.md

Open items from the 2026-10-14 accuracy audit. Fixed items are in git history.

## Accuracy
- [ ] movers_calculator.R:28 - price_score is relative to the day's biggest mover, so a 0.5% move can score 100 on a quiet day. Scale against a fixed threshold (e.g. abs(change_pct)/5*100, capped).
- [ ] movers_calculator.R:15 - 0.4/0.3/0.3 weights are arbitrary; volatility (day range) and |change_pct| are collinear, double-counting price movement.
- [x] Volume change unified: session volume vs prior-20-session mean, intraday pro-rated by elapsed session (2026-10-14).
- [ ] data_scraper.R - live / daily-archive / weekly modes still define volatility differently (day range vs week range); volume is now consistent.
- [ ] news_scraper.R:478 - keyword sentiment uses substring match ("low" in "allow"). Use word boundaries or tidytext + Loughran-McDonald lexicon.
- [x] Refresh: one batched quote call, fundamentals (market cap, dividends, splits) cached 24h, history cache updated incrementally from the last cached session. Manual refresh 60s -> 10s warm (2026-10-15).
- [x] Archive now written on every weekday refresh; 180-day history cached 6h on disk; archived dates listed under the date picker (2026-10-14).
- [ ] data_scraper.R:189 - stale stock_cache.rds served with no age warning on fetch failure.
- [ ] is_trading_day() ignores NYSE holidays (use timeDate::holidayNYSE).
- [x] News now comes from the logged-in Yahoo pages through the gstack headless browser (fetch_yahoo_news_browse, fetch_yahoo_market_news); HTTP scrapers are fallback only (2026-10-15). Needs /setup-browser-cookies for yahoo.com when the session expires.
- [ ] Yahoo cookie expiry is silent: the browser fetch returns 0 rows and the app falls back to the flaky scrapers. Detect the logged-out state and warn in the UI.

## Market Risk tab
- [ ] Add FINRA margin debt (manual CSV import; not on FRED).
- [ ] Add Shiller CAPE (Shiller's Yale xls, monthly).
- [ ] Block-bootstrap confidence intervals on bucket probabilities (overlapping 12-month windows).
- [x] Bond market: MOVE, IG OAS, real yields, fed funds change added 2026-10-14.
- [ ] Alert when stress_score crosses 30 while fragility >= 50.
- [x] HY OAS proxy (Baa-10y scaled) for pre-2023 months; stress/fragility lines visible by default; 10% correction bands (2026-10-15).
- [ ] IG OAS still has only ~3 years of history (FRED). Candidate proxy: AAA10Y or BAA-AAA.
- [ ] Composite is an equal-weight mean over 16 indicators; consider max(stress, fragility) or a weighted form so a one-layer extreme is not averaged away.

## Cleanup
- [ ] Dead code: get_top_movers, compare_to_previous, generate_market_assessment, summarize_market, list_archive_dates, plot_volume_history.
- [x] History fetched once per refresh (fetch_history_for_tickers) and reused by all methods and charts. 2026-10-14.
- [ ] `forecast` package is listed in docs but not used or installed.
