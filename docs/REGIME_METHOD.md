### How the risk score works

Sixteen indicators, each scored 0 (calm), 1 (watch), or 2 (danger) against fixed thresholds listed in the table above. The composite is the mean score scaled to 0-100. Two layers:

- **Stress** (VIX, MOVE bond volatility, high-yield and investment-grade spreads and their 3-month changes, Sahm rule, yield curve, S&P vs 200-day, breadth) moves fast and says whether a decline is under way.
- **Fragility** (corporate equity / GDP, S&P vs its 10-year average, 12-month change in the 10-year nominal and real yield, 10-year real yield level, 12-month change in fed funds) moves slowly and says how far a decline can go once it starts.

Bond-market coverage: rates (nominal and real level and change), policy (fed funds change), curve (10y-3m), credit (IG and HY spreads), and bond volatility (MOVE). Not covered: term premium estimates, Treasury auction tails, dealer balance-sheet and liquidity measures. None of those has a clean free daily series.

The probability is empirical: for every month since 1960 we compute the score, then check whether the S&P 500 fell 20% or more from that month's close at any point in the next 12 months. The probability shown is the share of past months in today's bucket where that happened. It is a base rate, not a forecast.

**Data:** FRED (VIXCLS, T10Y2Y, T10Y3M, BAMLH0A0HYM2, SAHMREALTIME, UNRATE, DFF, DGS10, DFII10, BAMLC0A0CM, NCBEILQ027S, GDP) and Yahoo Finance (^GSPC, ^MOVE, RSP, SPY). Refreshed every 6 hours.

**Limits:**

- Thresholds are the commonly cited ones, chosen by judgment, not fitted. The fragility cut-offs (60% / 90% above 10-year average) are near the 75th and 90th historical percentiles, so there is mild in-sample knowledge in them.
- Months overlap (each 12-month window shares 11 months with the next), so the effective sample is far smaller than the month count suggests. Buckets with under 30 months are unreliable.
- High-yield spread history on FRED starts in 1997, breadth (RSP) and MOVE in 2003, TIPS real yields in 2003. FRED retains only about three years of the IG spread series, so it shapes today's reading but barely enters the backtest. Earlier months are scored on fewer indicators.
- Things this model cannot see and that you should check by hand: margin debt (FINRA, monthly), Shiller CAPE, forward P/E, index concentration, and Fed policy direction. See `docs/MARKET_CONTEXT.md` for the sourced snapshot from the last review.

Designed and Architected by: Phillip Escandon
