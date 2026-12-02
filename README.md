# Volatility Index Analysis

Volatility Index VIX short and medium term analysis using R.

Downloads ^VIX9D, ^VIX6M, and ^GSPC from Yahoo Finance, flags backwardation
(when the 9-day VIX is above the 6-month VIX), plots the S&P 500 against
the VIX term structure, and backtests lagged Contango signals versus buy
and hold.

## Run

```bash
Rscript vix_short_long.R
```

Requires R with packages: quantmod, xts, zoo, TTR, ggplot2, patchwork.

Charts, backtest results, and CSVs are written to `output/`:

- `vix_short_long_overlay.png`, `vix_short_long_2panel.png`, `vix_short_long_3panel.png`
- `vix_short_long_backtest.png` — equity and drawdown curves for raw Contango, SMA-10 Contango, and buy & hold
- `backtest_summary.csv` — backtest performance table
- `spy_vixshort_vixlong.csv`, `prova_spy_repeated.csv`
