# Volatility Index Analysis

Volatility Index VIX short and medium term analysis using R.

Downloads ^VIX9D, ^VIX6M, and ^GSPC from Yahoo Finance, flags backwardation
(when the 9-day VIX is above the 6-month VIX), and plots the S&P 500 against
the VIX term structure.

## Run

```bash
Rscript vix_short_long.R
```

Requires R with packages: quantmod, xts, zoo, ggplot2, patchwork.

Charts and CSVs are written to `output/`.
