# Volatility Index Analysis: VIX 9-day vs 6-month and the S&P 500
#
# Downloads live Yahoo Finance data, flags backwardation (9-day VIX above
# 6-month VIX), plots the term structure against the S&P 500, backtests
# lagged Contango signals versus buy & hold, and writes charts plus CSV
# exports to output/ next to this script.

suppressPackageStartupMessages({
  library(quantmod)
  library(xts)
  library(zoo)
  library(TTR)
  library(ggplot2)
  library(patchwork)
})

options(getSymbols.warning4.0 = FALSE)
options(getSymbols.yahoo.warning = FALSE)

# Resolve paths relative to this script, even when Rscript is run
# from another working directory.
get_script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) == 1) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg))))
  }
  ofile <- tryCatch(sys.frames()[[1]]$ofile, error = function(e) NULL)
  if (!is.null(ofile)) {
    return(dirname(normalizePath(ofile)))
  }
  getwd()
}

script_dir <- get_script_dir()
output_dir <- file.path(script_dir, "output")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# --- Backtest parameters -----------------------------------------------------
# One-way transaction cost matches backtrader_vix_spx.py:
# 0.05% commission + 0.02% slippage, charged on each entry and each exit.
initial_capital     <- 10000
one_way_cost        <- 0.0007
sma_lookback        <- 10
trading_days_per_year <- 252

# --- Data: Yahoo Finance (replaces retired Quandl CBOE/CHRIS feeds) ----------
# ^VIX6M  = 6-month VIX  (was CBOE/VXMT)
# ^VIX9D  = 9-day VIX    (was CBOE/VXST)
# ^GSPC   = S&P 500      (was CHRIS/CME_SP1 futures)
from_date <- as.Date("2011-01-01")

vix_m <- getSymbols("^VIX6M", src = "yahoo", from = from_date, auto.assign = FALSE)
vix_s <- getSymbols("^VIX9D", src = "yahoo", from = from_date, auto.assign = FALSE)
spx   <- getSymbols("^GSPC",  src = "yahoo", from = from_date, auto.assign = FALSE)

vix_m <- Cl(vix_m)
vix_s <- Cl(vix_s)
spx   <- Cl(spx)

# Merge on common trading days only; do not back-fill missing prints.
# merge.xts() honours join= only for a two-object merge, so do it pairwise.
data <- merge.xts(spx, vix_s, join = "inner")
data <- merge.xts(data, vix_m, join = "inner")
data <- na.omit(data)
colnames(data) <- c("indice", "short", "medium")

data$diff <- data$medium - data$short
data$neg  <- ifelse(data$diff < 0, 1L, 0L)

if (nrow(data) == 0) {
  stop("No overlapping observations after merging ^GSPC, ^VIX9D, and ^VIX6M.")
}

# data.frame for ggplot2, with a discrete regime factor (not 0/1 continuous).
df <- data.frame(
  date    = as.Date(index(data)),
  indice  = as.numeric(data$indice),
  short   = as.numeric(data$short),
  medium  = as.numeric(data$medium),
  diff    = as.numeric(data$diff),
  neg     = as.integer(as.numeric(data$neg)),
  stringsAsFactors = FALSE
)
df$regime <- factor(
  ifelse(df$neg == 1L, "Backwardation", "Contango"),
  levels = c("Contango", "Backwardation")
)

if (interactive()) {
  View(df)
}

# --- Console summary ---------------------------------------------------------
n_days   <- nrow(df)
n_back   <- sum(df$regime == "Backwardation")
pct_back <- 100 * n_back / n_days
latest   <- df[n_days, ]

cat("=== VIX short / long summary ===\n")
cat(sprintf("Date range:      %s to %s\n",
            format(df$date[1], "%Y-%m-%d"),
            format(df$date[n_days], "%Y-%m-%d")))
cat(sprintf("Trading days:    %d\n", n_days))
cat(sprintf("Latest date:     %s\n", format(latest$date, "%Y-%m-%d")))
cat(sprintf("  S&P 500:       %.2f\n", latest$indice))
cat(sprintf("  VIX 9D:        %.2f\n", latest$short))
cat(sprintf("  VIX 6M:        %.2f\n", latest$medium))
cat(sprintf("  Diff (6M-9D):  %.2f\n", latest$diff))
cat(sprintf("  Regime:        %s\n", as.character(latest$regime)))
cat(sprintf("Backwardation:   %d days (%.1f%%)\n", n_back, pct_back))

# --- Shared plot style -------------------------------------------------------
regime_colours <- c(Contango = "#1a5276", Backwardation = "#e67e22")
vix_breaks     <- c("VIX 9D", "VIX 6M")
vix_colours    <- c("VIX 9D" = "#c0392b", "VIX 6M" = "#2471a3")

theme_vix <- theme_minimal(base_size = 11) +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(colour = "grey30"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank(),
    axis.title       = element_text(size = 10),
    plot.margin      = margin(8, 12, 8, 8)
  )

# Scale S&P 500 onto the VIX range so both can share the overlay, with a
# secondary axis showing the true index level.
k <- max(df$indice, na.rm = TRUE) / max(c(df$short, df$medium), na.rm = TRUE)

# 1. Single overlay: scaled S&P 500 coloured by regime, plus VIX 9D / 6M.
p_overlay <- ggplot(df, aes(x = date)) +
  geom_line(aes(y = indice / k, colour = regime, group = 1), linewidth = 0.45) +
  geom_line(aes(y = short, linetype = "VIX 9D"),
            colour = vix_colours[["VIX 9D"]], linewidth = 0.55) +
  geom_line(aes(y = medium, linetype = "VIX 6M"),
            colour = vix_colours[["VIX 6M"]], linewidth = 0.55) +
  scale_colour_manual(values = regime_colours, name = "S&P 500 regime") +
  scale_linetype_manual(
    values = c("VIX 9D" = "solid", "VIX 6M" = "solid"),
    breaks = vix_breaks,
    name   = "VIX"
  ) +
  scale_y_continuous(
    name = "VIX",
    sec.axis = sec_axis(~ . * k, name = "S&P 500")
  ) +
  guides(
    colour   = guide_legend(order = 1, override.aes = list(linewidth = 1)),
    linetype = guide_legend(order = 2, override.aes = list(
      colour    = unname(vix_colours[vix_breaks]),
      linewidth = 1
    ))
  ) +
  labs(
    title    = "S&P 500 and the VIX term structure",
    subtitle = "S&P 500 coloured by Contango vs Backwardation (VIX 9D above VIX 6M)",
    x        = "Date"
  ) +
  theme_vix

# 2. Two-panel: S&P 500 (unscaled) + VIX 9D / 6M.
p_spx <- ggplot(df, aes(x = date)) +
  geom_line(aes(y = indice, colour = regime, group = 1), linewidth = 0.45) +
  scale_colour_manual(values = regime_colours, name = "Regime") +
  labs(title = "S&P 500", y = "Index", x = NULL) +
  theme_vix

p_vix <- ggplot(df, aes(x = date)) +
  geom_line(aes(y = short,  colour = "VIX 9D"), linewidth = 0.55) +
  geom_line(aes(y = medium, colour = "VIX 6M"), linewidth = 0.55) +
  scale_colour_manual(values = vix_colours, breaks = vix_breaks, name = NULL) +
  labs(title = "VIX 9-Day and 6-Month", y = "VIX", x = "Date") +
  theme_vix

p_2panel <- p_spx / p_vix +
  plot_annotation(
    title    = "S&P 500 vs VIX 9-Day and 6-Month",
    subtitle = "Index line coloured by Contango vs Backwardation",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(colour = "grey30")
    )
  )

# 3. Three-panel: the two-panel charts plus smoothed VIX curves.
p_smooth <- ggplot(df, aes(x = date)) +
  geom_smooth(aes(y = short,  colour = "VIX 9D"),
              se = FALSE, linewidth = 0.8,
              method = "gam", formula = y ~ s(x, bs = "cs")) +
  geom_smooth(aes(y = medium, colour = "VIX 6M"),
              se = FALSE, linewidth = 0.8,
              method = "gam", formula = y ~ s(x, bs = "cs")) +
  scale_colour_manual(values = vix_colours, breaks = vix_breaks, name = NULL) +
  labs(title = "Smoothed VIX 9-Day and 6-Month", y = "VIX", x = "Date") +
  theme_vix +
  theme(legend.position = "none")

p_3panel <- p_spx / p_vix / p_smooth +
  plot_annotation(
    title    = "S&P 500, VIX term structure, and smoothed VIX curves",
    subtitle = "Backwardation is when the 9-day VIX is above the 6-month VIX",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(colour = "grey30")
    )
  )

# --- Save charts and CSVs ----------------------------------------------------
ggsave(file.path(output_dir, "vix_short_long_overlay.png"),
       p_overlay, width = 12, height = 6.5, dpi = 120, bg = "white")
ggsave(file.path(output_dir, "vix_short_long_2panel.png"),
       p_2panel, width = 12, height = 8, dpi = 120, bg = "white")
ggsave(file.path(output_dir, "vix_short_long_3panel.png"),
       p_3panel, width = 12, height = 10.5, dpi = 120, bg = "white")

# Same two exports as the original script, with a proper Date column
# and values rounded to two decimals.
export <- data[, c("indice", "short", "medium", "diff", "neg")]
export$indice <- round(export$indice, 2)
export$short  <- round(export$short, 2)
export$medium <- round(export$medium, 2)
export$diff   <- round(export$diff, 2)

write.zoo(export,
          file = file.path(output_dir, "spy_vixshort_vixlong.csv"),
          sep = ",", index.name = "Date")

data3 <- merge.xts(export$indice, export$diff)
data3$indice2 <- export$indice
data3$indice3 <- export$indice
data3$indice4 <- export$indice
colnames(data3) <- c("indice", "diff", "indice2", "indice3", "indice4")

if (interactive()) {
  View(data3)
}

write.zoo(data3,
          file = file.path(output_dir, "prova_spy_repeated.csv"),
          sep = ",", index.name = "Date")

# --- Backtest: lagged Contango signals vs buy & hold -------------------------
# Signal at day-t close sets the position held during day t+1 (no look-ahead).
# All three series share the same date range, starting on the first day the
# lagged 10-day SMA signal is valid. Costs are applied multiplicatively on
# each position change. Buy & hold pays the one-way entry cost once on day 1.

run_backtest <- function(market_ret, position, cost, initial) {
  n <- length(position)
  prev_pos <- c(0, position[-n])
  turnover <- abs(position - prev_pos)
  strat_ret <- (1 + position * market_ret) * (1 - cost * turnover) - 1
  equity <- initial * cumprod(1 + strat_ret)
  drawdown <- equity / cummax(equity) - 1
  list(ret = strat_ret, equity = equity, drawdown = drawdown,
       position = position, turnover = turnover)
}

trade_stats <- function(strat_ret, position) {
  dpos <- diff(c(0, position))
  entries <- which(dpos == 1)
  exits   <- which(dpos == -1)
  n_rt <- min(length(entries), length(exits))
  if (n_rt == 0L) {
    return(list(trades = 0L, win_rate = NA_real_))
  }
  equity <- cumprod(1 + strat_ret)
  wins <- 0L
  for (i in seq_len(n_rt)) {
    entry <- entries[i]
    exit  <- exits[i]
    eq_before <- if (entry == 1L) 1 else equity[entry - 1L]
    if (equity[exit] / eq_before - 1 > 0) {
      wins <- wins + 1L
    }
  }
  list(trades = as.integer(n_rt), win_rate = 100 * wins / n_rt)
}

summarise_backtest <- function(name, bt, dates, initial, periods_per_year) {
  n <- length(bt$ret)
  final_value <- as.numeric(bt$equity[n])
  total_return <- final_value / initial - 1
  cagr <- (final_value / initial)^(periods_per_year / n) - 1
  vol <- sd(bt$ret) * sqrt(periods_per_year)
  sharpe <- if (sd(bt$ret) == 0) {
    NA_real_
  } else {
    mean(bt$ret) / sd(bt$ret) * sqrt(periods_per_year)
  }
  max_dd <- min(bt$drawdown)
  calmar <- if (max_dd == 0) NA_real_ else cagr / abs(max_dd)
  time_in_market <- 100 * mean(bt$position)
  trades <- trade_stats(bt$ret, bt$position)
  current_pos <- if (bt$position[n] == 1) "Long" else "Flat"
  list(
    strategy        = name,
    start           = dates[1],
    end             = dates[n],
    n_days          = n,
    final_value     = final_value,
    total_return    = 100 * total_return,
    cagr            = 100 * cagr,
    ann_vol         = 100 * vol,
    sharpe          = sharpe,
    max_dd          = 100 * abs(max_dd),
    calmar          = calmar,
    time_in_market  = time_in_market,
    trades          = trades$trades,
    win_rate        = trades$win_rate,
    current_position = current_pos
  )
}

indice_n  <- as.numeric(data$indice)
diff_n    <- as.numeric(data$diff)
sma10_n   <- as.numeric(SMA(data$diff, n = sma_lookback))
n_all     <- length(indice_n)

# Close-to-close S&P 500 return earned during day t.
market_ret_all <- c(NA_real_, indice_n[-1] / indice_n[-n_all] - 1)

# Day-t close signal; the position held during day t is the lagged signal.
signal_raw_all <- as.integer(diff_n >= 0)
signal_sma_all <- ifelse(is.na(sma10_n), NA_integer_, as.integer(sma10_n >= 0))
pos_raw_all    <- c(NA_integer_, signal_raw_all[-n_all])
pos_sma_all    <- c(NA_integer_, signal_sma_all[-n_all])

# First comparable day: lagged SMA-10 signal is valid (and market return exists).
valid <- !is.na(sma10_n) & !is.na(pos_sma_all) & !is.na(market_ret_all)
if (!any(valid)) {
  stop("Not enough data to backtest once the 10-day SMA signal has been lagged.")
}

bt_dates   <- as.Date(index(data)[valid])
bt_ret     <- market_ret_all[valid]
bt_pos_raw <- as.integer(pos_raw_all[valid])
bt_pos_sma <- as.integer(pos_sma_all[valid])
bt_pos_bh  <- rep(1L, length(bt_ret))

bt_raw <- run_backtest(bt_ret, bt_pos_raw, one_way_cost, initial_capital)
bt_sma <- run_backtest(bt_ret, bt_pos_sma, one_way_cost, initial_capital)
bt_bh  <- run_backtest(bt_ret, bt_pos_bh,  one_way_cost, initial_capital)

stats <- list(
  summarise_backtest("Contango (raw)",    bt_raw, bt_dates, initial_capital, trading_days_per_year),
  summarise_backtest("Contango (SMA-10)", bt_sma, bt_dates, initial_capital, trading_days_per_year),
  summarise_backtest("Buy & Hold",        bt_bh,  bt_dates, initial_capital, trading_days_per_year)
)

fmt_num <- function(x, digits = 2, comma = FALSE) {
  if (length(x) != 1 || is.na(x)) return("n/a")
  val <- formatC(x, digits = digits, format = "f", big.mark = if (comma) "," else "")
  val
}

fmt_int <- function(x) {
  if (length(x) != 1 || is.na(x)) return("n/a")
  formatC(as.integer(x), format = "d", big.mark = ",")
}

metric_row <- function(label, extractor) {
  c(label, vapply(stats, extractor, character(1)))
}

table_rows <- rbind(
  metric_row("Final value",         function(s) fmt_num(s$final_value, 2, TRUE)),
  metric_row("Total return (%)",    function(s) fmt_num(s$total_return, 2)),
  metric_row("CAGR (%)",            function(s) fmt_num(s$cagr, 2)),
  metric_row("Ann. Volatility (%)", function(s) fmt_num(s$ann_vol, 2)),
  metric_row("Sharpe (rf = 0)",     function(s) fmt_num(s$sharpe, 2)),
  metric_row("Max Drawdown (%)",    function(s) fmt_num(s$max_dd, 2)),
  metric_row("Calmar",              function(s) fmt_num(s$calmar, 2)),
  metric_row("Time in Market (%)",  function(s) fmt_num(s$time_in_market, 1)),
  metric_row("Round-trip Trades",   function(s) fmt_int(s$trades)),
  metric_row("Win Rate (%)",        function(s) fmt_num(s$win_rate, 1)),
  metric_row("Current Position",    function(s) s$current_position)
)
colnames(table_rows) <- c("Metric", vapply(stats, function(s) s$strategy, character(1)))
rownames(table_rows) <- NULL

col_widths <- vapply(seq_len(ncol(table_rows)), function(j) {
  max(nchar(c(colnames(table_rows)[j], table_rows[, j])))
}, integer(1))

pad_cell <- function(text, width, left = FALSE) {
  if (left) {
    sprintf(paste0("%-", width, "s"), text)
  } else {
    sprintf(paste0("%", width, "s"), text)
  }
}

header <- paste(pad_cell(colnames(table_rows)[1], col_widths[1], TRUE),
                pad_cell(colnames(table_rows)[2], col_widths[2]),
                pad_cell(colnames(table_rows)[3], col_widths[3]),
                pad_cell(colnames(table_rows)[4], col_widths[4]))
rule <- paste(rep("-", nchar(header)), collapse = "")
cat("\n=== Backtest summary ===\n")
cat(sprintf("Date range:       %s to %s (%s trading days)\n",
            format(bt_dates[1], "%Y-%m-%d"),
            format(bt_dates[length(bt_dates)], "%Y-%m-%d"),
            formatC(length(bt_dates), format = "d", big.mark = ",")))
cat(sprintf("Initial capital:  %s\n", fmt_num(initial_capital, 0, TRUE)))
cat(sprintf("One-way cost:     %.2f%%  (0.05%% commission + 0.02%% slippage)\n",
            100 * one_way_cost))
cat("Signal timing:    day-t close sets the position held during day t+1\n")
cat("Strategies:       long S&P 500 in Contango, flat in Backwardation\n")
cat("\n")
cat(header, "\n", sep = "")
cat(rule, "\n", sep = "")
for (i in seq_len(nrow(table_rows))) {
  cat(pad_cell(table_rows[i, 1], col_widths[1], TRUE),
      pad_cell(table_rows[i, 2], col_widths[2]),
      pad_cell(table_rows[i, 3], col_widths[3]),
      pad_cell(table_rows[i, 4], col_widths[4]),
      "\n", sep = " ")
}

# Actionable stance after the latest close (this bar's signal = next session).
last_i      <- n_all
last_date   <- as.Date(index(data)[last_i])
last_sma    <- sma10_n[last_i]
last_sig_raw <- signal_raw_all[last_i]
last_sig_sma <- signal_sma_all[last_i]
held_raw    <- pos_raw_all[last_i]
held_sma    <- pos_sma_all[last_i]
label_pos   <- function(x) if (is.na(x)) "n/a" else if (x == 1) "Long" else "Flat"

cat("\nLatest bar:\n")
cat(sprintf("  Date:                  %s\n", format(last_date, "%Y-%m-%d")))
cat(sprintf("  Diff (6M-9D):          %.2f\n", diff_n[last_i]))
cat(sprintf("  SMA-10 of diff:        %.2f\n", last_sma))
cat(sprintf("  Raw signal (next day): %s\n", label_pos(last_sig_raw)))
cat(sprintf("  SMA-10 signal (next):  %s\n", label_pos(last_sig_sma)))
cat(sprintf("  Position held today:   raw %s | SMA-10 %s | buy & hold Long\n",
            label_pos(held_raw), label_pos(held_sma)))

# CSV: one column per strategy, one row per metric (same layout as the table).
summary_csv <- as.data.frame(table_rows, stringsAsFactors = FALSE)
# Prepend date-range metadata as the first rows for a self-contained file.
meta_rows <- data.frame(
  Metric = c("Date start", "Date end", "Trading days", "Initial capital", "One-way cost (%)"),
  `Contango (raw)` = c(format(bt_dates[1], "%Y-%m-%d"),
                       format(bt_dates[length(bt_dates)], "%Y-%m-%d"),
                       as.character(length(bt_dates)),
                       as.character(initial_capital),
                       sprintf("%.2f", 100 * one_way_cost)),
  `Contango (SMA-10)` = c(format(bt_dates[1], "%Y-%m-%d"),
                          format(bt_dates[length(bt_dates)], "%Y-%m-%d"),
                          as.character(length(bt_dates)),
                          as.character(initial_capital),
                          sprintf("%.2f", 100 * one_way_cost)),
  `Buy & Hold` = c(format(bt_dates[1], "%Y-%m-%d"),
                   format(bt_dates[length(bt_dates)], "%Y-%m-%d"),
                   as.character(length(bt_dates)),
                   as.character(initial_capital),
                   sprintf("%.2f", 100 * one_way_cost)),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
names(summary_csv) <- names(meta_rows)
summary_out <- rbind(meta_rows, summary_csv)
write.csv(summary_out,
          file = file.path(output_dir, "backtest_summary.csv"),
          row.names = FALSE, quote = TRUE)

# --- Backtest chart: equity curves and drawdowns -----------------------------
strategy_levels  <- c("Contango (raw)", "Contango (SMA-10)", "Buy & Hold")
strategy_colours <- c(
  "Contango (raw)"    = "#1a5276",
  "Contango (SMA-10)" = "#c0392b",
  "Buy & Hold"        = "#7f8c8d"
)

bt_plot_df <- rbind(
  data.frame(date = bt_dates, strategy = "Contango (raw)",
             equity = bt_raw$equity, drawdown = 100 * bt_raw$drawdown,
             stringsAsFactors = FALSE),
  data.frame(date = bt_dates, strategy = "Contango (SMA-10)",
             equity = bt_sma$equity, drawdown = 100 * bt_sma$drawdown,
             stringsAsFactors = FALSE),
  data.frame(date = bt_dates, strategy = "Buy & Hold",
             equity = bt_bh$equity, drawdown = 100 * bt_bh$drawdown,
             stringsAsFactors = FALSE)
)
bt_plot_df$strategy <- factor(bt_plot_df$strategy, levels = strategy_levels)

subtitle_bt <- sprintf(
  "Signal lagged one day; one-way cost %.2f%%; %s to %s",
  100 * one_way_cost,
  format(bt_dates[1], "%d %b %Y"),
  format(bt_dates[length(bt_dates)], "%d %b %Y")
)

p_equity <- ggplot(bt_plot_df, aes(x = date, y = equity, colour = strategy)) +
  geom_line(linewidth = 0.55) +
  scale_colour_manual(values = strategy_colours, name = NULL) +
  scale_y_continuous(labels = function(x) prettyNum(x, big.mark = ",")) +
  labs(
    title = "Equity curves",
    y     = "Growth of 10,000",
    x     = NULL
  ) +
  theme_vix

p_dd <- ggplot(bt_plot_df, aes(x = date, y = drawdown, colour = strategy)) +
  geom_line(linewidth = 0.55) +
  scale_colour_manual(values = strategy_colours, name = NULL) +
  labs(
    title = "Drawdowns",
    y     = "Drawdown (%)",
    x     = "Date"
  ) +
  theme_vix

p_backtest <- p_equity / p_dd +
  plot_layout(guides = "collect") +
  plot_annotation(
    title    = "VIX Contango strategies vs buy & hold",
    subtitle = subtitle_bt,
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(colour = "grey30")
    )
  ) &
  theme(legend.position = "bottom")

ggsave(file.path(output_dir, "vix_short_long_backtest.png"),
       p_backtest, width = 12, height = 8, dpi = 120, bg = "white")

cat(sprintf("Wrote charts and CSVs to %s\n", output_dir))
