# Volatility Index Analysis: VIX 9-day vs 6-month and the S&P 500
#
# Downloads live Yahoo Finance data, flags backwardation (9-day VIX above
# 6-month VIX), plots the term structure against the S&P 500, and writes
# charts plus CSV exports to output/ next to this script.

suppressPackageStartupMessages({
  library(quantmod)
  library(xts)
  library(zoo)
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

cat(sprintf("Wrote charts and CSVs to %s\n", output_dir))
