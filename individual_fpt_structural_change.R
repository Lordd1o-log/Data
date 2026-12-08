# ============================================================================
# ECON60138 - Data Analytics for Finance
# Assessment 2 - Individual Analysis (Student ID: 30065129)
# Company: FPT Corporation (FPT.VN) | Period: Jan 2024 - Dec 2025 (FiinPro-X)
# ============================================================================
# This script extends our group report on FPT Corporation using TWO methods
# from Weeks 9-10, focused strictly on FPT (no portfolio analysis):
#
#   PART 1 (Week 9 Part 2): Detecting Structural Change in FPT's Volatility
#     1. 60-day rolling volatility plot (visual first look)
#     2. Formal OLS-CUSUM test on mean return and on volatility (squared returns)
#     3. breakpoints() + BIC check to locate where any shift happened
#     4. Compare full-sample vs post-break risk (volatility & 95% Historical VaR)
#
#   PART 2 (Week 10 Part 1): Individual-Stock Moving-Average Crossover on FPT
#     1. Build a 20-day (fast) vs 60-day (slow) simple moving average signal
#     2. Lag the signal by 1 day to avoid lookahead bias
#     3. Backtest against Buy-and-Hold (full sample, pre-break, and post-break)
#
#   PART 3: Export plain-language charts and one executive R dashboard
#
# Style & workflow directly follow Week 9 Part 2 - R Code.txt and
# Week 10 - R Code.txt.
# ============================================================================

# 1. Load packages -----------------------------------------------------------
user_lib <- Sys.getenv("R_LIBS_USER")
if (nzchar(user_lib) && dir.exists(user_lib)) {
  .libPaths(unique(c(user_lib, .libPaths())))
}

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(ggplot2)
  library(zoo)          # for rollapply(), na.approx()
  library(strucchange)  # for efp(), sctest(), breakpoints()
  library(patchwork)    # for combining plots into one R dashboard
  library(scales)       # for clean percentage and comma labels
})

# Locate dataset.xlsx cleanly whether run from d:/Final_Project or individual/
if (file.exists("dataset.xlsx")) {
  dataset_file <- "dataset.xlsx"
  out_dir      <- file.path("individual", "output")
} else if (file.exists(file.path("..", "dataset.xlsx"))) {
  dataset_file <- file.path("..", "dataset.xlsx")
  out_dir      <- "output"
} else {
  stop("Cannot find dataset.xlsx in current or parent directory.")
}
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Capture console output and suppress stray Rplots.pdf only in batch mode;
# in RStudio (interactive), Console stays clean and plots appear in the Plots panel
if (!interactive()) {
  sink(file.path(out_dir, "console_output.txt"), split = TRUE)
  pdf(NULL)
}

cat("======================================================================\n")
cat("ECON60138 Individual Analysis - Student ID: 30065129\n")
cat("Focal Company: FPT Corporation (FPT.VN) | Jan 2024 - Dec 2025\n")
cat("Methods: Week 9 Part 2 (Structural Change) + Week 10 Part 1 (20/60 SMA)\n")
cat("======================================================================\n\n")

# Colour palette aligned with Canva presentation theme (Blue & White Minimalist)
COL_BLUE   <- "#2E4BC6"  # Primary Cobalt Blue
COL_NAVY   <- "#0E2841"  # Deep Navy (matching Week 9 & Week 10 R scripts)
COL_ORANGE <- "#E97132"  # Signal Orange (matching Week 10 R script)
COL_RED    <- "#C0392B"  # Break / Boundary Red
COL_TEAL   <- "#156082"  # Secondary Accent Teal
COL_GREY   <- "#7A8299"  # Neutral Grey for raw daily price
COL_CARD   <- "#ECECF4"  # Soft Card Fill
COL_GRID   <- "#E5E8F0"  # Clean Gridline

theme_clean <- function(base_size = 13.5) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background      = element_rect(fill = "white", colour = NA),
      panel.background     = element_rect(fill = "white", colour = NA),
      panel.grid.major     = element_line(colour = COL_GRID, linewidth = 0.45),
      panel.grid.minor     = element_blank(),
      plot.title           = element_text(face = "bold", colour = COL_NAVY, size = rel(1.12), margin = margin(b = 10)),
      plot.subtitle        = element_text(colour = "#4A5568", size = rel(0.86), margin = margin(b = 10)),
      plot.caption         = element_text(colour = "#6B7280", size = rel(0.75), hjust = 0, margin = margin(t = 8)),
      axis.title           = element_text(colour = COL_NAVY, face = "bold", size = rel(0.88)),
      axis.text            = element_text(colour = "#374151", size = rel(0.85)),
      legend.position      = "top",
      legend.justification = "left",
      legend.title         = element_blank(),
      legend.text          = element_text(colour = COL_NAVY, size = rel(0.88)),
      plot.margin          = margin(12, 16, 10, 12)
    )
}

# 2. Import and clean FPT data -----------------------------------------------
prices <- read_excel(dataset_file, sheet = "sector_prices")
vnidx  <- read_excel(dataset_file, sheet = "VNINDEX_daily")

# Fix column header typo ("Ticket" -> "Ticker") if present
if ("Ticket" %in% names(prices)) {
  names(prices)[names(prices) == "Ticket"] <- "Ticker"
}

prices$Date  <- as.Date(prices$Date)
prices$Close <- as.numeric(prices$Close)
vnidx$Date   <- as.Date(vnidx$Date)
vnidx$Close  <- as.numeric(vnidx$Close)

# Filter to FPT only, sort chronologically, and check for missing Close values
fpt_raw <- prices %>%
  filter(Ticker == "FPT.VN", !is.na(Date)) %>%
  distinct(Date, .keep_all = TRUE) %>%
  arrange(Date)

n_missing <- sum(is.na(fpt_raw$Close))
if (n_missing > 0) {
  cat("FPT: interpolating", n_missing, "missing Close values via na.approx()\n")
  fpt_raw$Close <- na.approx(fpt_raw$Close, na.rm = FALSE)
} else {
  cat("FPT: 0 missing Close values found (", nrow(fpt_raw), "raw rows)\n")
}

# Align to actual HOSE trading dates (using VNINDEX_daily dates) so the 26
# zero-volume public-holiday rows do not distort rolling volatility or SMAs.
hose_dates <- unique(vnidx$Date[!is.na(vnidx$Date) & !is.na(vnidx$Close)])
fpt_px <- fpt_raw %>%
  filter(Date %in% hose_dates) %>%
  arrange(Date) %>%
  select(Date, Close, volume)

cat("Aligned HOSE trading days:", nrow(fpt_px),
    "(", format(min(fpt_px$Date)), "to", format(max(fpt_px$Date)), ")\n")
cat("Zero-volume public-holiday rows excluded:", nrow(fpt_raw) - nrow(fpt_px), "\n\n")

# Compute daily log returns and squared returns (volatility proxy)
fpt_px$LogReturn <- c(NA, diff(log(fpt_px$Close)))
fpt <- fpt_px %>% filter(!is.na(LogReturn))
fpt$SqReturn <- fpt$LogReturn^2

cat("FPT return series: n =", nrow(fpt), "daily observations\n\n")

# ============================================================================
# PART 1: Detecting Structural Change in FPT's Volatility (Week 9 Part 2)
# ============================================================================

# --- Step 1: 60-day rolling volatility (simple visual first look) -----------
window_size <- 60
fpt$RollSD <- rollapply(fpt$LogReturn, window_size, sd, fill = NA, align = "right")

# --- Step 2: Formal OLS-CUSUM test (mean return vs volatility) --------------
cat("=== PART 1: STRUCTURAL CHANGE TESTS ON FPT (WEEK 9 PART 2) ===\n")

cat("\n1) OLS-CUSUM test on FPT's MEAN return (LogReturn ~ 1):\n")
fpt_cusum_mean <- efp(LogReturn ~ 1, data = fpt, type = "OLS-CUSUM")
sctest_mean <- sctest(fpt_cusum_mean)
print(sctest_mean)

cat("\n2) OLS-CUSUM test on FPT's VOLATILITY / squared returns (SqReturn ~ 1):\n")
fpt_cusum_vol <- efp(SqReturn ~ 1, data = fpt, type = "OLS-CUSUM")
sctest_vol <- sctest(fpt_cusum_vol)
print(sctest_vol)

# --- Step 3: Locate the break automatically with breakpoints() --------------
fpt_bp <- breakpoints(SqReturn ~ 1, data = fpt)
cat("\n3) breakpoints() summary for FPT squared returns (lower BIC = better fit):\n")
print(summary(fpt_bp))
cat("BIC-optimal breakpoint(s):", fpt_bp$breakpoints, "\n")

# Extract the best 1-break split point to inspect alongside the CUSUM result
fpt_bp1    <- breakpoints(fpt_bp, breaks = 1)
break_idx  <- fpt_bp1$breakpoints
break_date <- fpt$Date[break_idx]
bic_vals   <- summary(fpt_bp)$RSS["BIC", ]

cat(sprintf("BIC comparison: 0 breaks = %.1f | 1 break = %.1f | 2 breaks = %.1f\n",
            bic_vals[1], bic_vals[2], bic_vals[3]))
cat("Best 1-break location: observation", break_idx, "-> Date:", format(break_date), "\n")
cat("Note: CUSUM flags a statistically significant shift in volatility (p = 0.0117),\n")
cat("      while BIC is nearly tied between 0 and 1 break (-5,783 vs -5,781).\n")
cat("      Following Week 9 guidance, we report both honestly and examine risk\n")
cat("      before vs after 13 March 2025.\n\n")

# --- Step 4: Compare Full Sample vs Pre-Break vs Post-Break Risk ------------
pre_seg  <- fpt %>% filter(Date <= break_date)
post_seg <- fpt %>% filter(Date >  break_date)

risk_summary <- function(df, label) {
  r <- df$LogReturn
  data.frame(
    Period           = label,
    Obs              = nrow(df),
    Mean_Daily_Pct   = round(mean(r) * 100, 4),
    Cum_Return_Pct   = round((exp(sum(r)) - 1) * 100, 2),
    Daily_Vol_Pct    = round(sd(r) * 100, 2),
    Ann_Vol_Pct      = round(sd(r) * sqrt(252) * 100, 1),
    VaR_95_Pct       = round(as.numeric(quantile(r, 0.05)) * 100, 2),
    VaR_99_Pct       = round(as.numeric(quantile(r, 0.01)) * 100, 2),
    stringsAsFactors = FALSE
  )
}

regime_table <- rbind(
  risk_summary(fpt,      "Full Sample (2024-2025)"),
  risk_summary(pre_seg,  "Before 13 Mar 2025 (Calm)"),
  risk_summary(post_seg, "After 13 Mar 2025 (Volatile)")
)

cat("=== FPT RISK COMPARISON: FULL SAMPLE vs BEFORE / AFTER BREAK ===\n")
print(regime_table, row.names = FALSE)
write.csv(regime_table, file.path(out_dir, "fpt_regime_risk.csv"), row.names = FALSE)

# ============================================================================
# PART 2: Individual-Stock Moving-Average Crossover on FPT (Week 10 Part 1)
# ============================================================================

short_w <- 20   # ~1 trading month (fast average)
long_w  <- 60   # ~1 trading quarter (slow average)

fpt_sma <- fpt_px
fpt_sma$LogReturn[is.na(fpt_sma$LogReturn)] <- 0

fpt_sma$SMA_short <- rollapply(fpt_sma$Close, short_w, mean, fill = NA, align = "right")
fpt_sma$SMA_long  <- rollapply(fpt_sma$Close, long_w,  mean, fill = NA, align = "right")

# Signal = 1 ("in the market") when 20-day SMA > 60-day SMA, else 0 ("in cash")
fpt_sma$Signal <- ifelse(fpt_sma$SMA_short > fpt_sma$SMA_long, 1, 0)
fpt_sma$Signal[is.na(fpt_sma$Signal)] <- 0

# CRITICAL (Week 10 Slide 10): Avoid lookahead bias!
# Use YESTERDAY's signal to calculate today's strategy return.
fpt_sma$LaggedSignal <- dplyr::lag(fpt_sma$Signal, 1)
fpt_sma$LaggedSignal[is.na(fpt_sma$LaggedSignal)] <- 0

fpt_sma$StrategyReturn <- fpt_sma$LaggedSignal * fpt_sma$LogReturn
fpt_sma$CumStrategy    <- exp(cumsum(fpt_sma$StrategyReturn)) - 1
fpt_sma$CumBuyHold     <- exp(cumsum(fpt_sma$LogReturn)) - 1

calc_mdd <- function(r) {
  w <- exp(cumsum(r))
  min((w - cummax(w)) / cummax(w))
}

summarise_sma <- function(df, label) {
  s_cum <- (exp(sum(df$StrategyReturn)) - 1) * 100
  b_cum <- (exp(sum(df$LogReturn)) - 1) * 100
  s_sd  <- sd(df$StrategyReturn) * 100
  b_sd  <- sd(df$LogReturn) * 100
  s_mdd <- calc_mdd(df$StrategyReturn) * 100
  b_mdd <- calc_mdd(df$LogReturn) * 100
  s_sh  <- (mean(df$StrategyReturn) / sd(df$StrategyReturn)) * sqrt(252)
  b_sh  <- (mean(df$LogReturn) / sd(df$LogReturn)) * sqrt(252)
  in_mk <- mean(df$LaggedSignal) * 100
  sw    <- sum(diff(df$Signal) != 0)
  data.frame(
    Segment        = label,
    Strat_Cum_Pct  = round(s_cum, 2),
    BH_Cum_Pct     = round(b_cum, 2),
    Strat_SD_Pct   = round(s_sd, 2),
    BH_SD_Pct      = round(b_sd, 2),
    Strat_MDD_Pct  = round(s_mdd, 2),
    BH_MDD_Pct     = round(b_mdd, 2),
    Strat_Sharpe   = round(s_sh, 2),
    BH_Sharpe      = round(b_sh, 2),
    In_Market_Pct  = round(in_mk, 1),
    Trades         = sw,
    stringsAsFactors = FALSE
  )
}

sma_table <- rbind(
  summarise_sma(fpt_sma,                              "Full Sample (2024-2025)"),
  summarise_sma(fpt_sma %>% filter(Date <= break_date), "Before 13 Mar 2025 (Calm Rally)"),
  summarise_sma(fpt_sma %>% filter(Date >  break_date), "After 13 Mar 2025 (Volatile Drop)")
)

cat("\n=== PART 2: FPT 20/60 MOVING-AVERAGE CROSSOVER vs BUY-AND-HOLD ===\n")
print(sma_table, row.names = FALSE)
write.csv(sma_table, file.path(out_dir, "fpt_sma_backtest.csv"), row.names = FALSE)

# ============================================================================
# PART 3: Plain-Language Charts & Executive R Dashboard (300 DPI PNGs)
# ============================================================================

# Helper: contiguous buy-regime shading intervals
get_rects <- function(dates, sig) {
  r <- rle(sig)
  ends   <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  idx <- which(r$values == 1)
  data.frame(xmin = dates[starts[idx]], xmax = dates[ends[idx]])
}
buy_rects <- get_rects(fpt_sma$Date, fpt_sma$LaggedSignal)

# ---- Chart 0: Group Report Recap (FPT Closing Price Overview 2024-2025) ----
p0 <- ggplot(fpt_px, aes(x = Date, y = Close / 1000)) +
  geom_area(fill = COL_BLUE, alpha = 0.10) +
  geom_line(colour = COL_BLUE, linewidth = 1.05) +
  geom_vline(xintercept = break_date, linetype = "dashed", colour = COL_RED, linewidth = 0.8) +
  annotate("label", x = break_date + 10, y = 117, hjust = 0, size = 3.6, fontface = "bold",
           colour = COL_RED, fill = "white",
           label = "Did FPT's risk shift\nhere in Mar 2025?") +
  scale_y_continuous(labels = label_number(suffix = "k")) +
  scale_x_date(date_breaks = "4 months", date_labels = "%b %Y") +
  labs(
    title = "FPT Corporation: Daily Closing Price (2024–2025)",
    x = NULL, y = "Closing Price (thousand VND)"
  ) +
  theme_clean(base_size = 13.5)
print(p0)
ggsave(file.path(out_dir, "00_fpt_price_overview.png"), p0, width = 8.6, height = 5.2, dpi = 300)

# ---- Chart 1: 60-Day Rolling Volatility (Visual First Look - Week 9 Step 1) ----
full_sd <- sd(fpt$LogReturn) * 100
p1 <- ggplot(fpt, aes(x = Date, y = RollSD * 100)) +
  geom_hline(yintercept = full_sd, linetype = "dotted", colour = COL_GREY, linewidth = 0.85) +
  geom_vline(xintercept = break_date, linetype = "dashed", colour = COL_RED, linewidth = 0.85) +
  geom_line(colour = COL_NAVY, linewidth = 1.15, na.rm = TRUE) +
  annotate("text", x = as.Date("2024-01-10"), y = full_sd + 0.12, hjust = 0, size = 3.5,
           colour = COL_GREY, fontface = "bold", label = sprintf("2-year average: %.2f%%", full_sd)) +
  annotate("label", x = break_date + 14, y = 2.84, hjust = 0, size = 3.6, fontface = "bold",
           colour = COL_RED, fill = "white",
           label = "13 Mar 2025:\nRisk steps up sharply") +
  scale_y_continuous(labels = label_number(suffix = "%"), limits = c(0.9, 3.05)) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  labs(
    title = "Step 1: FPT 60-Day Rolling Daily Risk (Volatility)",
    x = NULL, y = "Daily Volatility (%)"
  ) +
  theme_clean(base_size = 13.5)
print(p1)
ggsave(file.path(out_dir, "01_fpt_rolling_vol.png"), p1, width = 9.0, height = 5.3, dpi = 300)

# ---- Chart 2: Formal OLS-CUSUM Test on Volatility (Week 9 Step 2) ----------
cusum_df <- data.frame(
  Date  = fpt$Date,
  CUSUM = as.numeric(fpt_cusum_vol$process)[-1]
)
bound_95 <- 1.358  # 5% critical boundary for OLS-CUSUM Brownian bridge
peak_row <- cusum_df[which.max(abs(cusum_df$CUSUM)), ]

p2 <- ggplot(cusum_df, aes(x = Date, y = CUSUM)) +
  geom_hline(yintercept = 0, colour = "#9CA3AF", linewidth = 0.5) +
  geom_hline(yintercept = c(bound_95, -bound_95), colour = COL_RED, linetype = "dashed", linewidth = 0.9) +
  geom_line(colour = COL_NAVY, linewidth = 1.15) +
  geom_point(data = peak_row, colour = COL_RED, size = 3.8) +
  annotate("label", x = peak_row$Date - 18, y = peak_row$CUSUM - 0.16, hjust = 1, size = 3.6,
           fontface = "bold", colour = COL_RED, fill = "white",
           label = sprintf("Crosses 5%% boundary\np = %.4f (< 0.05)", sctest_vol$p.value)) +
  annotate("text", x = min(fpt$Date) + 15, y = bound_95 + 0.11, hjust = 0, size = 3.3,
           colour = COL_RED, fontface = "bold", label = "95% stability boundary (+1.36)") +
  annotate("text", x = min(fpt$Date) + 15, y = -bound_95 - 0.13, hjust = 0, size = 3.3,
           colour = COL_RED, fontface = "bold", label = "95% stability boundary (-1.36)") +
  scale_y_continuous(limits = c(-1.88, 1.68)) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  labs(
    title = "Step 2: Formal CUSUM Test on FPT Volatility (Squared Returns)",
    x = NULL, y = "Cumulative Risk Drift (CUSUM)"
  ) +
  theme_clean(base_size = 13.5)
print(p2)
ggsave(file.path(out_dir, "02_fpt_cusum.png"), p2, width = 9.0, height = 5.3, dpi = 300)

# ---- Chart 3: Locating the Break on Squared Returns (Week 9 Step 3) --------
p3 <- ggplot(fpt, aes(x = Date, y = SqReturn * 10000)) +
  geom_col(fill = "#94A3B8", width = 1.2, alpha = 0.85) +
  geom_vline(xintercept = break_date, colour = COL_RED, linetype = "dashed", linewidth = 1.0) +
  annotate("segment", x = min(fpt$Date), xend = break_date,
           y = mean(pre_seg$SqReturn) * 10000, yend = mean(pre_seg$SqReturn) * 10000,
           colour = COL_BLUE, linewidth = 1.3) +
  annotate("segment", x = break_date, xend = max(fpt$Date),
           y = mean(post_seg$SqReturn) * 10000, yend = mean(post_seg$SqReturn) * 10000,
           colour = COL_ORANGE, linewidth = 1.3) +
  annotate("label", x = break_date - 12, y = 42, hjust = 1, size = 3.5, fontface = "bold",
           colour = COL_BLUE, fill = "white",
           label = "Before 13 Mar 2025\nCalmer swings (Daily SD 1.52%)") +
  annotate("label", x = break_date + 12, y = 42, hjust = 0, size = 3.5, fontface = "bold",
           colour = COL_ORANGE, fill = "white",
           label = "After 13 Mar 2025\nBigger swings (Daily SD 2.10%)") +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  labs(
    title = "Step 3: Pinpointing the Break Date — 13 March 2025",
    x = NULL, y = "Squared Daily Return (× 10,000)"
  ) +
  theme_clean(base_size = 13.5)
print(p3)
ggsave(file.path(out_dir, "03_fpt_break_sqret.png"), p3, width = 9.0, height = 5.3, dpi = 300)

# ---- Chart 4: Full Sample vs Pre-Break vs Post-Break Risk (VaR & Vol) ------
risk_plot_df <- data.frame(
  Period = factor(rep(c("Before 13 Mar 2025\n(293 days)", "Full 2-Year Sample\n(495 days)", "After 13 Mar 2025\n(202 days)"), each = 2),
                  levels = c("Before 13 Mar 2025\n(293 days)", "Full 2-Year Sample\n(495 days)", "After 13 Mar 2025\n(202 days)")),
  Metric = rep(c("Daily Volatility (%)", "95% Daily VaR Loss (%)"), 3),
  Value  = c(
    regime_table$Daily_Vol_Pct[2], abs(regime_table$VaR_95_Pct[2]),
    regime_table$Daily_Vol_Pct[1], abs(regime_table$VaR_95_Pct[1]),
    regime_table$Daily_Vol_Pct[3], abs(regime_table$VaR_95_Pct[3])
  )
)

p4 <- ggplot(risk_plot_df, aes(x = Period, y = Value, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.62) +
  geom_text(aes(label = sprintf("%.2f%%", Value)),
            position = position_dodge(width = 0.72), vjust = -0.45,
            fontface = "bold", size = 4.0, colour = COL_NAVY) +
  scale_fill_manual(values = c("Daily Volatility (%)" = COL_BLUE, "95% Daily VaR Loss (%)" = COL_ORANGE)) +
  scale_y_continuous(limits = c(0, 3.75), labels = label_number(suffix = "%")) +
  labs(
    title = "Why Full-Sample Risk Misleads: Before vs. After 13 March 2025",
    x = NULL, y = "Daily Risk Magnitude (%)"
  ) +
  theme_clean(base_size = 13.5)
print(p4)
ggsave(file.path(out_dir, "04_fpt_risk_regimes.png"), p4, width = 8.8, height = 5.3, dpi = 300)

# ---- Chart 5: FPT Price + 20-Day & 60-Day SMAs + Structural Break Line -----
p5 <- ggplot(fpt_sma, aes(x = Date)) +
  geom_rect(data = buy_rects, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = COL_BLUE, alpha = 0.08) +
  geom_vline(xintercept = break_date, linetype = "dashed", colour = COL_RED, linewidth = 0.85) +
  geom_line(aes(y = Close / 1000,     colour = "Daily Close"),        linewidth = 0.65, alpha = 0.85) +
  geom_line(aes(y = SMA_short / 1000, colour = "20-Day SMA (Fast)"),  linewidth = 1.05, na.rm = TRUE) +
  geom_line(aes(y = SMA_long / 1000,  colour = "60-Day SMA (Slow)"),  linewidth = 1.05, na.rm = TRUE) +
  annotate("label", x = break_date + 10, y = 119, hjust = 0, size = 3.4, fontface = "bold",
           colour = COL_RED, fill = "white",
           label = "13 Mar 2025 Break:\nSignal exits to cash") +
  scale_colour_manual(values = c("Daily Close"       = COL_GREY,
                                 "20-Day SMA (Fast)" = COL_ORANGE,
                                 "60-Day SMA (Slow)" = COL_NAVY),
                      breaks = c("Daily Close", "20-Day SMA (Fast)", "60-Day SMA (Slow)")) +
  scale_y_continuous(labels = label_number(suffix = "k")) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  labs(
    title = "Part 2: FPT 20/60-Day Moving-Average Trading Signal",
    x = NULL, y = "Closing Price (thousand VND)"
  ) +
  theme_clean(base_size = 13.5)
print(p5)
ggsave(file.path(out_dir, "05_fpt_price_sma.png"), p5, width = 9.0, height = 5.3, dpi = 300)

# ---- Chart 6: FPT 20/60 Crossover vs Buy-and-Hold (Full & Across Break) ----
p6 <- ggplot(fpt_sma, aes(x = Date)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#9CA3AF", linewidth = 0.5) +
  geom_vline(xintercept = break_date, linetype = "dashed", colour = COL_RED, linewidth = 0.85) +
  geom_line(aes(y = CumBuyHold,  colour = "Buy-and-Hold (+33.1%, Vol 1.78%)"),        linewidth = 1.15) +
  geom_line(aes(y = CumStrategy, colour = "20/60 Crossover (+17.5%, Vol 1.17%)"),     linewidth = 1.2) +
  annotate("label", x = as.Date("2024-08-20"), y = 0.78, hjust = 0.5, size = 3.4, fontface = "bold",
           colour = COL_NAVY, fill = "white",
           label = "Before Break (Calm Rally):\nBuy-and-Hold wins (+63.7% vs +30.0%)") +
  annotate("label", x = as.Date("2025-08-10"), y = 0.78, hjust = 0.5, size = 3.4, fontface = "bold",
           colour = COL_ORANGE, fill = "white",
           label = "After Break (Volatile Drop):\nCrossover wins (-9.6% vs -18.7%)") +
  scale_colour_manual(values = c("Buy-and-Hold (+33.1%, Vol 1.78%)"    = COL_NAVY,
                                 "20/60 Crossover (+17.5%, Vol 1.17%)" = COL_ORANGE)) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(-0.08, 0.90)) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
  labs(
    title = "FPT Backtest: 20/60 Crossover vs. Buy-and-Hold Across Both Periods",
    x = NULL, y = "Cumulative Return"
  ) +
  theme_clean(base_size = 13.5) +
  theme(legend.direction = "vertical")
print(p6)
ggsave(file.path(out_dir, "06_fpt_sma_backtest.png"), p6, width = 9.0, height = 5.4, dpi = 300)

# ---- Chart 7: Executive R Dashboard (1920 x 1080 patchwork PNG) ------------
kpi_df <- data.frame(
  x      = 1:4,
  title  = c(
    "STRUCTURAL BREAK TEST",
    "POST-BREAK DAILY RISK",
    "FPT 20/60 FULL BACKTEST",
    "POST-BREAK PROTECTION"
  ),
  value  = c(
    "p = 0.012",
    "-3.16% VaR",
    "+17.5% Ret",
    "-9.6% vs -18.7%"
  ),
  sub    = c(
    "CUSUM crosses 5% line (13 Mar 2025)",
    "vs -2.70% full-sample | SD +38% jump",
    "vs +33.1% B&H | Max DD halved (-18.2%)",
    "Crossover cut post-break loss in half"
  ),
  accent = c(COL_RED, COL_ORANGE, COL_BLUE, COL_TEAL)
)

p_kpi <- ggplot(kpi_df, aes(x = x, y = 0.5)) +
  geom_tile(width = 0.94, height = 0.92, fill = COL_CARD, colour = NA) +
  geom_tile(aes(x = x - 0.455, fill = accent), width = 0.03, height = 0.92, show.legend = FALSE) +
  geom_text(aes(x = x - 0.39, y = 0.78, label = title), hjust = 0, fontface = "bold", size = 3.4, colour = "#4A5568") +
  geom_text(aes(x = x - 0.39, y = 0.48, label = value, colour = accent), hjust = 0, fontface = "bold", size = 6.2, show.legend = FALSE) +
  geom_text(aes(x = x - 0.39, y = 0.20, label = sub), hjust = 0, size = 3.2, colour = COL_NAVY) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_continuous(limits = c(0.45, 4.55), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(4, 10, 6, 10))

d1 <- ggplot(fpt, aes(x = Date, y = RollSD * 100)) +
  geom_vline(xintercept = break_date, linetype = "dashed", colour = COL_RED, linewidth = 0.7) +
  geom_line(colour = COL_NAVY, linewidth = 0.95, na.rm = TRUE) +
  scale_y_continuous(labels = label_number(suffix = "%")) +
  scale_x_date(date_breaks = "4 months", date_labels = "%b %y") +
  labs(title = "1. 60-Day Rolling Risk (Shift Mar 2025)", x = NULL, y = "Daily SD (%)") +
  theme_clean(base_size = 11)

d2 <- ggplot(cusum_df, aes(x = Date, y = CUSUM)) +
  geom_hline(yintercept = 0, colour = "#9CA3AF", linewidth = 0.4) +
  geom_hline(yintercept = c(bound_95, -bound_95), colour = COL_RED, linetype = "dashed", linewidth = 0.75) +
  geom_line(colour = COL_NAVY, linewidth = 0.95) +
  scale_y_continuous(limits = c(-1.85, 1.6)) +
  scale_x_date(date_breaks = "4 months", date_labels = "%b %y") +
  labs(title = "2. CUSUM Risk Test (p = 0.012, Significant)", x = NULL, y = "CUSUM") +
  theme_clean(base_size = 11)

d3 <- ggplot(risk_plot_df, aes(x = Period, y = Value, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.6) +
  geom_text(aes(label = sprintf("%.2f%%", Value)),
            position = position_dodge(width = 0.72), vjust = -0.35, size = 3.1, fontface = "bold", colour = COL_NAVY) +
  scale_fill_manual(values = c("Daily Volatility (%)" = COL_BLUE, "95% Daily VaR Loss (%)" = COL_ORANGE)) +
  scale_y_continuous(limits = c(0, 3.85), labels = label_number(suffix = "%")) +
  labs(title = "3. Risk Before vs. After 13 Mar 2025", x = NULL, y = "Daily %") +
  theme_clean(base_size = 10.5)

d4 <- ggplot(fpt_sma, aes(x = Date)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#9CA3AF", linewidth = 0.4) +
  geom_vline(xintercept = break_date, linetype = "dashed", colour = COL_RED, linewidth = 0.7) +
  geom_line(aes(y = CumBuyHold,  colour = "Buy-and-Hold (+33.1%)"), linewidth = 0.95) +
  geom_line(aes(y = CumStrategy, colour = "20/60 Crossover (+17.5%)"), linewidth = 1.0) +
  scale_colour_manual(values = c("Buy-and-Hold (+33.1%)" = COL_NAVY, "20/60 Crossover (+17.5%)" = COL_ORANGE)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_x_date(date_breaks = "4 months", date_labels = "%b %y") +
  labs(title = "4. FPT 20/60 Signal vs. Buy-and-Hold", x = NULL, y = "Cum. Return") +
  theme_clean(base_size = 11)

dashboard <- p_kpi / ((d1 | d2) / (d3 | d4)) +
  plot_layout(heights = c(0.88, 3.6)) +
  plot_annotation(
    title = "FPT Risk Shift & Trading-Signal Dashboard (2024–2025)",
    theme = theme(
      plot.background = element_rect(fill = "white", colour = NA),
      plot.title      = element_text(face = "bold", size = 18, colour = COL_BLUE, margin = margin(b = 10)),
      plot.margin     = margin(12, 16, 8, 16)
    )
  )

print(dashboard)
ggsave(file.path(out_dir, "07_fpt_dashboard.png"), dashboard, width = 12.8, height = 7.2, dpi = 150)

cat("\nSaved all 8 FPT-only PNG charts and CSV tables to:", normalizePath(out_dir), "\n")
cat("DONE\n")
if (!interactive()) {
  invisible(dev.off())
  sink()
}
