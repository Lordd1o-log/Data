# Full Data Analysis Walkthrough — FPT Corporation (FPT.VN)

**Module:** ECON60138 — Data Analytics for Finance (Assessment 2: Individual Analysis)  
**Student ID:** 30065129  
**Focal Company:** FPT Corporation (`FPT.VN`, HOSE)  
**Sample Period:** 2 January 2024 – 30 December 2025 (FiinPro-X)  
**R Script:** [individual_fpt_structural_change.R](file:///d:/Final_Project/individual/individual_fpt_structural_change.R)  
**Dataset:** [dataset.xlsx](file:///d:/Final_Project/dataset.xlsx)  
**Outputs Folder:** [output/](file:///d:/Final_Project/individual/output)

---

## 1. Objective & Scope

Our group report compared FPT Corporation, peer Viettel Construction (`CTR.VN`), and the VN-Index over 2024–2025. It found that FPT outperformed its peer on return and stability (market beta = `0.74`). However, all group risk statistics were computed once over the entire two-year window, implicitly assuming that FPT's risk remained constant across the entire period.

This individual extension focuses **exclusively on FPT Corporation** (no portfolio construction) and applies **two complementary techniques from Weeks 9–10** in R:

1. **Structural Change Analysis (Week 9 Part 2):** Tests whether FPT's return volatility experienced a lasting shift during 2024–2025, estimates when that shift occurred, and compares full-sample versus post-break downside risk (Volatility and Historical Value at Risk).
2. **20/60-Day Moving-Average Trading Signal (Week 10 Part 1):** Evaluates whether a simple trend-following crossover rule (lagged by one trading day to eliminate lookahead bias) protects an FPT investor from downside losses relative to buy-and-hold, both overall and before versus after the structural break.

---

## 2. Step 0 — Data Import, Hygiene & Preparation

All data are loaded from [dataset.xlsx](file:///d:/Final_Project/dataset.xlsx) (`sector_prices` and `VNINDEX_daily` sheets).

### Cleaning Steps Executed in R
1. **Header correction:** The `sector_prices` sheet contained a column header typo (`"Ticket"` instead of `"Ticker"`), which the script automatically renames to `"Ticker"`.
2. **Type conversion & filtering:** Dates are parsed as `Date`, closing prices as numeric, and rows are filtered strictly to `Ticker == "FPT.VN"`, deduplicated by date, and sorted chronologically (`fpt_raw`: **522 raw rows**).
3. **Missing-price audit:** Zero missing `Close` values were found in `fpt_raw` (`0` values requiring interpolation).
4. **HOSE trading-calendar alignment:** Raw FiinPro-X equity rows include **26 Vietnamese public-holiday / non-trading rows** where trading volume is zero and closing prices are carried forward flat. Keeping artificial zero-return days would artificially suppress rolling volatility and distort moving averages. Aligning `fpt_raw` to active trading dates in `VNINDEX_daily` (`vnidx`, 497 rows) yields **496 active HOSE trading days** (`fpt_px`: `2024-01-02` to `2025-12-30`).
5. **Return transformations (`fpt`, 495 observations):**
   - **Daily log return:**
     $$r_t = \ln\!\left(\frac{P_t}{P_{t-1}}\right)$$
     Log returns are time-additive and standard for daily financial risk modelling.
   - **Squared daily return (volatility proxy):**
     $$r_t^2$$
     Squaring returns removes the sign so large positive and negative daily price swings both register as high volatility. This allows a mean-shift stability test to detect changes in variance/risk.

---

## 3. Part 1 — Detecting Structural Change in FPT's Volatility (Week 9 Part 2)

A **structural change** is a lasting shift in the underlying statistical behaviour of a financial series (such as its average volatility), distinct from a single bad trading day or temporary market noise.

### Step 1: Visual First Look — 60-Day Rolling Volatility
- Computed using a right-aligned 60-trading-day (~3-month) rolling standard deviation (`zoo::rollapply`, stored in `fpt$RollSD`).
- **What it shows:**
  - Throughout most of 2024, FPT's rolling daily volatility stayed relatively calm—falling into the **`1.06%–1.49%`** range during October–December 2024 (trough `1.06%` in November 2024).
  - Following mid-March 2025, rolling daily volatility surged sharply to a peak of **`2.68%`** in spring 2025 and stayed above its two-year average (`1.78%`) for **`64.4%`** of post-break trading days (briefly dipping to `1.27%` in August 2025 before rising back above `2.3%` in late 2025).
- **Why visual inspection is not enough:** Financial returns naturally exhibit volatility clustering (quiet spells followed by choppy spells). A formal hypothesis test is required to judge whether the shift exceeds random fluctuation.

### Step 2: Formal OLS-CUSUM Stability Test
Using `strucchange::efp(..., type = "OLS-CUSUM")` and `sctest(...)`, we track cumulative deviations from the full-sample average against the 5% critical stability boundaries ($\pm 1.358$):

| Series Tested | R Object | Test Statistic ($S_0$) | $p$-Value | Conclusion ($\alpha = 0.05$) |
| :--- | :--- | :---: | :---: | :--- |
| **Mean Return** (`LogReturn ~ 1`) | `sctest_mean` | `1.1662` | `0.1317` | **No significant break** — average daily return is statistically stable |
| **Volatility** (`SqReturn ~ 1`) | `sctest_vol` | `1.6029` | **`0.0117`** | **Statistically significant shift** — CUSUM path crosses the 5% boundary |

- The volatility CUSUM path (`cusum_df`) crosses the lower 5% boundary (`−1.358`) and reaches its maximum absolute deviation at **`−1.6029`** on **`2025-03-14`** (`peak_row`).

### Step 3: Pinpointing the Break Date & Honest BIC Reporting
Using `strucchange::breakpoints(SqReturn ~ 1, data = fpt)` (`fpt_bp`), we test partitions from 0 to 5 breaks:

| Number of Breaks ($m$) | Residual Sum of Squares (RSS) | BIC (lower = better) | Estimated Break Observation(s) |
| :---: | :---: | :---: | :--- |
| **0 breaks** | `2.387e-04` | **`-5,782.5`** | None |
| **1 break** | `2.336e-04` | `-5,780.9` | **Obs 293 (`2025-03-13`)** |
| **2 breaks** | `2.287e-04` | `-5,778.8` | Obs 263, 337 |
| **3 breaks** | `2.269e-04` | `-5,771.0` | Obs 149, 263, 337 |
| **4 breaks** | `2.252e-04` | `-5,762.0` | Obs 74, 149, 263, 337 |
| **5 breaks** | `2.241e-04` | `-5,752.0` | Obs 74, 149, 263, 337, 421 |

- **Best 1-break split (`fpt_bp1`):** Observation **`293`**, corresponding to **`13 March 2025`**.
- **Transparent reporting of mixed evidence:** While the OLS-CUSUM test rejects constant volatility at the 5% level (`p = 0.0117`), the BIC penalty leaves 0 breaks (`-5,782.5`) and 1 break (`-5,780.9`) nearly tied (a difference of just `1.6` points) because extreme single-day spikes occur on both sides of the split. Following Week 9 guidance, both results are reported transparently, and we inspect risk before and after `13 March 2025` while verifying real-world context.
- **Economic & market validation:** Mid-March 2025 aligns directly with real catalysts affecting FPT on HOSE—sustained foreign investor net selling, global AI/technology valuation compression following FPT's January 2025 price peak, and escalating U.S. reciprocal-tariff concerns impacting Vietnam's equity market.

### Step 4: Full-Sample vs. Pre-Break vs. Post-Break Risk Comparison
Splitting `fpt` at `13 March 2025` leaves **`293` pre-break trading days** (`pre_seg`) and **`202` post-break trading days** (`post_seg`)—large enough to estimate post-break risk reliably. Historical Value at Risk (VaR) is computed empirically via `quantile(r, 0.05)` (95% VaR: worst 1-in-20-day loss) and `quantile(r, 0.01)` (99% VaR: worst 1-in-100-day loss).

#### Exact Results (`regime_table` / [fpt_regime_risk.csv](file:///d:/Final_Project/individual/output/fpt_regime_risk.csv))

| Period | Obs | Mean Daily Return (%) | Cumulative Return (%) | Daily Volatility (%) | Annualised Volatility (%) | 95% Daily VaR (%) | 99% Daily VaR (%) |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **Full Sample (2024–2025)** | 495 | `+0.0577` | `+33.08` | `1.78` | `28.3` | `-2.70` | `-4.87` |
| **Before 13 Mar 2025 (Calm)** | 293 | `+0.1682` | `+63.69` | `1.52` | `24.1` | `-1.80` | `-3.46` |
| **After 13 Mar 2025 (Volatile)** | 202 | `-0.1025` | `-18.70` | `2.10` | `33.4` | `-3.16` | `-7.21` |

#### Key Derived Risk Comparisons
- **Volatility jump (pre-break → post-break):** Daily volatility rose from `1.52%` to `2.10%`, an increase of **`+38.2%`** (`(2.10 / 1.52) - 1`). Annualised volatility jumped from `24.1%` to `33.4%`.
- **95% Daily VaR impact:** Post-break 95% daily VaR (`-3.16%`) is **`17.2%` higher** in loss magnitude than the full-sample estimate (`-2.70%`) — equivalently, the full-sample figure understates post-break 95% daily downside risk by `14.7%` (`0.46` percentage points per day).
- **99% Extreme Tail VaR impact:** Extreme tail losses worsened even more sharply, from `-4.87%` (full sample) to **`-7.21%`** (post-break) — a `48%` jump in extreme daily loss severity.

---

## 4. Part 2 — 20/60-Day Moving-Average Trading Signal on FPT (Week 10 Part 1)

Having established that FPT's risk shifted markedly in March 2025, Part 2 evaluates whether a simple, rule-based trend-following signal helps protect capital during turbulent periods.

### Strategy Specification (`fpt_sma`, 496 trading days)
1. **Fast average (`SMA_short`):** 20-trading-day (~1 month) right-aligned simple moving average of FPT's closing price.
2. **Slow average (`SMA_long`):** 60-trading-day (~1 quarter) right-aligned simple moving average of FPT's closing price.
3. **Raw signal (`Signal`):** `1` (invested in FPT) when `SMA_short > SMA_long`, otherwise `0` (hold cash earning `0%`). Missing warm-up days (first 59 trading days) default to `0`.
4. **Lookahead-bias prevention (`LaggedSignal`):**
   $$\text{LaggedSignal}_t = \text{Signal}_{t-1}$$
   Because day $t$'s closing price is only known after market close, today's return can only be earned using **yesterday's** signal.
5. **Strategy daily return & cumulative wealth:**
   $$r^{\text{strat}}_t = \text{LaggedSignal}_t \times r_t, \qquad \text{CumReturn}_t = \exp\!\left(\sum_{s=1}^{t} r_s\right) - 1$$
6. **Maximum Drawdown (MDD):** Largest peak-to-trough percentage drop in cumulative wealth over the segment.

### Backtest Results (`sma_table` / [fpt_sma_backtest.csv](file:///d:/Final_Project/individual/output/fpt_sma_backtest.csv))

| Segment | Strategy Return (%) | Buy-and-Hold Return (%) | Strategy Daily SD (%) | Buy-and-Hold Daily SD (%) | Strategy Max DD (%) | Buy-and-Hold Max DD (%) | Strategy Sharpe | B&H Sharpe | Time Invested (%) | Trades |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **Full Sample (2024–2025)** | `+17.54` | `+33.08` | `1.17` | `1.78` | `-18.23` | `-35.16` | `0.44` | `0.51` | `56.9` | `8` |
| **Before 13 Mar 2025 (Calm Rally)** | `+29.96` | `+63.69` | `1.32` | `1.52` | `-15.04` | `-15.04` | `1.07` | `1.75` | `68.7` | `4` |
| **After 13 Mar 2025 (Volatile Drop)** | **`-9.56`** | `-18.70` | **`0.93`** | `2.10` | **`-18.23`** | `-23.86` | `-0.85` | `-0.77` | `39.6` (`60.4%` cash) | `4` |

### Economic Interpretation Across Both Periods
- **Full two-year trade-off:** The 20/60 crossover delivered lower total return (`+17.5%` vs. `+33.1%`), but cut daily volatility by **`34.1%`** (`1.17%` vs. `1.78%`) and **halved maximum drawdown** from `-35.2%` to `-18.2%` across only **`8` signal switches** (4 invested windows in `buy_rects`, invested `56.9%` of trading days).
- **Before 13 March 2025 (Calm Rally):** Buy-and-hold clearly won (`+63.7%` vs. `+30.0%`). The 60-day initial warm-up period and lagging re-entries caused the crossover rule to miss part of the early 2024 rally.
- **After 13 March 2025 (Volatile Decline):** The crossover signal exited to cash right as the structural break unfolded, staying in cash **`60.4%`** of post-break days. This **cut post-break losses nearly in half** (`-9.6%` vs. `-18.7%`) and **reduced post-break daily volatility by `56.0%`** (`0.93%` vs. `2.10%`).

---

## 5. Generated Visuals & RStudio Environment Map

All 8 charts are saved cleanly (with titles only; subtitles and captions placed natively on the presentation slides) in [output/](file:///d:/Final_Project/individual/output) and displayed sequentially in RStudio's **Plots** panel when sourced:

| Chart Object | Output File | Purpose |
| :--- | :--- | :--- |
| `p0` | [00_fpt_price_overview.png](file:///d:/Final_Project/individual/output/00_fpt_price_overview.png) | FPT daily closing price (2024–2025) highlighting the March 2025 inflection |
| `p1` | [01_fpt_rolling_vol.png](file:///d:/Final_Project/individual/output/01_fpt_rolling_vol.png) | Step 1: 60-day rolling daily volatility vs. two-year average (`1.78%`) |
| `p2` | [02_fpt_cusum.png](file:///d:/Final_Project/individual/output/02_fpt_cusum.png) | Step 2: Formal OLS-CUSUM volatility test crossing the 5% boundary (`p = 0.0117`) |
| `p3` | [03_fpt_break_sqret.png](file:///d:/Final_Project/individual/output/03_fpt_break_sqret.png) | Step 3: Squared daily returns showing mean variance before vs. after `13 Mar 2025` |
| `p4` | [04_fpt_risk_regimes.png](file:///d:/Final_Project/individual/output/04_fpt_risk_regimes.png) | Step 4: Bar comparison of Daily Volatility and 95% Daily VaR across periods |
| `p5` | [05_fpt_price_sma.png](file:///d:/Final_Project/individual/output/05_fpt_price_sma.png) | Part 2: FPT price with 20-day/60-day SMAs and shaded invested windows |
| `p6` | [06_fpt_sma_backtest.png](file:///d:/Final_Project/individual/output/06_fpt_sma_backtest.png) | Part 2: Cumulative return comparison of 20/60 crossover vs. buy-and-hold |
| `dashboard` | [07_fpt_dashboard.png](file:///d:/Final_Project/individual/output/07_fpt_dashboard.png) | 16:9 executive R dashboard combining 4 KPI cards and 4 analytical panels |

### Quick Lookup — Key RStudio Environment Objects
- **`fpt_raw` (522 × 8) → `fpt_px` (496 × 4) → `fpt` (495 × 6):** Raw prices, aligned HOSE trading days, and cleaned daily return/volatility series.
- **`sctest_mean` & `sctest_vol`:** Formal OLS-CUSUM $p$-values (`0.1317` and `0.01173`).
- **`fpt_bp` & `fpt_bp1`:** Full BIC table (`0–5` breaks) and best 1-break split (`obs 293` = `2025-03-13`).
- **`pre_seg` (293 × 6) & `post_seg` (202 × 6):** Pre-break and post-break daily return subsets.
- **`regime_table` (3 × 8):** Complete Full / Pre-Break / Post-Break risk comparison (SD, Ann. Vol, 95% & 99% VaR).
- **`fpt_sma` (496 × 11) & `sma_table` (3 × 11):** Complete daily trading-signal dataset and performance summary across all three segments.
- **`buy_rects` (4 × 2), `cusum_df` (495 × 2), `peak_row` (1 × 2), `risk_plot_df` (6 × 3), `kpi_df` (4 × 5):** Helper plotting tables driving the charts and dashboard.

---

## 6. Direct Answers to the Four Assessment 2 Questions

1. **What additional technique or analysis have you personally applied to extend this work?**
   - Applied two Weeks 9–10 quantitative workflows strictly to FPT Corporation in R: (a) structural change testing on volatility (60-day rolling SD, formal OLS-CUSUM on squared returns, breakpoint/BIC evaluation, and pre- vs. post-break Historical VaR), and (b) a 20/60-day SMA crossover trading signal lagged by one day and backtested against buy-and-hold across both periods.
2. **What does your analysis reveal, and what are its practical implications?**
   - FPT's average return remained statistically stable (`p = 0.132`), but its volatility shifted significantly around `13 March 2025` (`p = 0.0117`), with daily SD jumping `38%` (`1.52%` → `2.10%`) and 95% daily VaR deepening from `-1.80%` to `-3.16%`.
   - **Risk managers:** Relying on the full two-year VaR (`-2.70%`) understates post-break downside risk (`-3.16%`) — risk limits should prioritise recent post-break market conditions.
   - **Individual investors:** The 20/60 crossover offers a clear defensive trade-off—accepting lower upside during calm rallies (`+30.0%` vs. `+63.7%`) to halve worst-case drawdowns (`-18.2%` vs. `-35.2%`) and cut post-break losses nearly in half (`-9.6%` vs. `-18.7%`).
   - **Financial analysts:** Statistical break dates should always be cross-checked against real-world catalysts (foreign outflows, global tech repricing, U.S. tariff uncertainty).
3. **How does your individual analysis add value beyond what was covered in the group report?**
   - Moves beyond static, backward-looking full-sample summaries by formally testing the group report's constant-risk assumption, updating downside risk estimates for 2025 market conditions, and evaluating a transparent, actionable decision rule.
4. **What are the limitations of your approach?**
   - **Statistical nuance:** CUSUM confirms a volatility shift (`p = 0.012`), whereas BIC is nearly tied between 0 breaks (`-5,782.5`) and 1 break (`-5,780.9`). Both results are reported transparently.
   - **Trading-rule assumptions:** Brokerage fees, Vietnam securities selling taxes, and slippage are omitted across the `8` trades; cash earns `0%`; and moving averages inherently lag turning points and underperform in sideways markets.
   - **Data & scope limits:** A two-year historical sample (`2024–2025`) does not guarantee future behaviour; closing prices exclude cash dividends; and single-stock scope (`FPT.VN` only) excludes portfolio diversification effects.

---

## 7. How to Reproduce in RStudio

1. Open [individual_fpt_structural_change.R](file:///d:/Final_Project/individual/individual_fpt_structural_change.R) in RStudio.
2. Set the working directory via **Session → Set Working Directory → To Source File Location** (so R automatically locates `../dataset.xlsx`).
3. Click **Source** (`Ctrl+Shift+S`).
4. Inspect **`regime_table`** and **`sma_table`** in the **Environment** pane, read the full printed test statistics in the **Console**, and use the left/right arrows in the **Plots** panel to review all 8 charts (click **Zoom** on the final dashboard).
