# Structural Change Explained & How the Calculation Works in R

**Module:** ECON60138 — Data Analytics for Finance (Week 9 Part 2)  
**Student ID:** 30065129  
**Focal Company:** FPT Corporation (`FPT.VN`, 2024–2025)  
**R Script:** [individual_fpt_structural_change.R](file:///d:/Data-project/individual_fpt_structural_change.R)

---

## 1. What Is a Structural Change?

A **structural change** (or structural break) is a **lasting shift** in the underlying behaviour of a time series—such as a stock moving from a calm risk environment to a persistently more volatile one—rather than a single unusual day or short-lived shock.

In finance, testing for structural change matters because standard metrics like volatility and Value at Risk (VaR) assume the past represents the present. If risk shifted permanently halfway through a two-year dataset, averaging all two years together blends two different environments and misstates current risk.

---

## 2. How the Calculation Works in R (Step by Step)

In [individual_fpt_structural_change.R](file:///d:/Data-project/individual_fpt_structural_change.R), structural change is measured in four steps following Week 9 Part 2.

### Preparation: Log Returns & Squared Returns

- **Daily log returns (`LogReturn`):**
  $$r_t = \ln\!\left(\frac{P_t}{P_{t-1}}\right)$$
  Calculated via `diff(log(Close))` on the 496 aligned HOSE trading days (`495` daily returns after excluding 26 zero-volume public-holiday rows).
- **Squared returns (`SqReturn <- LogReturn^2`):**
  Average daily returns hover near zero, and large gains (`+5%`) cancel out large drops (`-5%`). Squaring turns every big price move—up or down—into a large positive number ($r_t^2$). Because a stock's average squared return approximates its variance, testing for a shift in the **mean of squared returns** is a direct test for a shift in **volatility (risk)**.

---

### Step 1: 60-Day Rolling Volatility (`zoo::rollapply`)

```r
window_size <- 60
fpt$RollSD <- rollapply(fpt$LogReturn, window_size, sd, fill = NA, align = "right")
```

- Slides a 60-trading-day (~3-month) window forward one day at a time and computes the standard deviation (`sd`) of the past 60 returns (`align = "right"` ensures no future data leaks into the calculation).
- **Role:** A visual first look. It shows FPT's rolling volatility sitting near `1.1%–1.5%` in late 2024 before surging to `2.68%` in spring 2025—but visual plots alone cannot separate true structural breaks from ordinary volatility clustering.

---

### Step 2: Formal OLS-CUSUM Test (`strucchange::efp` & `sctest`)

```r
fpt_cusum_mean <- efp(LogReturn ~ 1, data = fpt, type = "OLS-CUSUM")
sctest_mean <- sctest(fpt_cusum_mean)

fpt_cusum_vol <- efp(SqReturn ~ 1, data = fpt, type = "OLS-CUSUM")
sctest_vol <- sctest(fpt_cusum_vol)
```

**What R calculates under the hood:**

1. **Fit a constant-risk baseline (`SqReturn ~ 1`):** Assumes risk never changed and equals the single full-sample average $\bar{y}$.
2. **Compute daily deviations (residuals):** For each day $i$, $e_i = y_i - \bar{y}$ (negative on calmer-than-average days, positive on more-volatile-than-average days).
3. **Accumulate a running sum (CUmulative SUM = CUSUM):**
   $$W_n(t) = \frac{1}{\hat{\sigma}\sqrt{n}} \sum_{i=1}^{\lfloor nt \rfloor} e_i$$
   - Because OLS residuals sum to zero over the full sample, the CUSUM path always starts at `0` and ends at `0`.
   - **If risk is stable:** positive and negative deviations cancel out, so the line wanders close to `0`.
   - **If risk shifts upward mid-sample:** calmer early days pile up negative residuals (pulling the line steadily downward), and volatile later days pile up positive residuals (pulling it sharply back up to `0`), forming a deep V-shape.
4. **Test against the 5% critical boundary ($\pm 1.358$):** `sctest()` takes the furthest point from zero, $S_0 = \max |W_n(t)|$, and computes its $p$-value:
   - **Mean return (`LogReturn ~ 1`):** $S_0 = 1.1662$, $p = 0.1317$ → stays inside the boundary (mean return is statistically stable).
   - **Volatility (`SqReturn ~ 1`):** $S_0 = 1.6029$, $p = 0.0117$ → crosses the 5% boundary on `2025-03-14` (statistically significant shift in risk).

---

### Step 3: Pinpointing the Break Date (`strucchange::breakpoints`)

```r
fpt_bp  <- breakpoints(SqReturn ~ 1, data = fpt)
fpt_bp1 <- breakpoints(fpt_bp, breaks = 1)
break_idx  <- fpt_bp1$breakpoints
break_date <- fpt$Date[break_idx]
```

**What R calculates under the hood:**

1. **Bai–Perron optimal partitioning:** R tests candidate split dates across the series (keeping a minimum segment size of 15% of observations so neither half is too short) and picks the split that minimizes total **Residual Sum of Squares (RSS)**—the sum of squared errors around each segment's own average:
   $$\text{RSS}(k) = \sum_{i=1}^{k} (y_i - \bar{y}_1)^2 + \sum_{i=k+1}^{n} (y_i - \bar{y}_2)^2$$
   The best single split occurs at **observation 293 (`13 March 2025`)**.
2. **Model selection via BIC (Bayesian Information Criterion):** Adding more breaks always lowers RSS, so BIC adds a penalty for each extra break (lower BIC = better balance of fit and simplicity):
   - `0 breaks`: BIC = `-5,782.5`
   - `1 break`: BIC = `-5,780.9`
   - `2 breaks`: BIC = `-5,778.8`
   - Because sharp single-day spikes exist in both halves, BIC is nearly tied between 0 and 1 break. Following Week 9 guidance, both the significant CUSUM test (`p = 0.0117`) and the borderline BIC result are reported transparently.

---

### Step 4: Quantifying the Impact (`sd` & Historical `quantile` VaR)

```r
pre_seg  <- fpt %>% filter(Date <= break_date)
post_seg <- fpt %>% filter(Date >  break_date)
```

Splits the 495 returns into `293` pre-break days (`pre_seg`) and `202` post-break days (`post_seg`), then recomputes risk on each segment:

| Metric | R Calculation | Before 13 Mar 2025 (`293` days) | Full Sample (`495` days) | After 13 Mar 2025 (`202` days) |
| :--- | :--- | :---: | :---: | :---: |
| **Daily Volatility** | `sd(r) * 100` | `1.52%` | `1.78%` | **`2.10%`** (`+38%` jump) |
| **Annualised Volatility** | `sd(r) * sqrt(252) * 100` | `24.1%` | `28.3%` | **`33.4%`** |
| **95% Historical VaR** | `quantile(r, 0.05) * 100` | `-1.80%` | `-2.70%` | **`-3.16%`** |
| **99% Historical VaR** | `quantile(r, 0.01) * 100` | `-3.46%` | `-4.87%` | **`-7.21%`** |

---

## 3. Quick Summary Sentence for Q&A

> *"In R, I squared daily log returns so volatility becomes a level we can test, used an OLS-CUSUM test to check whether cumulative deviations from the two-year average crossed the 5% stability threshold (`p = 0.0117`), used Bai–Perron breakpoint estimation to locate the split on 13 March 2025, and recomputed volatility and Historical VaR on the post-break segment to measure the practical risk increase."*
