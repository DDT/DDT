# Financial Time-Series & Change-Point Analysis Tools (`tools.r`)

A lightweight R utility library for quantitative time-series analysis, change-point detection, rolling volatility calculation, cross-correlation mapping, and multi-panel diagnostic plotting.

---

## Prerequisites & Installation

This script relies on the `changepoint` and `portfolio` R packages.

### Installing Packages in R
```r
install.packages(c("changepoint", "portfolio"), repos = "https://cloud.r-project.org")
```

### Persistent Setup on Ephemeral Linux Environments (e.g., Google Cloud Shell)
If you are running R inside an ephemeral container where system packages reset across sessions, install packages into a persistent user library inside your `/home` directory:

```bash
mkdir -p ~/R/library
echo 'R_LIBS_USER="~/R/library"' >> ~/.Renviron
Rscript -e 'install.packages(c("changepoint", "portfolio"), lib="~/R/library", repos="https://cloud.r-project.org")'
```

---

## Function Reference

| Function | Arguments | Description |
| :--- | :--- | :--- |
| `normalize.vector(x)` | `x`: Numeric vector or matrix | Normalizes `x` to unit length (`1`) using the Frobenius norm. |
| `getLogReturns(x)` | `x`: Numeric matrix or data frame of positive prices | Computes period-over-period logarithmic returns: $\ln(P_t / P_{t-1})$. |
| `getcpt(mts)` | `mts`: Multivariate time-series matrix | Smooths each column via `smooth.spline()` and detects mean shifts using the PELT algorithm (`cpt.mean`). Returns spline fits and `(x, y)` coordinates of detected change points. |
| `plot.mts(x, cpt, ylab, filename, plot.all.cpt)` | `x`: Multivariate time-series matrix<br>`cpt`: Output from `getcpt()` *(optional)*<br>`ylab`: Y-axis label (default: `"Value"`)<br>`filename`: Output prefix for PNGs *(optional)*<br>`plot.all.cpt`: Logical; overlays change points from all other series in purple (default: `FALSE`) | Generates 2×2 grid plots per page of raw time series, smoothed splines, and change points. Saves numbered PNG files if `filename` is provided, or plots directly to the active graphics device. |
| `sliding.sd(x, window.size)` | `x`: Numeric vector<br>`window.size`: Rolling window length (default: `15`) | Computes the rolling sample standard deviation across `x` over `window.size` observations. |
| `ccf.matrix(mts)` | `mts`: Multivariate time-series matrix | Builds a symmetric matrix containing the maximum absolute cross-correlation (`ccf`) across lags for every pair of series. |
| `ddt.getAllData(symbols)` | `symbols`: Character vector of ticker symbols | *(Legacy)* Fetches historical CSV data sorted by `unixTS` from the `datadriventrading.com` API. |
| `ddt.getTodaysData(symbols)` | `symbols`: Character vector of ticker symbols | *(Legacy)* Fetches intraday CSV data from the `datadriventrading.com` API. |

---

## Quick Start Example

Load `tools.r` into your R script or interactive session and run the pipeline on a multivariate price matrix:

```r
source("tools.r")

# 1. Create sample multivariate price data (or load your own matrix/data.frame)
set.seed(42)
prices <- cbind(
  StockA = cumsum(rnorm(100, mean = 0.2, sd = 1.0)) + 100,
  StockB = cumsum(rnorm(100, mean = -0.1, sd = 1.2)) + 80
)

# 2. Compute log returns and cross-correlation matrix
returns <- getLogReturns(prices)
cor_matrix <- ccf.matrix(returns)
print(cor_matrix)

# 3. Compute 15-period rolling volatility for StockA
rolling_vol <- sliding.sd(prices[, "StockA"], window.size = 15)

# 4. Detect change points and export 2x2 diagnostic charts to PNG
cpts <- getcpt(prices)
plot.mts(prices, cpt = cpts, ylab = "Price", filename = "output_chart_")
```

---

## Notes & Caveats

* **Legacy API Endpoints:** The helper functions `ddt.getAllData()` and `ddt.getTodaysData()` point to `http://datadriventrading.com/mysql_api.php?symbol=`, which is no longer active. Replace them with a modern market data source (such as `quantmod::getSymbols()` or local CSV imports) for live data.
* **Headless Environments:** When running via `Rscript` on servers without a display (such as Cloud Shell or SSH terminals), always pass the `filename` argument to `plot.mts()` so plots export cleanly to `.png` files.
