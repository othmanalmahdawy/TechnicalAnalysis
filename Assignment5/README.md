# BDA400 – Assignment 5: Technical Analysis using R, Development Phase

## Files
- `sma.R` – Simple Moving Average
- `ema.R` – Exponential Moving Average
- `macd.R` – MACD line, signal line, and histogram
- `stdev.R` – Standard deviation
- `linreg.R` – Linear regression
- `rsi.R` – Relative Strength Index
- `stoch_rsi.R` – Stochastic RSI
- `crossover.R` – Crossover signals
- `crossunder.R` – Crossunder signals

## Requirements
The indicator calculations are implemented with base R functions. No external R package is required for these scripts.

## How to run
1. Open RStudio.
2. Set the working directory to the folder containing these files, or open the project folder.
3. Source the required function files. For example:

```r
source("sma.R")
source("ema.R")
source("macd.R")
source("stdev.R")
source("linreg.R")
source("rsi.R")
source("stoch_rsi.R")
source("crossover.R")
source("crossunder.R")
```

`macd.R` uses `ema()`, and `stoch_rsi.R` uses `rsi()` and `sma()`, so source those dependency files before calling the dependent function.

## Example calls

```r
sample_data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

sma(sample_data, period = 3)
ema(sample_data, period = 3)
macd(sample_data, short_period = 3, long_period = 5, signal_period = 2)
stdev(sample_data)
linreg(sample_data, regressionLength = 5, regressionOffset = 0)
rsi(sample_data, period = 5)
stoch_rsi(sample_data, period = 5, k_period = 3, d_period = 2)

crossover(
  c(1, 2, 4, 3),
  c(2, 2, 3, 4)
)

crossunder(
  c(3, 2, 1, 2),
  c(2, 2, 2, 2)
)
```
