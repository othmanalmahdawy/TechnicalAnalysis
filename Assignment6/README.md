[README.md](https://github.com/user-attachments/files/35590468/README.md)
# BDA400 – Assignment 6
## Technical Analysis using R: Visualization Phase

**Student:** Othman Al-Mahdawy  
**Course:** BDA400 – Data Science Tools and Techniques

This Shiny application retrieves AAPL historical stock data from Yahoo Finance. It provides a date-range selector, Daily/Weekly/Monthly time frames, Line/Area/Candlestick charts, selectable Moving Averages (SMA 20 and SMA 50), RSI and MACD, and Buy/Sell annotations based on a moving-average crossover rule.

Required packages: shiny, ggplot2, quantmod, TTR, gridExtra.

To run: open `app.R` in RStudio and select **Run App**.

Trading rule:
- Buy: SMA 20 crosses above SMA 50.
- Sell: SMA 20 crosses below SMA 50.
- Hold: no new crossover occurs.

Data source: Yahoo Finance through the `quantmod` package.
