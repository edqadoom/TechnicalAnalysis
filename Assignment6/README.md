# Technical Analysis Using R — Visualization Stage

**Eman D. M. Qadoom** · CDI College · BDA400 · Assignment 6

[Assignment repository](https://github.com/edqadoom/TechnicalAnalysis/tree/main/Assignment6)

This Shiny dashboard tracks a selected stock across daily, weekly and monthly bars. It shows when a change in trend triggers a trade and how an RSI filter changes the signal history.

## Run the project

Download the repository, open Assignment6 as the working directory in RStudio and run `shiny::runApp(".")` at the console or use **Run App**. The script installs missing packages from CRAN. Run `source("tests.R")` for the offline checks.

## Data and controls

- Yahoo Finance uses quantmod to request AAPL, IBM or MSFT with up to ten years of earlier observations. Network errors produce a message and leave the source selector available.
- Plotly AAPL downloads the [historical Apple OHLC file](https://github.com/plotly/datasets/blob/master/finance-charts-apple.csv). Local AAPL uses the same first five fields in apple.csv for reproducible startup. The archive runs from February 2015 to February 2017. Price levels can differ across providers due to subsequent splits.
- Each weekly or monthly bar takes the first open, highest high, lowest low and last close. Dates filter bar endpoints after calculation. The last bar can be incomplete. For monthly archive data use periods 3 and 6 with the default dates.
- Switch among line, candlestick and area views. Area shading starts at the visible low. The two averages share a scale with price. RSI and MACD have synchronized panels. Each display checkbox works independently of the trading calculation.

## Signal rules

The fast SMA crossing above the slow SMA generates Buy. A downward cross generates Sell. Alternatively, the MACD line crossing its signal line requires a close above the fast SMA for Buy or below it for Sell. The optional RSI filter accepts buys below the chosen threshold and sells above 100 minus that threshold. All other bars, including periods without enough history, are Hold. Export the CSV to inspect each bar.

The default daily chart for July through December 2016 has 127 sessions, three buys, two sells and 122 holds. The final crossover occurred on December 22 at $116.29. The last session closed at $115.82 with no new crossover.
