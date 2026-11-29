# BDA400 Assignment 6 Portfolio Dashboard

**Student:** Obeid Obaid  
**Assignment:** Technical Analysis using R, Visualization Phase  
**Repository folder:** https://github.com/obeidobaid-ai/TechnicalAnalysis/tree/main/assignment6

## Run in RStudio

1. Install required packages once in the Console:

```r
install.packages(c("shiny", "ggplot2", "quantmod"), repos = "https://cloud.r-project.org")
```

2. Keep `app.R` in this folder. Open it in RStudio and click **Run App**.
   Alternatively, from this folder run `shiny::runApp(".")`.
3. An internet connection is required for the Yahoo Finance download.
4. The app uses AAPL daily OHLC prices from January 1 to July 1, 2023
   (the successful download shown in the screenshots contains 124 bars,
   January 3 through June 30). The sidebar filters this downloaded interval;
   it does not fetch a new ticker or dates outside that interval.
5. Change Daily/Weekly/Monthly, chart type, indicator visibility, and SMA periods.
6. Use **Download prices and signals** to save the currently selected results.

## Features

- Line, area, and candlestick charts.
- Date filtering and actual OHLC aggregation for weekly/monthly views.
- Aligned, optional short and long SMA overlays.
- Optional RSI and MACD panels with separate, labelled units.
- Adjustable short and long SMA periods, with short less than long.
- Green Buy and red Sell annotations on crossing bars.
- Hold on other bars once both moving averages are available.
- Explicit Unavailable status before the long average has enough history.
- Counts, latest-bar table, and CSV export including indicators and signals.

## Calculation conventions

SMA uses complete windows and leading NA padding, preserving the ending date.
EMA is seeded with the first price, as in Assignment 5. RSI preserves Assignment
5's supplied pseudocode: averages use the first period changes, then the update
at period + 1 repeats the last seed change. This differs from conventional
Wilder initialization. The flat-series RSI convention is 50. MACD uses 12/26
EMAs, a 9-bar EMA signal line, and their histogram difference. MACD display
requires at least 26 bars; RSI needs 16 bars to draw a 14-bar line. Short-history
messages are expected when, for example, six monthly bars are selected.

Indicators are calculated after date filtering and aggregation. Their periods
therefore count selected bars and their values depend on the selected range.
The first/last weekly or monthly bar can be a partial period. Hiding an indicator
changes visibility only; it does not change the trading rule.

## Trading rule

A Buy occurs only if the short SMA is now greater than the long SMA and was
previously on or below it. A Sell is the reverse. The first bar with both averages
available is Hold, not an invented crossing. Missing warm-up values cannot
produce a Buy or Sell. Signals become known at the bar close; this dashboard
does not simulate trade execution, positions, transaction costs, or profit.

## Verification record

Observed in the student's RStudio screenshots:

| Check | Observed result |
|---|---|
| Yahoo Finance download | 124 daily AAPL bars |
| Time-frame aggregation | 124 daily, 26 weekly, 6 monthly bars |
| Candlestick rendering | Green/red OHLC candles displayed |
| Moving averages | Both overlay lines displayed |
| RSI and MACD | Both panels displayed with labelled reference lines/legend |
| Default 10/30 signal summary | Buy 1, Sell 1, Hold 93, warm-up 29 |
| Signal total reconciliation | 1 + 1 + 93 + 29 = 124 |
| Chart annotations | Buy and Sell markers visible |
| Latest results | Last ten dates displayed with Close, SMAs, and Hold |
| Startup known-result checks | App opened after alignment/crossover assertions |

Not yet confirmed by a screenshot or output: CSV download contents, the 5/30
parameter-change results, marker visibility toggling, and invalid-period messages.
Use `verify_indicators.R` for independent known-result and prefix-invariance
checks without fetching market data. Run it from this folder; successful checks
write `verification_results.txt`. Do not describe a check as passed before running it.

## Submission

Upload the entire `assignment6` folder to the existing TechnicalAnalysis GitHub
repository. Confirm the folder URL above opens publicly. The Word cover page
`ObaidObeid_BDA400_A06.docx` is the LMS submission document. The cover page URL
is the intended upload location and must exist before LMS submission.

## AI assistance and source

ChatGPT assisted with drafting and correcting the R code, documentation, and
known-result checks. The student ran the app and supplied screenshots.
Source: BDA400 Assignment 6 - Technical Analysis using R, Visualization Phase,
supplied course instructions. Data provider: Yahoo Finance through quantmod.
