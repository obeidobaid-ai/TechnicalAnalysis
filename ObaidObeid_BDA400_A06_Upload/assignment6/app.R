# BDA400 Assignment 6: Portfolio Dashboard
# Step 1: Packages and stock-data download.

library(shiny)
library(ggplot2)
library(quantmod)
# Calculate the same complete-window SMA as Assignment 5,
# padded with NA so values stay aligned with their dates.
aligned_sma <- function(values, period) {
  result <- rep(NA_real_, length(values))
  
  if (length(values) >= period) {
    for (i in seq.int(period, length(values))) {
      window <- values[(i - period + 1L):i]
      result[i] <- sum(window) / period
    }
  }
  
  return(result)
}

# EMA calculation reused from Assignment 5 (first-price seed).
dashboard_ema <- function(values, period) {
  result <- numeric(length(values))
  if (length(values) == 0L) return(result)
  result[1] <- values[1]
  multiplier <- 2 / (period + 1)
  if (length(values) > 1L) {
    for (i in 2:length(values)) {
      result[i] <- (values[i] - result[i - 1L]) * multiplier +
        result[i - 1L]
    }
  }
  result
}

# RSI calculation reused from Assignment 5.
# Its first update repeats the final seed change, following that
# assignment's pseudocode rather than conventional Wilder initialization.
dashboard_rsi <- function(values, period = 14L) {
  result <- rep(NA_real_, length(values))
  if (length(values) <= period) return(result)
  changes <- diff(values)
  gains <- pmax(changes, 0)
  losses <- pmax(-changes, 0)
  avg_gain <- sum(gains[seq_len(period)]) / period
  avg_loss <- sum(losses[seq_len(period)]) / period
  for (i in seq.int(period + 1L, length(values))) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1L]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1L]) / period
    result[i] <- if (avg_gain == 0 && avg_loss == 0) {
      50
    } else if (avg_loss == 0) {
      100
    } else {
      100 - 100 / (1 + avg_gain / avg_loss)
    }
  }
  result
}

# Emit events only on a crossing, not on every bar above or below.
# Warm-up rows remain Unavailable; no position or profit is simulated.
ma_crossing_signals <- function(short_ma, long_ma) {
  stopifnot(length(short_ma) == length(long_ma))
  result <- rep("Unavailable", length(short_ma))
  ready <- is.finite(short_ma) & is.finite(long_ma)
  result[ready] <- "Hold"
  if (length(result) > 1L) {
    for (i in 2:length(result)) {
      if (ready[i] && ready[i - 1L]) {
        if (short_ma[i] > long_ma[i] &&
            short_ma[i - 1L] <= long_ma[i - 1L]) {
          result[i] <- "Buy"
        } else if (short_ma[i] < long_ma[i] &&
                   short_ma[i - 1L] >= long_ma[i - 1L]) {
          result[i] <- "Sell"
        }
      }
    }
  }
  result
}

# Known-result sanity checks for the alignment and event rules.
# These execute in R before downloading prices when the app starts.
stopifnot(
  isTRUE(all.equal(aligned_sma(c(2, 4, 6), 2), c(NA_real_, 3, 5))),
  all(is.na(aligned_sma(c(2, 4), 3))),
  identical(
    ma_crossing_signals(c(NA, 1, 3, 1, 3), c(NA, 2, 2, 2, 2)),
    c("Unavailable", "Hold", "Buy", "Sell", "Buy")
  ),
  identical(ma_crossing_signals(c(3, 3), c(2, 2)), c("Hold", "Hold")),
  identical(
    ma_crossing_signals(c(2, 3, 2, 1), c(2, 2, 2, 2)),
    c("Hold", "Buy", "Hold", "Sell")
  )
)

# Fetch historical daily prices from Yahoo Finance.
stock_data <- quantmod::getSymbols(
  "AAPL",
  src = "yahoo",
  from = "2023-01-01",
  to = "2023-07-01",
  auto.assign = FALSE
)

# Convert the downloaded prices into a plotting data frame.
stock_df <- data.frame(
  Date = as.Date(zoo::index(stock_data)),
  Open = as.numeric(quantmod::Op(stock_data)),
  High = as.numeric(quantmod::Hi(stock_data)),
  Low = as.numeric(quantmod::Lo(stock_data)),
  Close = as.numeric(quantmod::Cl(stock_data)),
  Volume = as.numeric(quantmod::Vo(stock_data))
)

# Inspect the downloaded data.
print(head(stock_df))
cat("\nDownloaded rows:", nrow(stock_df), "\n")

# Step 2: Dashboard interface.
ui <- fluidPage(
  titlePanel("Obeid's Stock Portfolio Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      h4("AAPL historical prices"),
      
      dateRangeInput(
        "date_range",
        "Select date range:",
        start = min(stock_df$Date),
        end = max(stock_df$Date),
        min = min(stock_df$Date),
        max = max(stock_df$Date)
      ),
      
      selectInput(
        "time_frame",
        "Select time frame:",
        choices = c("Daily", "Weekly", "Monthly")
      ),
      selectInput(
        "chart_type",
        "Select chart type:",
        choices = c("Line", "Area", "Candlestick")
      ),
      checkboxInput(
        "show_ma",
        "Show moving averages",
        value = TRUE
      ),
      numericInput("short_period", "Short SMA period (bars):",
                   value = 10, min = 2, max = 100, step = 1),
      numericInput("long_period", "Long SMA period (bars):",
                   value = 30, min = 3, max = 200, step = 1),
      checkboxInput("show_signals", "Show Buy/Sell markers", value = TRUE),
      checkboxInput("show_rsi", "Show RSI panel", value = TRUE),
      checkboxInput("show_macd", "Show MACD panel", value = TRUE),
      helpText("Indicator periods count bars in the selected time frame."),
      helpText("Buy: short SMA crosses above long SMA. Sell: crosses below. Otherwise Hold after warm-up. Signals are calculated at bar close."),
      helpText("Source: Yahoo Finance. Prices shown in USD.")
    ),
    
    mainPanel(
      plotOutput("stock_chart", height = "450px"),
      textOutput("record_count"),
      verbatimTextOutput("signal_summary"),
      conditionalPanel(
        condition = "input.show_rsi",
        plotOutput("rsi_chart", height = "230px")
      ),
      conditionalPanel(
        condition = "input.show_macd",
        plotOutput("macd_chart", height = "270px")
      ),
      h4("Latest bars and signals"),
      tableOutput("signal_table"),
      downloadButton("download_signals", "Download prices and signals")
    )
  )
)

# Step 3: Reactive data and chart.
server <- function(input, output, session) {
  
  chart_data <- reactive({
    req(input$date_range, input$short_period, input$long_period)
    validate(
      need(input$short_period >= 2 && input$short_period <= 100 &&
             input$short_period == floor(input$short_period),
           "Short SMA period must be an integer from 2 to 100."),
      need(input$long_period >= 3 && input$long_period <= 200 &&
             input$long_period == floor(input$long_period),
           "Long SMA period must be an integer from 3 to 200."),
      need(input$short_period < input$long_period,
           "Short SMA period must be smaller than long SMA period.")
    )
    
    # Filter the daily observations.
    dates <- as.Date(zoo::index(stock_data))
    
    selected <- stock_data[
      dates >= input$date_range[1] &
        dates <= input$date_range[2]
    ]
    
    validate(
      need(nrow(selected) > 0, "No trading data in this range.")
    )
    
    # Aggregate complete OHLC bars for the selected time frame.
    selected <- switch(
      input$time_frame,
      "Daily" = selected,
      "Weekly" = xts::to.weekly(
        selected, indexAt = "endof", name = "price"
      ),
      "Monthly" = xts::to.monthly(
        selected, indexAt = "endof", name = "price"
      )
    )
    
    
    prices <- data.frame(
      Date = as.Date(zoo::index(selected)),
      Open = as.numeric(quantmod::Op(selected)),
      High = as.numeric(quantmod::Hi(selected)),
      Low = as.numeric(quantmod::Lo(selected)),
      Close = as.numeric(quantmod::Cl(selected))
    )

    # Calculate all indicators on the selected bars, keeping dates aligned.
    prices$SMA_short <- aligned_sma(prices$Close, input$short_period)
    prices$SMA_long <- aligned_sma(prices$Close, input$long_period)
    prices$Signal <- ma_crossing_signals(prices$SMA_short, prices$SMA_long)
    prices$RSI <- dashboard_rsi(prices$Close, 14L)
    prices$MACD <- dashboard_ema(prices$Close, 12L) -
      dashboard_ema(prices$Close, 26L)
    prices$MACD_signal <- dashboard_ema(prices$MACD, 9L)
    prices$MACD_histogram <- prices$MACD - prices$MACD_signal
    prices

  })
  
  output$stock_chart <- renderPlot({
    prices <- chart_data()

    validate(
      need(nrow(prices) >= 2, "Select a wider date range.")
    )
    
    p <- ggplot(prices, aes(x = Date))
    
    if (input$chart_type == "Line") {
      p <- p +
        geom_line(aes(y = Close), color = "#1565C0") +
        geom_point(aes(y = Close), color = "#1565C0", size = 1)
      
    } else if (input$chart_type == "Area") {
      p <- p +
        geom_area(
          aes(y = Close),
          fill = "#90CAF9",
          alpha = 0.6
        ) +
        geom_line(aes(y = Close), color = "#1565C0")
      
    } else {
      half_width <- switch(
        input$time_frame,
        "Daily" = 0.35,
        "Weekly" = 2,
        "Monthly" = 8
      )
      
      p <- p +
        geom_segment(
          aes(xend = Date, y = Low, yend = High),
          color = "#444444"
        ) +
        geom_rect(
          aes(
            xmin = Date - half_width,
            xmax = Date + half_width,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Close >= Open
          ),
          color = "#444444"
        ) +
        scale_fill_manual(
          values = c("FALSE" = "#D32F2F", "TRUE" = "#2E7D32"),
          labels = c("FALSE" = "Down", "TRUE" = "Up"),
          name = "Candle"
        )
    }
    
    # Overlay moving averages on any selected chart type.
    if (isTRUE(input$show_ma)) {
      if (sum(is.finite(prices$SMA_short)) >= 2) {
        p <- p + geom_line(
          data = prices,
          aes(y = SMA_short, color = "Short SMA"),
          linewidth = 0.9,
          na.rm = TRUE
        )
      }
      
      if (sum(is.finite(prices$SMA_long)) >= 2) {
        p <- p + geom_line(
          data = prices,
          aes(y = SMA_long, color = "Long SMA"),
          linewidth = 0.9,
          na.rm = TRUE
        )
      }
      
      p <- p + scale_color_manual(
        name = "Moving averages",
        values = c(
          "Short SMA" = "#EF6C00",
          "Long SMA" = "#7B1FA2"
        ),
        breaks = c("Short SMA", "Long SMA"),
        labels = c(
          paste(input$short_period, "bar SMA"),
          paste(input$long_period, "bar SMA")
        )
      )
    }


    # Annotate event bars only; Hold is available in the results table.
    if (isTRUE(input$show_signals)) {
      buys <- prices[prices$Signal == "Buy", , drop = FALSE]
      sells <- prices[prices$Signal == "Sell", , drop = FALSE]
      if (nrow(buys) > 0L) {
        p <- p +
          geom_point(data = buys, aes(y = Low), shape = 24,
                     fill = "#2E7D32", color = "#1B5E20", size = 3) +
          geom_text(data = buys, aes(y = Low), label = "Buy",
                    color = "#1B5E20", vjust = 1.7, size = 3)
      }
      if (nrow(sells) > 0L) {
        p <- p +
          geom_point(data = sells, aes(y = High), shape = 25,
                     fill = "#D32F2F", color = "#B71C1C", size = 3) +
          geom_text(data = sells, aes(y = High), label = "Sell",
                    color = "#B71C1C", vjust = -0.9, size = 3)
      }
    }

    p +
      labs(
        title = paste("AAPL", input$time_frame, input$chart_type),
        x = "Date",
        y = "Price (USD)"
      ) +
      theme_minimal(base_size = 13)
  })
  
  # RSI has its own 0-100 scale, separate from the USD price scale.
  output$rsi_chart <- renderPlot({
    req(isTRUE(input$show_rsi))
    prices <- chart_data()
    validate(need(
      sum(is.finite(prices$RSI)) >= 2L,
      "RSI needs at least 16 selected bars to draw a line. Select a wider range or Daily."
    ))
    ggplot(prices, aes(x = Date, y = RSI)) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed",
                 color = "#757575") +
      geom_line(color = "#7B1FA2", linewidth = 0.8, na.rm = TRUE) +
      scale_y_continuous(limits = c(0, 100)) +
      scale_x_date(limits = range(prices$Date)) +
      labs(title = "RSI (14 bars)", x = "Date", y = "RSI",
           subtitle = "Dashed reference levels: 30 and 70") +
      theme_minimal(base_size = 12)
  })

  # MACD, signal line, and histogram share their own USD-difference scale.
  output$macd_chart <- renderPlot({
    req(isTRUE(input$show_macd))
    prices <- chart_data()
    validate(need(
      nrow(prices) >= 26L,
      "MACD display needs at least 26 selected bars. Select a wider range or Daily."
    ))
    bar_width <- switch(input$time_frame,
                        "Daily" = 0.7, "Weekly" = 4, "Monthly" = 16)
    ggplot(prices, aes(x = Date)) +
      geom_hline(yintercept = 0, color = "#757575") +
      geom_col(aes(y = MACD_histogram), width = bar_width,
               fill = "#B0BEC5", alpha = 0.8) +
      geom_line(aes(y = MACD, color = "MACD"), linewidth = 0.8) +
      geom_line(aes(y = MACD_signal, color = "Signal"), linewidth = 0.8) +
      scale_color_manual(values = c("MACD" = "#1565C0", "Signal" = "#EF6C00")) +
      labs(title = "MACD (12, 26, 9 bars)", x = "Date",
           y = "Price difference (USD)", color = NULL,
           subtitle = "Grey bars: MACD minus signal line") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "bottom")
  })

  output$signal_summary <- renderText({
    prices <- chart_data()
    counts <- table(factor(prices$Signal,
                           levels = c("Buy", "Sell", "Hold", "Unavailable")))
    paste0(
      "SMA rule: ", input$short_period, " / ", input$long_period,
      " bars | Latest result: ", tail(prices$Signal, 1), "\n",
      "Buy: ", counts["Buy"], " | Sell: ", counts["Sell"],
      " | Hold: ", counts["Hold"], " | Warm-up: ", counts["Unavailable"],
      "\nSignals use closing data and are not simulated executions."
    )
  })

  output$signal_table <- renderTable({
    prices <- chart_data()
    result <- tail(prices[, c("Date", "Close", "SMA_short", "SMA_long", "Signal")], 10)
    result$Date <- as.character(result$Date)
    result
  }, digits = 2, rownames = FALSE)

  output$download_signals <- downloadHandler(
    filename = function() paste0("AAPL_", input$time_frame, "_signals.csv"),
    content = function(file) {
      write.csv(chart_data(), file, row.names = FALSE, na = "")
    }
  )

  output$record_count <- renderText({
    paste("Displayed price bars:", nrow(chart_data()))
  })
}

# Launch the dashboard.
shinyApp(ui = ui, server = server)