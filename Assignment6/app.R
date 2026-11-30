# BDA400 - Assignment 6
# Technical Analysis using R: Visualization Phase

# 1. Install and load the required packages
required_packages <- c("shiny", "ggplot2", "quantmod", "TTR", "gridExtra")

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(gridExtra)

# 2. Select the stock and collect historical data
stock_symbol <- "AAPL"

get_stock_data <- function(start_date, end_date) {
  from_date <- as.Date(start_date) - 120
  to_date <- as.Date(end_date) + 1

  tryCatch(
    getSymbols(
      Symbols = stock_symbol,
      src = "yahoo",
      from = from_date,
      to = to_date,
      auto.assign = FALSE,
      warnings = FALSE
    ),
    error = function(e) {
      stop(paste("Unable to download stock data:", e$message))
    }
  )
}

# Convert daily observations to weekly or monthly OHLC observations.
convert_timeframe <- function(stock_xts, timeframe) {
  if (timeframe == "Weekly") {
    return(to.weekly(stock_xts, indexAt = "lastof", OHLC = TRUE))
  }

  if (timeframe == "Monthly") {
    return(to.monthly(stock_xts, indexAt = "lastof", OHLC = TRUE))
  }

  stock_xts
}

# Prepare the stock data for visualization.
prepare_stock_frame <- function(stock_xts) {
  result <- data.frame(
    Date = as.Date(index(stock_xts)),
    Open = as.numeric(Op(stock_xts)),
    High = as.numeric(Hi(stock_xts)),
    Low = as.numeric(Lo(stock_xts)),
    Close = as.numeric(Cl(stock_xts)),
    Volume = as.numeric(Vo(stock_xts))
  )

  result[complete.cases(result), ]
}

# 3. Calculate technical indicators and trading signals.
calculate_indicators <- function(data) {
  data$SMA20 <- as.numeric(SMA(data$Close, n = 20))
  data$SMA50 <- as.numeric(SMA(data$Close, n = 50))
  data$RSI <- as.numeric(RSI(data$Close, n = 14))

  macd_result <- MACD(
    data$Close,
    nFast = 12,
    nSlow = 26,
    nSig = 9,
    maType = "EMA"
  )

  data$MACD <- as.numeric(macd_result[, 1])
  data$MACD_Signal <- as.numeric(macd_result[, 2])

  # Buy when SMA20 crosses above SMA50.
  # Sell when SMA20 crosses below SMA50.
  # Otherwise, the signal is Hold.
  spread <- data$SMA20 - data$SMA50
  previous_spread <- c(NA, head(spread, -1))

  data$Signal <- "Hold"

  data$Signal[
    !is.na(spread) & !is.na(previous_spread) &
      spread > 0 & previous_spread <= 0
  ] <- "Buy"

  data$Signal[
    !is.na(spread) & !is.na(previous_spread) &
      spread < 0 & previous_spread >= 0
  ] <- "Sell"

  data
}

# 4. Shiny user interface
ui <- fluidPage(
  titlePanel("Technical Analysis using R"),

  sidebarLayout(
    sidebarPanel(
      dateRangeInput(
        "date_range",
        "Select Date Range:",
        start = "2023-01-01",
        end = Sys.Date(),
        min = "2010-01-01",
        max = Sys.Date()
      ),

      selectInput(
        "time_frame",
        "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),

      selectInput(
        "chart_type",
        "Select Chart Type:",
        choices = c("Line", "Area", "Candlestick"),
        selected = "Line"
      ),

      checkboxGroupInput(
        "technical_indicators",
        "Technical Indicators:",
        choices = c(
          "Moving Average 20" = "SMA20",
          "Moving Average 50" = "SMA50",
          "RSI" = "RSI",
          "MACD" = "MACD"
        ),
        selected = c("SMA20", "SMA50")
      )
    ),

    mainPanel(
      plotOutput("stock_chart", height = "500px"),

      conditionalPanel(
        condition = "input.technical_indicators.includes('RSI') || input.technical_indicators.includes('MACD')",
        plotOutput("indicator_chart", height = "350px")
      )
    )
  )
)

# 5. Shiny server: data filtering, indicators, chart, and annotations
server <- function(input, output, session) {

  stock_data <- reactive({
    req(input$date_range)

    validate(
      need(input$date_range[1] <= input$date_range[2],
           "Please select a valid date range.")
    )

    downloaded <- get_stock_data(
      input$date_range[1],
      input$date_range[2]
    )

    period_data <- convert_timeframe(downloaded, input$time_frame)
    frame <- prepare_stock_frame(period_data)

    # Calculate indicators before filtering to the selected dates.
    frame <- calculate_indicators(frame)

    frame <- frame[
      frame$Date >= as.Date(input$date_range[1]) &
        frame$Date <= as.Date(input$date_range[2]),
    ]

    validate(
      need(nrow(frame) > 0,
           "No stock data is available for the selected date range.")
    )

    frame
  })

  # Display the stock price and selected technical indicators.
  output$stock_chart <- renderPlot({
    data <- stock_data()
    p <- ggplot(data, aes(x = Date))

    if (input$chart_type == "Line") {
      p <- p +
        geom_line(aes(y = Close), colour = "steelblue", linewidth = 0.7)
    } else if (input$chart_type == "Area") {
      p <- p +
        geom_area(aes(y = Close), fill = "skyblue", alpha = 0.4) +
        geom_line(aes(y = Close), colour = "steelblue", linewidth = 0.5)
    } else {
      p <- p +
        geom_segment(
          aes(xend = Date, y = Low, yend = High),
          colour = "grey35",
          linewidth = 0.45
        ) +
        geom_rect(
          aes(
            xmin = Date - 0.35,
            xmax = Date + 0.35,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Close >= Open
          ),
          colour = "grey25"
        ) +
        scale_fill_manual(
          values = c("TRUE" = "darkgreen", "FALSE" = "firebrick"),
          name = "Price Direction"
        )
    }

    if ("SMA20" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = SMA20, colour = "SMA 20"),
                  linewidth = 0.7, na.rm = TRUE)
    }

    if ("SMA50" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = SMA50, colour = "SMA 50"),
                  linewidth = 0.7, na.rm = TRUE)
    }

    # Annotate Buy and Sell crossover signals on the stock chart.
    signal_points <- data[data$Signal %in% c("Buy", "Sell"), ]

    if (nrow(signal_points) > 0) {
      p <- p +
        geom_point(
          data = signal_points,
          aes(y = Close, shape = Signal, colour = Signal),
          size = 3
        ) +
        geom_text(
          data = signal_points,
          aes(y = Close, label = Signal, colour = Signal),
          vjust = -1,
          size = 3,
          show.legend = FALSE
        )
    }

    p +
      labs(
        title = paste(stock_symbol, "Stock Price"),
        x = "Date",
        y = "Price (USD)",
        colour = "Series",
        shape = "Trading Signal"
      ) +
      theme_minimal() +
      theme(legend.position = "bottom")
  })

  # Display RSI and MACD as aligned technical-indicator plots.
  # They use different numerical scales from the stock price.
  output$indicator_chart <- renderPlot({
    data <- stock_data()
    indicator_plots <- list()

    if ("RSI" %in% input$technical_indicators) {
      indicator_plots[[length(indicator_plots) + 1]] <-
        ggplot(data, aes(x = Date, y = RSI)) +
        geom_line(colour = "purple", linewidth = 0.7, na.rm = TRUE) +
        geom_hline(
          yintercept = c(30, 70),
          linetype = "dashed",
          colour = "grey45"
        ) +
        coord_cartesian(ylim = c(0, 100)) +
        labs(
          title = "Relative Strength Index (RSI)",
          x = "Date",
          y = "RSI"
        ) +
        theme_minimal()
    }

    if ("MACD" %in% input$technical_indicators) {
      macd_data <- data.frame(
        Date = data$Date,
        MACD = data$MACD,
        SignalLine = data$MACD_Signal
      )

      indicator_plots[[length(indicator_plots) + 1]] <-
        ggplot(macd_data, aes(x = Date)) +
        geom_line(aes(y = MACD, colour = "MACD"), na.rm = TRUE) +
        geom_line(
          aes(y = SignalLine, colour = "Signal Line"),
          na.rm = TRUE
        ) +
        geom_hline(yintercept = 0, linetype = "dashed") +
        labs(
          title = "Moving Average Convergence Divergence (MACD)",
          x = "Date",
          y = "MACD",
          colour = "Series"
        ) +
        theme_minimal()
    }

    if (length(indicator_plots) > 0) {
      do.call(
        gridExtra::grid.arrange,
        c(indicator_plots, ncol = 1)
      )
    }
  })
}

# Run the Shiny application.
shinyApp(ui = ui, server = server)
