# BDA400 Assignment 6 - Technical Analysis using R: Visualization Phase
# Student: Parakaram Zala
# This Shiny dashboard downloads historical stock prices from Yahoo Finance,
# lets the user filter dates and frequency, displays chart types, overlays
# technical indicators, and annotates moving-average trading signals.

# Install packages once in the Posit Cloud Console if they are not installed:
# install.packages(c("shiny", "ggplot2", "quantmod", "TTR", "dplyr"))

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(dplyr)

# Download data only when requested by the user.
get_stock_data <- function(symbol, start_date, end_date, time_frame) {
  raw <- tryCatch(
    suppressWarnings(
      quantmod::getSymbols(
        Symbols = toupper(symbol),
        src = "yahoo",
        from = as.Date(start_date),
        to = as.Date(end_date) + 1,
        auto.assign = FALSE
      )
    ),
    error = function(e) {
      stop(paste("Could not download data for", toupper(symbol), "from Yahoo Finance:", e$message))
    }
  )

  if (NROW(raw) == 0) stop("No stock data was returned. Check the symbol and date range.")

  # Convert the downloaded OHLCV object to a regular data frame.
  if (time_frame == "Weekly") {
    raw <- quantmod::to.weekly(raw, indexAt = "lastof", OHLC = TRUE)
  } else if (time_frame == "Monthly") {
    raw <- quantmod::to.monthly(raw, indexAt = "lastof", OHLC = TRUE)
  }

  data.frame(
    Date = as.Date(zoo::index(raw)),
    Open = as.numeric(quantmod::Op(raw)),
    High = as.numeric(quantmod::Hi(raw)),
    Low = as.numeric(quantmod::Lo(raw)),
    Close = as.numeric(quantmod::Cl(raw)),
    Volume = as.numeric(quantmod::Vo(raw))
  ) |>
    dplyr::filter(!is.na(Close)) |>
    dplyr::arrange(Date)
}

add_indicators <- function(data) {
  data$MA20 <- as.numeric(TTR::SMA(data$Close, n = 20))
  data$MA50 <- as.numeric(TTR::SMA(data$Close, n = 50))
  data$RSI <- as.numeric(TTR::RSI(data$Close, n = 14))
  macd_values <- TTR::MACD(data$Close, nFast = 12, nSlow = 26, nSig = 9)
  data$MACD <- as.numeric(macd_values[, 1])
  data$MACD_Signal <- as.numeric(macd_values[, 2])

  # Buy when MA20 crosses above MA50; Sell when it crosses below.
  # All other observations are labelled Hold.
  previous_short <- dplyr::lag(data$MA20)
  previous_long <- dplyr::lag(data$MA50)
  data$Signal <- "Hold"
  buy <- !is.na(data$MA20) & !is.na(data$MA50) &
    !is.na(previous_short) & !is.na(previous_long) &
    data$MA20 > data$MA50 & previous_short <= previous_long
  sell <- !is.na(data$MA20) & !is.na(data$MA50) &
    !is.na(previous_short) & !is.na(previous_long) &
    data$MA20 < data$MA50 & previous_short >= previous_long
  data$Signal[buy] <- "Buy"
  data$Signal[sell] <- "Sell"
  data
}

ui <- fluidPage(
  titlePanel("Stock Portfolio Technical Analysis Dashboard"),
  sidebarLayout(
    sidebarPanel(
      textInput("symbol", "Stock symbol:", value = "AAPL"),
      dateRangeInput(
        "date_range", "Select date range:",
        start = Sys.Date() - 365, end = Sys.Date(),
        min = "2000-01-01", max = Sys.Date()
      ),
      selectInput(
        "time_frame", "Select time frame:",
        choices = c("Daily", "Weekly", "Monthly"), selected = "Daily"
      ),
      selectInput(
        "chart_type", "Select price chart:",
        choices = c("Line", "Area", "Candlestick"), selected = "Candlestick"
      ),
      checkboxGroupInput(
        "technical_indicators", "Show technical indicators:",
        choices = c("Moving Average 20" = "MA20",
                    "Moving Average 50" = "MA50",
                    "RSI (14)" = "RSI",
                    "MACD (12, 26, 9)" = "MACD"),
        selected = c("MA20", "MA50")
      ),
      actionButton("load_data", "Load / Update Stock Data", class = "btn-primary"),
      helpText("Data source: Yahoo Finance via quantmod. Internet access is required.")
    ),
    mainPanel(
      h4(textOutput("stock_heading")),
      verbatimTextOutput("status"),
      plotOutput("stock_chart", height = "430px"),
      conditionalPanel(
        condition = "input.technical_indicators.indexOf('RSI') >= 0",
        h4("Relative Strength Index (RSI)"),
        plotOutput("rsi_chart", height = "220px")
      ),
      conditionalPanel(
        condition = "input.technical_indicators.indexOf('MACD') >= 0",
        h4("Moving Average Convergence Divergence (MACD)"),
        plotOutput("macd_chart", height = "220px")
      ),
      h4("Latest trading signal"),
      tableOutput("latest_signal"),
      h4("Recent stock data and signals"),
      tableOutput("recent_data")
    )
  )
)

server <- function(input, output, session) {
  stock_data <- eventReactive(input$load_data, {
    req(input$symbol, input$date_range)
    validate(
      need(nchar(trimws(input$symbol)) > 0, "Enter a stock symbol."),
      need(input$date_range[1] <= input$date_range[2], "Start date must be before end date.")
    )
    get_stock_data(
      symbol = trimws(input$symbol),
      start_date = input$date_range[1],
      end_date = input$date_range[2],
      time_frame = input$time_frame
    ) |>
      add_indicators()
  }, ignoreInit = FALSE)

  output$stock_heading <- renderText({
    paste(toupper(input$symbol), "-", input$time_frame, "stock analysis")
  })

  output$status <- renderText({
    dat <- stock_data()
    paste("Successfully loaded", nrow(dat), "observations.")
  })

  output$stock_chart <- renderPlot({
    dat <- stock_data()
    validate(need(nrow(dat) > 0, "No data available for this selection."))

    p <- ggplot(dat, aes(x = Date))
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), linewidth = 0.7, colour = "steelblue")
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), alpha = 0.25, fill = "steelblue") +
        geom_line(aes(y = Close), linewidth = 0.5, colour = "steelblue")
    } else {
      # Candlestick bodies and wicks are drawn with ggplot2.
      candle_width <- if (nrow(dat) > 1) {
        as.numeric(stats::median(diff(dat$Date))) * 0.65
      } else 0.6
      p <- p +
        geom_segment(aes(xend = Date, y = Low, yend = High), linewidth = 0.35) +
        geom_rect(
          aes(xmin = Date - candle_width / 2,
              xmax = Date + candle_width / 2,
              ymin = pmin(Open, Close),
              ymax = pmax(Open, Close),
              fill = Close >= Open),
          colour = "grey25", linewidth = 0.2
        ) +
        scale_fill_manual(values = c("TRUE" = "seagreen3", "FALSE" = "tomato"))
    }

    if ("MA20" %in% input$technical_indicators) {
      p <- p + geom_line(aes(y = MA20, colour = "MA 20"), linewidth = 0.7, na.rm = TRUE)
    }
    if ("MA50" %in% input$technical_indicators) {
      p <- p + geom_line(aes(y = MA50, colour = "MA 50"), linewidth = 0.7, na.rm = TRUE)
    }

    # Mark only actual crossover events, not every Hold observation.
    signal_points <- dat |> dplyr::filter(Signal %in% c("Buy", "Sell"))
    if (nrow(signal_points) > 0) {
      p <- p +
        geom_point(data = signal_points,
                   aes(y = Close, shape = Signal, colour = Signal), size = 3) +
        geom_text(data = signal_points,
                  aes(y = Close, label = Signal, colour = Signal),
                  vjust = -1.0, size = 3, show.legend = FALSE)
    }

    p + labs(
      title = paste(toupper(input$symbol), "Historical Prices"),
      x = "Date", y = "Price (USD)", colour = "Overlay",
      fill = "Price direction", shape = "Trading signal"
    ) + theme_minimal() + theme(legend.position = "bottom")
  })

  output$rsi_chart <- renderPlot({
    req("RSI" %in% input$technical_indicators)
    dat <- stock_data()
    ggplot(dat, aes(Date, RSI)) +
      geom_line(colour = "darkorange", linewidth = 0.7, na.rm = TRUE) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed",
                 colour = "grey40") +
      coord_cartesian(ylim = c(0, 100)) +
      labs(title = "RSI (14)", x = "Date", y = "RSI") +
      theme_minimal()
  })

  output$macd_chart <- renderPlot({
    req("MACD" %in% input$technical_indicators)
    dat <- stock_data()
    ggplot(dat, aes(Date)) +
      geom_col(aes(y = MACD - MACD_Signal), fill = "grey65", alpha = 0.8) +
      geom_line(aes(y = MACD, colour = "MACD"), linewidth = 0.7, na.rm = TRUE) +
      geom_line(aes(y = MACD_Signal, colour = "Signal line"),
                linewidth = 0.7, na.rm = TRUE) +
      labs(title = "MACD (12, 26, 9)", x = "Date", y = "Value", colour = "") +
      theme_minimal() + theme(legend.position = "bottom")
  })

  output$latest_signal <- renderTable({
    dat <- stock_data()
    latest <- dat[nrow(dat), ]
    data.frame(
      Symbol = toupper(input$symbol),
      Date = latest$Date,
      Closing_Price = round(latest$Close, 2),
      MA20 = round(latest$MA20, 2),
      MA50 = round(latest$MA50, 2),
      Signal = latest$Signal
    )
  })

  output$latest_signal <- renderTable({
    dat <- stock_data()
    latest <- dat[nrow(dat), ]
    
    data.frame(
      Symbol = toupper(input$symbol),
      Date = format(latest$Date, "%Y-%m-%d"),
      Closing_Price = round(latest$Close, 2),
      MA20 = round(latest$MA20, 2),
      MA50 = round(latest$MA50, 2),
      Signal = latest$Signal
    )
  })
  
  output$recent_data <- renderTable({
    dat <- stock_data()
    
    recent <- tail(
      dat[, c("Date", "Open", "High", "Low",
              "Close", "Volume", "Signal")],
      10
    )
    
    recent$Date <- format(recent$Date, "%Y-%m-%d")
    
    recent |>
      dplyr::mutate(
        dplyr::across(
          where(is.numeric),
          ~ round(.x, 2)
        )
      )
})
}

shinyApp(ui = ui, server = server)
  
  