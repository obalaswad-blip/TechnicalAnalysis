# BDA400 Assignment 6
# Technical Analysis Using R - Visualization Phase
# Student: Obada Alaswad

# Load required libraries
library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

# Define the user interface
ui <- fluidPage(
  
  titlePanel("Stock Portfolio Technical Analysis Dashboard"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        "stock",
        "Select Stock:",
        choices = c(
          "Royal Bank of Canada" = "RY.TO",
          "Shopify" = "SHOP.TO",
          "TD Bank" = "TD.TO"
        )
      ),
      
      dateRangeInput(
        "date_range",
        "Select Date Range:",
        start = Sys.Date() - 365,
        end = Sys.Date()
      ),
      
      selectInput(
        "time_frame",
        "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly")
      ),
      
      checkboxGroupInput(
        "technical_indicators",
        "Select Technical Indicators:",
        choices = c(
          "Moving Averages" = "MA",
          "RSI" = "RSI",
          "MACD" = "MACD"
        ),
        selected = "MA"
      )
      
    ),
    
    mainPanel(
      h3("Historical Stock Price"),
      plotOutput("stock_chart")
    )
  )
)

# Define server
server <- function(input, output, session) {
  
  stock_data <- reactive({
    
    getSymbols(
      input$stock,
      src = "yahoo",
      from = input$date_range[1],
      to = input$date_range[2] + 1,
      auto.assign = FALSE
    )
    
  })
  
  output$stock_chart <- renderPlot({
    
    data <- stock_data()
    
    # Convert stock data based on selected time frame
    if (input$time_frame == "Weekly") {
      data <- xts::to.period(
        data,
        period = "weeks",
        OHLC = TRUE
      )
    }
    
    if (input$time_frame == "Monthly") {
      data <- to.monthly(data, indexAt = "lastof", drop.time = TRUE)
    }
    # Trading strategy: 20-period and 50-period SMA crossover
    # Ensure enough observations for technical analysis
    if (NROW(data) < 51) {
      
      plot.new()
      
      text(
        0.5, 0.55,
        "Insufficient historical data",
        cex = 1.3,
        col = "darkred"
      )
      
      text(
        0.5, 0.45,
        "Please select at least 51 periods.",
        cex = 1
      )
      
      return(invisible(NULL))
    }

    
    # Calculate moving averages
    closing_prices <- as.numeric(Cl(data))
    
    short_ma <- as.numeric(TTR::SMA(closing_prices, n = 20))
    long_ma <- as.numeric(TTR::SMA(closing_prices, n = 50))
    
    # Initialize signals
    signals <- rep("Hold", length(closing_prices))
    
    # Identify crossovers
    for (i in 2:length(closing_prices)) {
      
      if (!anyNA(c(
        short_ma[i], long_ma[i],
        short_ma[i - 1], long_ma[i - 1]
      ))) {
        
        # Buy when SMA 20 crosses above SMA 50
        if (short_ma[i] > long_ma[i] &&
            short_ma[i - 1] <= long_ma[i - 1]) {
          
          signals[i] <- "Buy"
          
        }
        
        # Sell when SMA 20 crosses below SMA 50
        if (short_ma[i] < long_ma[i] &&
            short_ma[i - 1] >= long_ma[i - 1]) {
          
          signals[i] <- "Sell"
          
        }
      }
    }
    
    # Create a table of trading signals
    signal_data <- data.frame(
      Date = as.Date(index(data)),
      Close = closing_prices,
      SMA20 = short_ma,
      SMA50 = long_ma,
      Signal = signals
    )
    # Display historical stock price
    chartSeries(
      data,
      name = input$stock,
      theme = chartTheme("white"),
      type = "line"
    )
    
    # Moving Averages: SMA 20 and SMA 50
    if ("MA" %in% input$technical_indicators) {
      
      plot(addSMA(n = 20, col = "blue"))
      plot(addSMA(n = 50, col = "red"))
      
    }
    
    # Relative Strength Index (RSI)
    if ("RSI" %in% input$technical_indicators) {
      
      plot(addRSI(n = 14))
    }
    
    # Moving Average Convergence Divergence (MACD)
    if ("MACD" %in% input$technical_indicators) {
      plot(addMACD(
        fast = 12,
        slow = 26,
        signal = 9
      ))
    }
    # Display Buy and Sell signals on the stock chart
    
    # Identify crossover positions
    buy_points <- ifelse(
      signals == "Buy",
      closing_prices * 0.97,
      NA_real_
    )
    
    sell_points <- ifelse(
      signals == "Sell",
      closing_prices * 1.03,
      NA_real_
    )
    
    # Add green triangles for Buy signals
    if (any(signals == "Buy")) {
      
      buy_series <- xts::xts(
        buy_points,
        order.by = zoo::index(data)
      )
      
      plot(addTA(
        buy_series,
        on = 1,
        type = "p",
        pch = 24,
        col = "darkgreen",
        bg = "green",
        cex = 1.5
      ))
    }
    
    # Add red triangles for Sell signals
    if (any(signals == "Sell")) {
      
      sell_series <- xts::xts(
        sell_points,
        order.by = zoo::index(data)
      )
      
      plot(addTA(
        sell_series,
        on = 1,
        type = "p",
        pch = 25,
        col = "darkred",
        bg = "red",
        cex = 1.5
      ))
    }
  })
  
}

# Launch the Shiny application
shinyApp(ui = ui, server = server)

# Launch the Shiny application
shinyApp(ui = ui, server = server)