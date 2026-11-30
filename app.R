# ==============================================================================
# BDA400 - Data Science Tools and Techniques
# Assignment 6: Technical Analysis using R, Visualization Phase
# Author: Firas Al Shaalan
# ==============================================================================

# ------------------------------------------------------------------------------
# SECTION 1: DATA COLLECTION AND SETUP
# Purpose: Load required libraries, define default parameters, and fetch
#          historical stock data from Yahoo Finance with error handling.
# ------------------------------------------------------------------------------

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(dplyr)
library(grid)

default_symbol <- "AAPL"
default_start  <- as.Date("2023-01-01")
default_end    <- as.Date("2023-07-01")

fetch_stock_data <- function(symbol, start_date, end_date) {
  symbol <- toupper(trimws(symbol))
  validate(need(nzchar(symbol), "Please enter a valid stock ticker symbol (e.g., AAPL, MSFT, NVDA)."))
  validate(need(start_date < end_date, "Start date must be earlier than end date."))
  
  tryCatch(
    {
      buffer_start <- as.Date(start_date) - 120
      raw_xts <- getSymbols(
        Symbols     = symbol,
        src         = "yahoo",
        from        = buffer_start,
        to          = as.Date(end_date) + 1,
        auto.assign = FALSE
      )
      
      validate(need(!is.null(raw_xts) && nrow(raw_xts) > 0,
                    paste("No data returned for symbol:", symbol)))
      
      colnames(raw_xts) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")
      na.omit(raw_xts)
    },
    error = function(e) {
      validate(need(FALSE, paste("Error fetching data for", symbol, ":", e$message)))
    }
  )
}

apply_timeframe <- function(xts_obj, time_frame) {
  switch(
    time_frame,
    "Daily"   = xts_obj,
    "Weekly"  = to.weekly(xts_obj, indexAt = "lastof", OHLC = TRUE),
    "Monthly" = to.monthly(xts_obj, indexAt = "lastof", OHLC = TRUE),
    xts_obj
  )
}


# ------------------------------------------------------------------------------
# SECTION 2: USER INTERFACE (SHINY SKELETON & INTERACTIVE WIDGETS)
# Purpose: Define the Shiny layout and controls for stock selection, date range,
#          time frame, chart type, technical indicators, and trading rule settings.
# ------------------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Portfolio Technical Analysis & Trading Signals Dashboard (BDA400)"),
  
  sidebarLayout(
    sidebarPanel(
      h4("1. Stock & Time Settings"),
      textInput(
        inputId     = "stock_symbol",
        label       = "Stock Symbol (Yahoo Finance):",
        value       = default_symbol,
        placeholder = "e.g., AAPL, MSFT, GOOGL"
      ),
      dateRangeInput(
        inputId = "date_range",
        label   = "Select Date Range:",
        start   = default_start,
        end     = default_end
      ),
      selectInput(
        inputId  = "time_frame",
        label    = "Select Time Frame:",
        choices  = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      
      hr(),
      h4("2. Chart Type"),
      selectInput(
        inputId  = "chart_type",
        label    = "Select Chart Type:",
        choices  = c("Line", "Area", "Candlestick"),
        selected = "Line"
      ),
      
      hr(),
      h4("3. Technical Indicators (Toggle On/Off)"),
      checkboxGroupInput(
        inputId  = "technical_indicators",
        label    = "Overlay Indicators:",
        choices  = c("Moving Averages", "RSI", "MACD"),
        selected = c("Moving Averages")
      ),
      
      hr(),
      h4("4. Trading Rule Parameters (MA Crossover)"),
      numericInput(
        inputId = "short_n",
        label   = "Short-Term SMA Window:",
        value   = 20,
        min     = 2,
        max     = 100,
        step    = 1
      ),
      numericInput(
        inputId = "long_n",
        label   = "Long-Term SMA Window:",
        value   = 50,
        min     = 5,
        max     = 200,
        step    = 1
      ),
      checkboxInput(
        inputId = "show_annotations",
        label   = "Show Buy/Sell/Hold Signal Annotations",
        value   = TRUE
      )
    ),
    
    mainPanel(
      plotOutput(outputId = "stock_chart", height = "650px"),
      br(),
      h4("Recent Trading Signals Summary"),
      tableOutput(outputId = "signals_table")
    )
  )
)


# ------------------------------------------------------------------------------
# SECTION 3, 4 & 5: SERVER LOGIC
# - Section 3: Filter & visualize stock data (Line, Area, Candlestick)
# - Section 4: Overlay technical indicators (Moving Averages, RSI, MACD)
# - Section 5: Implement trading rules & annotate signals on the chart
# ------------------------------------------------------------------------------

server <- function(input, output) {
  
  analyzed_data <- reactive({
    req(input$stock_symbol, input$date_range, input$time_frame, input$short_n, input$long_n)
    validate(need(input$short_n < input$long_n,
                  "Short-term moving average window must be smaller than long-term window."))
    
    raw_xts <- fetch_stock_data(input$stock_symbol, input$date_range[1], input$date_range[2])
    tf_xts  <- apply_timeframe(raw_xts, input$time_frame)
    
    close_vec <- as.numeric(Cl(tf_xts))
    open_vec  <- as.numeric(Op(tf_xts))
    high_vec  <- as.numeric(Hi(tf_xts))
    low_vec   <- as.numeric(Lo(tf_xts))
    dates_vec <- as.Date(index(tf_xts))
    
    sma_short <- SMA(close_vec, n = input$short_n)
    sma_long  <- SMA(close_vec, n = input$long_n)
    rsi_14    <- RSI(close_vec, n = 14)
    macd_df   <- MACD(close_vec, nFast = 12, nSlow = 26, nSig = 9, maType = "EMA")
    
    signal_vec <- ifelse(
      is.na(sma_short) | is.na(sma_long),
      "Hold",
      ifelse(
        sma_short > sma_long,
        "Buy",
        ifelse(sma_short < sma_long, "Sell", "Hold")
      )
    )
    
    df <- data.frame(
      Date       = dates_vec,
      Open       = open_vec,
      High       = high_vec,
      Low        = low_vec,
      Close      = close_vec,
      SMA_Short  = sma_short,
      SMA_Long   = sma_long,
      RSI        = rsi_14,
      MACD       = macd_df[, "macd"],
      MACD_Sig   = macd_df[, "signal"],
      Signal     = signal_vec,
      Direction  = ifelse(close_vec >= open_vec, "Up", "Down"),
      stringsAsFactors = FALSE
    )
    
    df %>%
      filter(Date >= as.Date(input$date_range[1]) & Date <= as.Date(input$date_range[2]))
  })
  
  output$stock_chart <- renderPlot({
    df <- analyzed_data()
    validate(need(nrow(df) > 0, "No observations available in the selected date range."))
    
    indicators <- input$technical_indicators %||% character(0)
    show_ma    <- "Moving Averages" %in% indicators
    show_rsi   <- "RSI" %in% indicators
    show_macd  <- "MACD" %in% indicators
    
    p <- ggplot(df, aes(x = Date))
    
    if (input$chart_type == "Line") {
      p <- p +
        geom_line(aes(y = Close, color = "Close Price"), linewidth = 1)
    } else if (input$chart_type == "Area") {
      p <- p +
        geom_area(aes(y = Close), fill = "#4A90E2", alpha = 0.25) +
        geom_line(aes(y = Close, color = "Close Price"), linewidth = 1)
    } else if (input$chart_type == "Candlestick") {
      p <- p +
        geom_segment(aes(x = Date, xend = Date, y = Low, yend = High), color = "gray35") +
        geom_rect(
          aes(
            xmin = Date - 0.3,
            xmax = Date + 0.3,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Direction
          ),
          color = "black",
          alpha = 0.85
        ) +
        scale_fill_manual(values = c("Up" = "#2ECC71", "Down" = "#E74C3C"))
    }
    
    if (show_ma) {
      p <- p +
        geom_line(aes(y = SMA_Short, color = paste0("SMA (", input$short_n, ")")),
                  linewidth = 0.85, na.rm = TRUE) +
        geom_line(aes(y = SMA_Long, color = paste0("SMA (", input$long_n, ")")),
                  linewidth = 0.85, linetype = "dashed", na.rm = TRUE)
    }
    
    if (isTRUE(input$show_annotations)) {
      p <- p +
        geom_point(
          aes(y = Close, shape = Signal),
          size = 2.2,
          color = "#1F4E78",
          na.rm = TRUE
        ) +
        geom_text(
          aes(y = Close, label = Signal),
          vjust = -1.1,
          size = 2.8,
          color = "#1F4E78",
          check_overlap = TRUE,
          na.rm = TRUE
        )
    }
    
    price_plot <- p +
      labs(
        title    = paste0(toupper(input$stock_symbol), " (", input$time_frame, ") - ", input$chart_type, " Chart"),
        subtitle = paste0("Date Range: ", input$date_range[1], " to ", input$date_range[2]),
        x        = if (!show_rsi && !show_macd) "Date" else NULL,
        y        = "Price ($)",
        color    = "Series",
        shape    = "Signal"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "top")
    
    sub_plots <- list()
    
    if (show_rsi) {
      p_rsi <- ggplot(df, aes(x = Date, y = RSI)) +
        geom_hline(yintercept = 70, linetype = "dashed", color = "#E74C3C") +
        geom_hline(yintercept = 30, linetype = "dashed", color = "#27AE60") +
        geom_line(color = "#8E44AD", linewidth = 0.9, na.rm = TRUE) +
        labs(title = "RSI (14)", x = if (!show_macd) "Date" else NULL, y = "RSI") +
        ylim(0, 100) +
        theme_minimal(base_size = 11)
      sub_plots[[length(sub_plots) + 1]] <- p_rsi
    }
    
    if (show_macd) {
      p_macd <- ggplot(df, aes(x = Date)) +
        geom_line(aes(y = MACD, color = "MACD"), linewidth = 0.9, na.rm = TRUE) +
        geom_line(aes(y = MACD_Sig, color = "Signal"), linewidth = 0.9, linetype = "dashed", na.rm = TRUE) +
        scale_color_manual(values = c("MACD" = "#2980B9", "Signal" = "#E67E22")) +
        labs(title = "MACD (12, 26, 9)", x = "Date", y = "Value", color = "") +
        theme_minimal(base_size = 11) +
        theme(legend.position = "top")
      sub_plots[[length(sub_plots) + 1]] <- p_macd
    }
    
    if (length(sub_plots) == 0) {
      print(price_plot)
    } else {
      grid::grid.newpage()
      n_panels <- 1 + length(sub_plots)
      price_height <- if (n_panels == 2) 0.68 else 0.55
      sub_height   <- (1 - price_height) / length(sub_plots)
      
      pushViewport(viewport(layout = grid.layout(nrow = n_panels, ncol = 1,
                                                 heights = unit(c(price_height, rep(sub_height, length(sub_plots))), "npc"))))
      print(price_plot, vp = viewport(layout.pos.row = 1, layout.pos.col = 1))
      for (i in seq_along(sub_plots)) {
        print(sub_plots[[i]], vp = viewport(layout.pos.row = i + 1, layout.pos.col = 1))
      }
    }
  })
  
  output$signals_table <- renderTable({
    df <- analyzed_data()
    df %>%
      tail(10) %>%
      mutate(Date = as.character(Date)) %>%
      select(Date, Close, SMA_Short, SMA_Long, RSI, MACD, Signal)
  }, digits = 2)
}

shinyApp(ui = ui, server = server)
