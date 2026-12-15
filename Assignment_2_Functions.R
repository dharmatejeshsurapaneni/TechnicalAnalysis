library(quantmod)

load_stock_data <- function() {
  
  symbols <- scan(
    "C:/Users/dharm/Downloads/Assignment 2/portfolio.txt",
    what = "character",
    quiet = TRUE
  )
  
  stock_data <- list()
  
  for (symbol in symbols) {
    
    tryCatch({
      
      data <- getSymbols(
        symbol,
        src = "yahoo",
        auto.assign = FALSE
      )
      
      stock_df <- data.frame(
        Date = as.Date(index(data)),
        coredata(data)
      )
      
      assign(symbol, stock_df, envir = .GlobalEnv)
      
      stock_data[[symbol]] <- stock_df
      
      message("Successfully loaded: ", symbol)
      
    }, error = function(e) {
      
      message("Error loading ", symbol, ": ",
              conditionMessage(e))
      
    })
  }
  
  return(stock_data)
}

calculate_statistics <- function(stock_df) {
  
  close_col <- grep("\\.Close$", names(stock_df), value = TRUE)
  
  if (length(close_col) != 1) {
    stop("A closing price column was not found.")
  }
  
  prices <- as.numeric(stock_df[[close_col]])
  
  prices <- prices[!is.na(prices)]
  
  if (length(prices) == 0) {
    stop("No valid closing prices available.")
  }
  
  mean_price <- mean(prices)
  
  median_price <- median(prices)
  
  calculate_mode <- function(x) {
    unique_values <- unique(x)
    frequencies <- tabulate(match(x, unique_values))
    unique_values[which.max(frequencies)]
  }
  
  mode_price <- calculate_mode(prices)
  
  sd_price <- sd(prices)
  
  moving_average <- stats::filter(
    prices,
    rep(1/20, 20),
    sides = 1
  )
  
  latest_ma <- tail(na.omit(moving_average), 1)
  
  statistics <- data.frame(
    Mean = mean_price,
    Median = median_price,
    Mode = mode_price,
    Standard_Deviation = sd_price,
    Moving_Average = if (length(latest_ma) > 0)
      as.numeric(latest_ma) else NA_real_
  )
  
  return(statistics)
}

display_stock_data <- function(stock_df, symbol) {
  
  # Identify closing price and volume columns
  close_col <- grep("\\.Close$", names(stock_df), value = TRUE)
  volume_col <- grep("\\.Volume$", names(stock_df), value = TRUE)
  
  if (length(close_col) != 1 || length(volume_col) != 1) {
    stop("Required stock price or volume columns are missing.")
  }
  
  # Display stock information
  cat("\nStock Symbol:", symbol, "\n")
  cat("Total Records:", nrow(stock_df), "\n")
  
  # Display first 10 rows
  print(head(stock_df, 10))
  
  # Display closing price line chart
  plot(
    stock_df$Date,
    stock_df[[close_col]],
    type = "l",
    col = "blue",
    main = paste(symbol, "Closing Stock Price"),
    xlab = "Date",
    ylab = "Closing Price (USD)"
  )
  
  # Display trading volume chart
  plot(
    stock_df$Date,
    stock_df[[volume_col]],
    type = "h",
    col = "darkgreen",
    main = paste(symbol, "Trading Volume"),
    xlab = "Date",
    ylab = "Volume"
  )
  
  # Calculate 20-day moving average
  ma20 <- stats::filter(
    stock_df[[close_col]],
    rep(1/20, 20),
    sides = 1
  )
  
  # Display closing price with moving average
  plot(
    stock_df$Date,
    stock_df[[close_col]],
    type = "l",
    col = "blue",
    main = paste(symbol, "20-Day Moving Average"),
    xlab = "Date",
    ylab = "Stock Price (USD)"
  )
  
  lines(
    stock_df$Date,
    ma20,
    col = "red",
    lwd = 2
  )
  
  legend(
    "topleft",
    legend = c("Closing Price", "20-Day Moving Average"),
    col = c("blue", "red"),
    lty = 1
  )
  
  # Convert data frame to xts for candlestick chart
  stock_xts <- xts::xts(
    stock_df[, -1],
    order.by = stock_df$Date
  )
  
  # Display candlestick chart
  chartSeries(
    stock_xts,
    type = "candlesticks",
    name = paste(symbol, "Candlestick Chart"),
    subset = "last 3 months",
    theme = chartTheme("white")
  )
}

