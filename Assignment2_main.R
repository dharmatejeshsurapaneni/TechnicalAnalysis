library(quantmod)

portfolio_data <- load_stock_data()

names(portfolio_data)
length(portfolio_data)

stock_statistics <- lapply(
  portfolio_data,
  calculate_statistics
)

if (length(stock_statistics) > 0) {
  statistics_df <- do.call(
    rbind,
    stock_statistics
  )
  
  statistics_df$Symbol <- rownames(statistics_df)
  
  statistics_df <- statistics_df[
    , c("Symbol",
        "Mean",
        "Median",
        "Mode",
        "Standard_Deviation",
        "Moving_Average")
  ]
  
  rownames(statistics_df) <- NULL
  
  print(statistics_df)
  
  View(statistics_df)
  
} else {
  
  message("No stock data available for statistics.")
  
}


for (symbol in names(portfolio_data)) {
  
  display_stock_data(
    portfolio_data[[symbol]],
    symbol
  )
  
}



