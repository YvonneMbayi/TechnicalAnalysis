library(quantmod)

load_stock_data <- function(file = "portfolio.txt") {
  
  # Read stock symbols from the portfolio file
  symbols <- readLines(file)
  
  # Create an empty list to store stock data
  stock_data <- list()
  
  # Download data for each stock symbol
  for (symbol in symbols) {
    stock_data[[symbol]] <- as.data.frame(
      getSymbols(symbol, src = "yahoo", auto.assign = FALSE)
    )
  }
  
  return(stock_data)
}
calculate_statistics <- function(stock_data, n = 20) {
  
  statistics <- data.frame()
  
  for (symbol in names(stock_data)) {
    
    stock <- stock_data[[symbol]]
    
    # Use adjusted closing prices when available
    price_column <- grep("\\.Adjusted$", names(stock), value = TRUE)
    
    # Otherwise, use closing prices
    if (length(price_column) == 0) {
      price_column <- grep("\\.Close$", names(stock), value = TRUE)
    }
    
    prices <- stock[[price_column[1]]]
    prices <- prices[!is.na(prices)]
    
    # Calculate the mode
    unique_prices <- unique(prices)
    mode_price <- unique_prices[
      which.max(tabulate(match(prices, unique_prices)))
    ]
    
    # Calculate the 20-day moving average
    moving_average <- stats::filter(
      prices, rep(1 / n, n), sides = 1
    )
    
    statistics <- rbind(
      statistics,
      data.frame(
        Stock = symbol,
        Mean = mean(prices),
        Mode = mode_price,
        Median = median(prices),
        Standard_Deviation = sd(prices),
        Moving_Average = as.numeric(tail(na.omit(moving_average), 1))
      )
   )
  }
  
  return(statistics)
}
