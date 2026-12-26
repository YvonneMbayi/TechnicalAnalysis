# Load the functions created in the first script
source("load_stock_data.R")

# Load stock data
stock_data <- load_stock_data()

# Calculate stock statistics
statistics <- calculate_statistics(stock_data)

# Function to display stock data and charts
display_stock_data <- function(stock_data) {
  
  for (symbol in names(stock_data)) {
    
    stock <- stock_data[[symbol]]
    
    cat("\nStock:", symbol, "\n")
    
    # Display the first six rows
    print(head(stock))
    
    # Select adjusted closing price or closing price
    price_column <- grep("\\.Adjusted$", names(stock), value = TRUE)
    
    if (length(price_column) == 0) {
      price_column <- grep("\\.Close$", names(stock), value = TRUE)
    }
    
    # Display stock price chart
    plot(
      as.Date(rownames(stock)),
      stock[[price_column[1]]],
      type = "l",
      main = paste(symbol, "Stock Price"),
      xlab = "Date",
      ylab = "Price (USD)"
    )
  }
}

# Function to display calculated statistics
display_statistics <- function(statistics) {
  print(statistics)
}

# Display stock data and statistics
display_stock_data(stock_data)
display_statistics(statistics)
