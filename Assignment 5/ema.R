ema <- function(data, period) {
  
  # Calculate the smoothing multiplier
  multiplier <- 2 / (period + 1)
  
  # Initialize a vector to store EMA values
  ema_values <- numeric(length(data))
  
  # Set the first EMA value equal to the first data value
  ema_values[1] <- data[1]
  
  # Calculate the remaining EMA values
  for (i in 2:length(data)) {
    ema_values[i] <- (data[i] * multiplier) +
      (ema_values[i - 1] * (1 - multiplier))
  }
  
  return(ema_values)
}