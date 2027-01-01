stdev <- function(data) {
  
  # Calculate the mean of the data
  mean_value <- sum(data) / length(data)
  
  # Calculate the squared differences from the mean
  squared_differences <- (data - mean_value)^2
  
  # Calculate the population variance
  variance <- sum(squared_differences) / length(data)
  
  # Calculate the standard deviation
  standard_deviation <- sqrt(variance)
  
  return(standard_deviation)
}