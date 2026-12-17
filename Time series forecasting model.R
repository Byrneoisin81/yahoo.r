ttwo
apple
library(tidyverse)
library(forecast)
library(ggplot2)
#Extracting prices data
apple_data <- apple$prices
ttwo_data <- ttwo$prices
#Converting dates and arranging observations
apple_data <- apple_data %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

ttwo_data <- ttwo_data %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

ttwo_data <- ttwo_data %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

#Plot for apple data#
ggplot(apple_data, aes(x = date, y = adjusted)) +
  geom_line() +
  labs(title = "Apple Adjusted Closing Prices",
       x = "Date",
       y = "Adjusted Price") +
  theme_minimal()

#Plot for ttwo data#
ggplot(ttwo_data, aes(x = date, y = adjusted)) +
  geom_line() +
  labs(title = "Take-Two Adjusted Closing Prices",
       x = "Date",
       y = "Adjusted Price") +
  theme_minimal()

compare_models <- function(data, company) {

  # Extract adjusted closing prices
  prices <- data$adjusted

  # Training and testing data
  n <- length(prices)
  train <- prices[1:(n - 20)]
  test <- prices[(n - 19):n]

  # Fit the models
  naive_model <- naive(train, h = 20)

  drift_model <- rwf(train, h = 20, drift = TRUE)

  arima_model <- auto.arima(train)
  arima_forecast <- forecast(arima_model, h = 20)

  # Calculate forecasting accuracy
  results <- data.frame(
    Model = c("Naive", "Drift", "ARIMA"),
    RMSE = c(
      accuracy(naive_model, test)[2, "RMSE"],
      accuracy(drift_model, test)[2, "RMSE"],
      accuracy(arima_forecast, test)[2, "RMSE"]
    ),
    MAE = c(
      accuracy(naive_model, test)[2, "MAE"],
      accuracy(drift_model, test)[2, "MAE"],
      accuracy(arima_forecast, test)[2, "MAE"]
    )
  )

  print(company)
  print(results)

  return(results)
}

apple_results <- compare_models(apple_data, "Apple")

ttwo_results <- compare_models(ttwo_data, "Take-Two")
#MAE – Mean Absolute Error#
#RMSE – Root Mean Squared Error#

#The Naïve, Drift and ARIMA models were compared using RMSE and MAE to identify the most suitable forecasting model for Apple and Take-Two Interactive. For both companies, the Drift model produced the lowest RMSE and MAE values, indicating that it provided the most accurate forecasts among the three models tested. For Apple, the Drift model achieved an RMSE of 7.81 and an MAE of 6.84. For Take-Two Interactive, it achieved an RMSE of 13.68 and an MAE of 11.95. Therefore, the Drift model was selected as the best-performing model for both companies based on the test data.
