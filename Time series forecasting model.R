library(tidyverse)
library(forecast)
library(ggplot2)



apple_data <- apple$prices
ttwo_data <- ttwo$prices

apple_data <- apple_data %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

ttwo_data <- ttwo_data %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

ggplot(apple_data, aes(x = date, y = adjusted)) +
  geom_line() +
  labs(
    title = "Apple Adjusted Closing Prices",
    x = "Date",
    y = "Adjusted Price"
  ) +
  theme_minimal()

ggplot(ttwo_data, aes(x = date, y = adjusted)) +
  geom_line() +
  labs(
    title = "Take-Two Adjusted Closing Prices",
    x = "Date",
    y = "Adjusted Price"
  ) +
  theme_minimal()

apple_prices <- as.numeric(apple_data$adjusted)

apple_prices <- na.omit(apple_prices)

n_apple <- length(apple_prices)

apple_train <- head(apple_prices, n_apple - 20)

apple_test <- tail(apple_prices, 20)

# Naive model
apple_naive <- naive(apple_train, h = 20)


# Drift model
apple_drift <- rwf(apple_train, h = 20, drift = TRUE)


# ARIMA model
apple_arima <- auto.arima(apple_train)

apple_arima_forecast <- forecast(apple_arima, h = 20)

apple_results <- data.frame(

  Model = c("Naive", "Drift", "ARIMA"),

  RMSE = c(
    sqrt(mean((apple_test - apple_naive$mean)^2)),
    sqrt(mean((apple_test - apple_drift$mean)^2)),
    sqrt(mean((apple_test - apple_arima_forecast$mean)^2))
  ),

  MAE = c(
    mean(abs(apple_test - apple_naive$mean)),
    mean(abs(apple_test - apple_drift$mean)),
    mean(abs(apple_test - apple_arima_forecast$mean))
  )
)

cat("\nAPPLE FORECASTING RESULTS\n")

print(apple_results)
##Ttwo##

ttwo_prices <- as.numeric(ttwo_data$adjusted)

ttwo_prices <- na.omit(ttwo_prices)

n_ttwo <- length(ttwo_prices)

ttwo_train <- head(ttwo_prices, n_ttwo - 20)

ttwo_test <- tail(ttwo_prices, 20)


# Naive model
ttwo_naive <- naive(ttwo_train, h = 20)


# Drift model
ttwo_drift <- rwf(ttwo_train, h = 20, drift = TRUE)


# ARIMA model
ttwo_arima <- auto.arima(ttwo_train)

ttwo_arima_forecast <- forecast(ttwo_arima, h = 20)

ttwo_results <- data.frame(

  Model = c("Naive", "Drift", "ARIMA"),

  RMSE = c(
    sqrt(mean((ttwo_test - ttwo_naive$mean)^2)),
    sqrt(mean((ttwo_test - ttwo_drift$mean)^2)),
    sqrt(mean((ttwo_test - ttwo_arima_forecast$mean)^2))
  ),

  MAE = c(
    mean(abs(ttwo_test - ttwo_naive$mean)),
    mean(abs(ttwo_test - ttwo_drift$mean)),
    mean(abs(ttwo_test - ttwo_arima_forecast$mean))
  )
)

cat("\nTAKE-TWO FORECASTING RESULTS\n")

print(ttwo_results)

# ==========================================
# 10. IDENTIFY THE PREFERRED MODELS
# ==========================================

cat("\nPREFERRED MODEL FOR APPLE\n")

print(apple_results[which.min(apple_results$RMSE), ])


cat("\nPREFERRED MODEL FOR TAKE-TWO\n")

print(ttwo_results[which.min(ttwo_results$RMSE), ])
