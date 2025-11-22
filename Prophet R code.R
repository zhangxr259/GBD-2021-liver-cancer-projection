####Prophet
install.packages("dplyr")
install.packages("openxlsx")
install.packages("tidymodels")
install.packages("modeltime")
install.packages("timetk")
install.packages("lubridate")
install.packages("prophet")
install.packages("forecast")
install.packages("lmtest")
install.packages("modeltime")

library(dplyr)
library(openxlsx)
library(forecast)
library(tidymodels)
library(modeltime)
library(timetk)
library(lubridate)
library(prophet)
library(forecast)
library(lmtest)
library(modeltime)


####ASIR
#Read file
data <- read.xlsx("C:\\Winnie\\GBD\\Forecast_GBD\\GBD-liver cancer-Overall-ASIR.xlsx")

data$ds <- as.Date(paste(data$year, "-01-01", sep = ""))

selected_columns <- c("year", "ASIR", "group", "ds")
data <- data[selected_columns]

data <- data %>% arrange(group, year, ds)

groups <- unique(data$group)

predictions_forecast <- data.frame()

for (group_value in groups) {
  subset_data <- data %>%
    filter(group == group_value & ds >= as.Date("1990-01-01") & ds <= as.Date("2021-01-01"))
  
  subset_data$ASIR <- as.numeric(subset_data$ASIR)
 
  model <- prophet(
    weekly.seasonality = FALSE,  # 禁用周季节性
    daily.seasonality = FALSE,   # 禁用日季节性
    interval.width = 0.95
  )
  
  colnames(subset_data)[colnames(subset_data) == "ASIR"] <- "y"
  
  model <- fit.prophet(model, subset_data)
  
  future <- data.frame(
    ds = seq(as.Date("2022-01-01"), as.Date("2050-12-31"), by = "years")
  )
  
  now <- data.frame(
    ds = seq(as.Date("1990-01-01"), as.Date("2021-12-31"), by = "years")
  )
  
  forecast <- predict(model, future)
  forecast2 <- predict(model, now)

  forecast_subset <- forecast %>% select(ds, yhat, yhat_lower, yhat_upper)
  forecast_subset2 <- forecast2 %>% select(ds, yhat, yhat_lower, yhat_upper)
 
  forecast_subset$group <- group_value
  
  # Calculate RE（Root Mean Squared Error）
  actual_values_2006_2019 <- subset_data %>%
    select(y)
  
  # Calculate residuals
  residuals <- forecast_subset2$yhat - actual_values_2006_2019$y
  
  squared_errors <- residuals^2
  
  mean_squared_error <- sum(squared_errors) / nrow(actual_values_2006_2019)
  
  re <- sqrt(mean_squared_error)
  
  # Add RMSE
  forecast_subset$RMSE <- re
  
  # Add forecast
  predictions_forecast <- bind_rows(predictions_forecast, forecast_subset)
}    

# Forecast output
print(predictions_forecast)
plot(model,forecast)


write.xlsx(predictions_forecast, file = "C:\\Winnie\\GBD\\Forecast_GBD\\GBD-liver cancer-Overall-ASIR-forecast.xlsx", rowNames = FALSE)


####ASMR
#Read file
data <- read.xlsx("C:\\Winnie\\GBD\\Forecast_GBD\\GBD-liver cancer-Overall-ASMR.xlsx")

data$ds <- as.Date(paste(data$year, "-01-01", sep = ""))

selected_columns <- c("year", "ASIR", "group", "ds")
data <- data[selected_columns]

data <- data %>% arrange(group, year, ds)

groups <- unique(data$group)

predictions_forecast <- data.frame()

for (group_value in groups) {
  subset_data <- data %>%
    filter(group == group_value & ds >= as.Date("1990-01-01") & ds <= as.Date("2021-01-01"))
  
  subset_data$ASIR <- as.numeric(subset_data$ASIR)
  
  model <- prophet(
    weekly.seasonality = FALSE,  # 禁用周季节性
    daily.seasonality = FALSE,   # 禁用日季节性
    interval.width = 0.95
  )
  
  colnames(subset_data)[colnames(subset_data) == "ASIR"] <- "y"
  
  model <- fit.prophet(model, subset_data)
  
  future <- data.frame(
    ds = seq(as.Date("2022-01-01"), as.Date("2050-12-31"), by = "years")
  )
  
  now <- data.frame(
    ds = seq(as.Date("1990-01-01"), as.Date("2021-12-31"), by = "years")
  )
  
  forecast <- predict(model, future)
  forecast2 <- predict(model, now)
  
  forecast_subset <- forecast %>% select(ds, yhat, yhat_lower, yhat_upper)
  forecast_subset2 <- forecast2 %>% select(ds, yhat, yhat_lower, yhat_upper)
  
  forecast_subset$group <- group_value
  
  # Calculate RE（Root Mean Squared Error）
  actual_values_2006_2019 <- subset_data %>%
    select(y)
  
  # Calculate residuals
  residuals <- forecast_subset2$yhat - actual_values_2006_2019$y
  
  squared_errors <- residuals^2
  
  mean_squared_error <- sum(squared_errors) / nrow(actual_values_2006_2019)
  
  re <- sqrt(mean_squared_error)
  
  # Add RMSE
  forecast_subset$RMSE <- re
  
  # Add forecast
  predictions_forecast <- bind_rows(predictions_forecast, forecast_subset)
}    

# Forecast output
print(predictions_forecast)
plot(model,forecast)

write.xlsx(predictions_forecast, file = "C:\\Winnie\\GBD\\Forecast_GBD\\GBD-liver cancer-Overall-ASMR-forecast.xlsx", rowNames = FALSE)