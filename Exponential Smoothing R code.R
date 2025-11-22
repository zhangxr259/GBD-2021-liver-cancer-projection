####Exponential Smoothing
#Overall ASIR

data <- read.xlsx("D:\\GBD 1\\GBD\\Forecast_GBD_Overall\\GBD-liver cancer-Overall-ASIR.xlsx")
data <- data[order(data$year), ]

library(forecast)
model_holt <- holt(data$ASIR, h = 29)
plot(model_holt)
accuracy(model_holt)

write.csv(model_holt,file="D:\\GBD 1\\GBD\\Forecast_GBD_Overall\\GBD-liver cancer-Overall-ASIR_ES.csv")


#Overall ASMR
data <- read.xlsx("D:\\GBD 1\\GBD\\Forecast_GBD_Overall\\GBD-liver cancer-Overall-ASMR.xlsx")
data <- data[order(data$year), ]

library(forecast)
model_holt <- holt(data$ASMR, h = 29)
plot(model_holt)
accuracy(model_holt)

write.csv(model_holt,file="D:\\GBD 1\\GBD\\Forecast_GBD_Overall\\GBD-liver cancer-Overall-ASMR_ES.csv")