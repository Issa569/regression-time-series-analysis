data("co2")
head(co2)
install.packages("fpp2")
library(fpp2)


data(co2)
autoplot(co2) +
  ggtitle("Monthly Atmospheric CO₂ Concentration") +
  ylab("ppm") + xlab("Year")

str(co2)
summary(co2)

library(ggplot2)
library(forecast)
library(tseries)

autoplot(co2) +
  scale_x_continuous(breaks = seq(1960, 1997, by = 1)) +
  ggtitle("Monthly Atmospheric CO₂ Concentration") +
  ylab("ppm") + xlab("Year")


co2_decomp <- decompose(co2)
plot(co2_decomp)

adf.test(co2)

diff_co2 <- diff(log(co2))  # Log transformation + differencing
autoplot(diff_co2)  # Plot the differenced log data
adf.test(diff_co2)  # ADF test for stationarity

# STEP 5: Check ACF and PACF plots
acf(diff_co2, main = "ACF of Log-Differenced Series")
pacf(diff_co2, main = "PACF of Log-Differenced Series")

train <- window(co2, end = c(1990, 12))
test  <- window(co2, start = c(1991, 1))

fit_arima <- auto.arima(train)
summary(fit_arima)

# Forecast h steps ahead
forecast_values <- forecast(arima_train_model, h = length(test))

# Evaluate accuracy
accuracy(forecast_values, test)
