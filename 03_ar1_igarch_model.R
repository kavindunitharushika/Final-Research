
library(tseries)
library(FinTS)
library(rugarch)

my_data <-read.csv("data/data.csv")
returns <- diff(log(my_data$Average.Exchange.Rate))*100
returns

head(my_data)

# 1. Stationarity Test (ADF Test) - p-value < 0.05 විය යුතුය
adf.test(returns)

# 2. Stationarity Test (PP Test) - p-value < 0.05 විය යුතුය
pp.test(returns)

# 3. Normality Test (Jarque-Bera Test) - p-value < 0.05 නම් දත්ත Normal නැත
jarque.bera.test(returns)

# 4. Autocorrelation Plots (ACF සහ PACF ප්‍රස්තාර ඇඳීම)
par(mfrow = c(1, 2))
acf(returns, main="ACF of Returns")
pacf(returns, main="PACF of Returns")
par(mfrow = c(1, 1)) # ප්‍රස්තාර තිරය සාමාන්‍ය තත්ත්වයට පත් කිරීම

# 5. Ljung-Box Test (Returns මත) - p-value < 0.05 නම් Autocorrelation පවතී
Box.test(returns, lag = 10, type = "Ljung-Box")




# 1. Mean Equation එක නිර්මාණය කිරීම (උදා: ARMA(1,1))
# සලකන්න: Ljung-Box Test එක (Step 2 හි 5) Significant නැත්නම් order = c(0,0,0) දිය හැක.
mean_model <- arima(returns, order = c(1, 0, 1)) 

# 2. සාමාන්‍ය Residuals වෙන් කර ගැනීම
raw_residuals <- residuals(mean_model)

# 3. Engle's ARCH-LM Test (Raw Residuals මත) - p-value < 0.05 විය යුතුය (ARCH Effect පවතී)
ArchTest(raw_residuals, lags = 6)

# 4. Ljung-Box Test (Squared Raw Residuals මත) - p-value < 0.05 විය යුතුය
Box.test(raw_residuals^2, lag = 10, type = "Ljung-Box")



# 1. Mean Equation එක නිර්මාණය කිරීම (උදා: ARMA(1,1))
# සලකන්න: Ljung-Box Test එක (Step 2 හි 5) Significant නැත්නම් order = c(0,0,0) දිය හැක.
mean_model1 <- arima(returns, order = c(1, 0, 0)) 

# 2. සාමාන්‍ය Residuals වෙන් කර ගැනීම
raw_residuals1 <- residuals(mean_model1)

# 3. Engle's ARCH-LM Test (Raw Residuals මත) - p-value < 0.05 විය යුතුය (ARCH Effect පවතී)
ArchTest(raw_residuals1, lags = 6)

# 4. Ljung-Box Test (Squared Raw Residuals මත) - p-value < 0.05 විය යුතුය
Box.test(raw_residuals1^2, lag = 10, type = "Ljung-Box")



library(FinTS)

# Use the same original returns throughout
returns <- as.numeric(returns)

# Fit candidate mean models
m0 <- arima(returns, order = c(0, 0, 0), method = "ML")
m1 <- arima(returns, order = c(1, 0, 0), method = "ML")
m2 <- arima(returns, order = c(2, 0, 0), method = "ML")
m11 <- arima(returns, order = c(1, 0, 1), method = "ML")

# Step 1: Compare AIC
AIC(m0, m1, m2, m11)

# Step 2: Check model coefficients
print(m1)
print(m11)

# Step 3: Check residual autocorrelation
Box.test(residuals(m1), lag = 10,
         type = "Ljung-Box", fitdf = 1)

Box.test(residuals(m11), lag = 10,
         type = "Ljung-Box", fitdf = 2)

# Step 4: Check ARCH effects
ArchTest(residuals(m1), lags = 6)

ArchTest(residuals(m11), lags = 6)



# 1. Print coefficients to check significance
print(m2)

# 2. Check residual autocorrelation (Note: fitdf = 2 because it has 2 AR parameters)
Box.test(residuals(m2), lag = 10, type = "Ljung-Box", fitdf = 2)

# 3. Check for ARCH effects
ArchTest(residuals(m2), lags = 6)








library(rugarch)

# Specify GARCH(1,1) with your verified AR(2) mean equation
garch_spec <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(2, 0), include.mean = TRUE),
  distribution.model = "std"
)

# Fit the model to your monthly returns
garch_fit <- ugarchfit(spec = garch_spec, data = returns)

# Extract the monthly time-varying volatility values
monthly_garch_vol <- sigma(garch_fit)

# Combine into a data frame and export to Excel
garch_vol_data <- data.frame(Returns = returns, GARCH_Volatility = as.numeric(monthly_garch_vol))
write.csv(garch_vol_data, "srilanka_monthly_garch_volatility.csv", row.names = FALSE)

# Visualizing the extracted GARCH volatility
plot(monthly_garch_vol, type = "l", col = "red", 
     main = "GARCH Conditional Volatility (Monthly Series)", 
     xlab = "Months", ylab = "Conditional Volatility")


garch_fit


monthly_garch_vol

library(rugarch)

# 1. Specify the new GARCH model with an ARMA(1,0) [which is AR(1)] mean equation
# We keep the Student-t ('std') distribution as confirmed by your Jarque-Bera test.
garch_spec_ar1 <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(1, 0), include.mean = TRUE), 
  distribution.model = "std"
)

# 2. Fit the updated model to your returns data
garch_fit_ar1 <- ugarchfit(spec = garch_spec_ar1, data = returns)

# 3. Print the results to check if all parameters (ar1, alpha1, beta1) are now optimal
print(garch_fit_ar1)

# 4. Extract the clean, time-varying monthly volatility values (Sigma series)
srilanka_monthly_vol <- sigma(garch_fit_ar1)

# 5. Export these final volatility values directly to a CSV file for your thesis data tables
vol_output <- data.frame(Returns = returns, Final_GARCH_Volatility = as.numeric(srilanka_monthly_vol))
write.csv(vol_output, "srilanka_final_monthly_volatility.csv", row.names = FALSE)

# 6. Plot the finalized time-varying volatility curve
plot(srilanka_monthly_vol, type = "l", col = "darkgreen", 
     main = "Finalized GARCH Volatility Series for Sri Lanka", 
     xlab = "Months", ylab = "Conditional Volatility (Sigma)")


srilanka_monthly_vol



















