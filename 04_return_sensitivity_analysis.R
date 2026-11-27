# STEP 1: Load Original Dataset

df <- read.csv(
  "data/data.csv"
)

# Convert Date
df$Date <- as.Date(df$Date, format = "%m/%d/%Y")

# Sort by Date
df <- df[order(df$Date), ]

# Check dataset
dim(df)
head(df)

# Calculate monthly log returns (%)
returns <- 100 * diff(log(df$Average.Exchange.Rate))

# Corresponding dates
dates <- df$Date[-1]

# Number of returns
length(returns)

# Plot original returns
plot(
  dates, returns,
  type = "l",
  col = "red",
  main = "Original Exchange Rate Returns",
  xlab = "Year",
  ylab = "Monthly Returns (%)"
)




# STEP 2: Outlier Treatment

# Check large spike values
data.frame(
  Date = dates,
  Return = returns
)[dates >= as.Date("2022-03-01") &
    dates <= as.Date("2022-05-01"), ]

# Keep original returns unchanged
returns_clean <- returns

# Identify spike months
spike <- dates %in% as.Date(c(
  "2022-03-01",
  "2022-04-01",
  "2022-05-01"
))

# Replace spike values temporarily with NA
returns_clean[spike] <- NA

# Linear interpolation
valid <- which(!is.na(returns_clean))

returns_clean <- approx(
  x = valid,
  y = returns_clean[valid],
  xout = seq_along(returns_clean)
)$y

# Check treated returns
data.frame(
  Date = dates[spike],
  Original = returns[spike],
  Treated = returns_clean[spike]
)




# STEP 3: Comparison Plot

plot(
  dates, returns,
  type = "l",
  col = "red",
  lwd = 2,
  main = "Original vs Outlier-Treated Returns",
  xlab = "Year",
  ylab = "Monthly Returns (%)"
)

lines(
  dates, returns_clean,
  col = "blue",
  lwd = 2
)

legend(
  "topright",
  legend = c("Original", "Outlier-Treated"),
  col = c("red", "blue"),
  lty = 1,
  lwd = 2
)



# STEP 4: Stationarity Tests

library(tseries)

# Original Returns
cat("ORIGINAL RETURNS\n")

adf.test(returns)
pp.test(returns)
kpss.test(returns, null = "Level")


# Outlier-Treated Returns
cat("OUTLIER-TREATED RETURNS\n")

adf.test(returns_clean)
pp.test(returns_clean)
kpss.test(returns_clean, null = "Level")



# STEP 5.1: ACF and PACF

par(mfrow = c(1, 2))

# Original Returns
acf(returns,
    main = "ACF - Returns")

pacf(returns,
     main = "PACF - Returns")

# Outlier-Treated Returns
acf(returns_clean,
    main = "ACF - Treated Returns")

pacf(returns_clean,
     main = "PACF - Treated Returns")

par(mfrow = c(1, 1))






# STEP 5.2: Ljung-Box Test

# Original Returns
cat("ORIGINAL RETURNS\n")

Box.test(returns,
         lag = 12,
         type = "Ljung-Box")


# Outlier-Treated Returns
cat("OUTLIER-TREATED RETURNS\n")

Box.test(returns_clean,
         lag = 12,
         type = "Ljung-Box")







# =====================================
# STEP 6: AR(1) Mean Model
# =====================================

# Original Returns
model_original <- arima(
  returns,
  order = c(1, 0, 0),
  method = "ML"
)

print(model_original)


# Outlier-Treated Returns
model_clean <- arima(
  returns_clean,
  order = c(1, 0, 0),
  method = "ML"
)

print(model_clean)










# Original model residuals
res_original <- residuals(model_original)

# Treated model residuals
res_clean <- residuals(model_clean)



# Original Returns
cat("ORIGINAL MODEL RESIDUALS\n")

Box.test(
  res_original,
  lag = 12,
  type = "Ljung-Box",
  fitdf = 1
)


# Outlier-Treated Returns
cat("TREATED MODEL RESIDUALS\n")

Box.test(
  res_clean,
  lag = 12,
  type = "Ljung-Box",
  fitdf = 1
)



par(mfrow = c(1, 2))

acf(
  res_original,
  main = "ACF - Original Residuals"
)

acf(
  res_clean,
  main = "ACF - Treated Residuals"
)

par(mfrow = c(1, 1))




# STEP 7: ARCH Effect Test

library(FinTS)

# Original Returns
cat("ORIGINAL RETURNS\n")

ArchTest(res_original, lags = 6)
ArchTest(res_original, lags = 12)

# Outlier-Treated Returns
cat("OUTLIER-TREATED RETURNS\n")

ArchTest(res_clean, lags = 6)
ArchTest(res_clean, lags = 12)




# Load library
library(rugarch)

# GARCH(1,1) specification
spec_garch <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)

# Original Returns
fit_original <- ugarchfit(
  spec = spec_garch,
  data = returns,
  solver = "hybrid"
)

# Outlier-Treated Returns
fit_clean <- ugarchfit(
  spec = spec_garch,
  data = returns_clean,
  solver = "hybrid"
)




# Original GARCH coefficients
cat("ORIGINAL GARCH MODEL\n")
print(fit_original@fit$coef)

# Treated GARCH coefficients
cat("OUTLIER-TREATED GARCH MODEL\n")
print(fit_clean@fit$coef)



# Original model persistence
p_original <- sum(
  fit_original@fit$coef[c("alpha1", "beta1")]
)

# Treated model persistence
p_clean <- sum(
  fit_clean@fit$coef[c("alpha1", "beta1")]
)

cat("Original Persistence:", p_original, "\n")
cat("Treated Persistence:", p_clean, "\n")

# Check condition
cat("Original:", p_original < 1, "\n")
cat("Treated:", p_clean < 1, "\n")





# Original model
print(fit_original@fit$matcoef)
print(fit_original@fit$robust.matcoef)

# Treated model
print(fit_clean@fit$matcoef)
print(fit_clean@fit$robust.matcoef)

# Convergence (0 = converged)
fit_original@fit$convergence
fit_clean@fit$convergence

# Numerical reliability
fit_original@fit$condH
fit_clean@fit$condH




# STEP 9: GARCH Residual Diagnostics

library(FinTS)

# Standardized residuals
z_clean <- as.numeric(fit_clean@fit$z)

# 1. Residual autocorrelation
Box.test(
  z_clean,
  lag = 12,
  type = "Ljung-Box",
  fitdf = 1
)

# 2. Squared residual autocorrelation
Box.test(
  z_clean^2,
  lag = 12,
  type = "Ljung-Box"
)

# 3. Remaining ARCH effects (6 lags)
ArchTest(z_clean, lags = 6)

# 4. Remaining ARCH effects (12 lags)
ArchTest(z_clean, lags = 12)












library(rugarch)

# ARCH(1) Model
spec_arch <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1, 0)
  ),
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

# IGARCH(1,1) Model
spec_igarch <- ugarchspec(
  variance.model = list(
    model = "iGARCH",
    garchOrder = c(1, 1)
  ),
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

# Estimate ARCH
fit_arch <- ugarchfit(
  spec_arch,
  data = returns_clean,
  solver = "hybrid"
)

# Estimate IGARCH
fit_igarch <- ugarchfit(
  spec_igarch,
  data = returns_clean,
  solver = "hybrid"
)

# ARCH(1)
cat("ARCH MODEL\n")
print(fit_arch@fit$coef)

# GARCH(1,1)
cat("GARCH MODEL\n")
print(fit_clean@fit$coef)

# IGARCH(1,1)
cat("IGARCH MODEL\n")
print(fit_igarch@fit$coef)




# Model comparison
comparison <- data.frame(
  Model = c("ARCH", "GARCH", "IGARCH"),
  
  AIC = c(
    infocriteria(fit_arch)[1],
    infocriteria(fit_clean)[1],
    infocriteria(fit_igarch)[1]
  ),
  
  BIC = c(
    infocriteria(fit_arch)[2],
    infocriteria(fit_clean)[2],
    infocriteria(fit_igarch)[2]
  )
)

print(comparison)


# Convergence
fit_arch@fit$convergence
fit_clean@fit$convergence
fit_igarch@fit$convergence

# Hessian condition
fit_arch@fit$condH
fit_clean@fit$condH
fit_igarch@fit$condH



# STEP 11: IGARCH Parameter Significance

# Conventional parameter significance
print(fit_igarch@fit$matcoef)

# Robust parameter significance
print(fit_igarch@fit$robust.matcoef)




library(FinTS)

# Standardized residuals
z_igarch <- as.numeric(fit_igarch@fit$z)

# 1. Autocorrelation test
Box.test(
  z_igarch,
  lag = 12,
  type = "Ljung-Box",
  fitdf = 1
)

# 2. Squared residual autocorrelation
Box.test(
  z_igarch^2,
  lag = 12,
  type = "Ljung-Box"
)

# 3. ARCH effect test
ArchTest(z_igarch, lags = 6)

# 4. ARCH effect test - 12 lags
ArchTest(z_igarch, lags = 12)





library(FinTS)

# Standardized residuals
z_igarch <- as.numeric(fit_igarch@fit$z)

# 1. Autocorrelation test
Box.test(
  z_igarch,
  lag = 12,
  type = "Ljung-Box",
  fitdf = 1
)

# 2. Squared residual autocorrelation
Box.test(
  z_igarch^2,
  lag = 12,
  type = "Ljung-Box"
)

# 3. ARCH effect test
ArchTest(z_igarch, lags = 6)

# 4. ARCH effect test - 12 lags
ArchTest(z_igarch, lags = 12)




# STEP 13: Full IGARCH Diagnostics

show(fit_igarch)















# STEP 1: Remove Outliers

# Identify outlier months
outliers <- dates %in% as.Date(c(
  "2022-03-01",
  "2022-04-01",
  "2022-05-01"
))

# Display removed outliers
data.frame(
  Date = dates[outliers],
  Return = returns[outliers]
)

# Remove outliers
returns_removed <- returns[!outliers]

# Corresponding dates
dates_removed <- dates[!outliers]

# Check number of observations
length(returns)
length(returns_removed)

# Check missing values
sum(is.na(returns_removed))




# STEP 2: Plot Outlier-Removed Returns

# Keep original monthly timeline
returns_plot <- returns
returns_plot[outliers] <- NA

par(mfrow = c(2, 1))

# Original Returns
plot(
  dates, returns,
  type = "l",
  col = "red",
  main = "Original Exchange Rate Returns",
  xlab = "Year",
  ylab = "Monthly Returns (%)"
)

# Outlier-Removed Returns
plot(
  dates, returns_plot,
  type = "l",
  col = "blue",
  main = "Outlier-Removed Exchange Rate Returns",
  xlab = "Year",
  ylab = "Monthly Returns (%)"
)

par(mfrow = c(1, 1))





# STEP 3: Stationarity Tests

library(tseries)

# ADF Test
adf.test(returns_removed)

# PP Test
pp.test(returns_removed)

# KPSS Test
kpss.test(returns_removed, null = "Level")




# Before removed outliers
returns_pre <- returns[
  dates <= as.Date("2022-02-01")
]

# After removed outliers
returns_post <- returns[
  dates >= as.Date("2022-06-01")
]

# Number of observations
length(returns_pre)
length(returns_post)







acf(returns_pre,
    main = "ACF for Return")

pacf(returns_pre,
     main = "PACF for Return")

acf(returns_post,
    main = "ACF - After Outliers")

pacf(returns_post,
     main = "PACF - After Outliers")

par(mfrow = c(1, 1))





# Before outliers
cat("BEFORE OUTLIERS\n")

Box.test(
  returns_pre,
  lag = 6,
  type = "Ljung-Box"
)

# After outliers
cat("AFTER OUTLIERS\n")

Box.test(
  returns_post,
  lag = 6,
  type = "Ljung-Box"
)





# Before Outliers
model_pre <- arima(
  returns_pre,
  order = c(1, 0, 0),
  method = "ML"
)

print(model_pre)


# After Outliers
model_post <- arima(
  returns_post,
  order = c(1, 0, 0),
  method = "ML"
)

print(model_post)




# Before Outliers
res_pre <- residuals(model_pre)
res_pre
# After Outliers
res_post <- residuals(model_post)












# Before Outliers
cat("BEFORE OUTLIERS\n")

Box.test(
  res_pre,
  lag = 6,
  type = "Ljung-Box",
  fitdf = 1
)


# After Outliers
cat("AFTER OUTLIERS\n")

Box.test(
  res_post,
  lag = 6,
  type = "Ljung-Box",
  fitdf = 1
)




# STEP 6: ARCH Effect Test

library(FinTS)

# Before Outliers
cat("BEFORE OUTLIERS\n")

ArchTest(res_pre, lags = 6)


# After Outliers
cat("AFTER OUTLIERS\n")

ArchTest(res_post, lags = 6)



# Before Outliers
cat("BEFORE OUTLIERS\n")

Box.test(
  res_pre^2,
  lag = 6,
  type = "Ljung-Box"
)


# After Outliers
cat("AFTER OUTLIERS\n")

Box.test(
  res_post^2,
  lag = 6,
  type = "Ljung-Box"
)



par(mfrow = c(1, 2))

acf(
  res_pre^2,
  main = "ACF - Before Outliers"
)

acf(
  res_post^2,
  main = "ACF - After Outliers"
)

par(mfrow = c(1, 1))









# STEP 7: GARCH Model Estimation

library(rugarch)

# GARCH(1,1) Specification
spec_garch <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1, 1)
  ),
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

# Before Outliers
fit_pre_garch <- ugarchfit(
  spec = spec_garch,
  data = returns_pre,
  solver = "hybrid"
)

# After Outliers
fit_post_garch <- ugarchfit(
  spec = spec_garch,
  data = returns_post,
  solver = "hybrid"
)





# Before Outliers
cat("BEFORE OUTLIERS\n")
print(fit_pre_garch@fit$coef)

# After Outliers
cat("AFTER OUTLIERS\n")
print(fit_post_garch@fit$coef)



# Before Outliers
p_pre <- sum(
  fit_pre_garch@fit$coef[c("alpha1", "beta1")]
)

# After Outliers
p_post <- sum(
  fit_post_garch@fit$coef[c("alpha1", "beta1")]
)

cat("Before Persistence:", p_pre, "\n")
cat("After Persistence:", p_post, "\n")

# Check stationarity condition
p_pre < 1
p_post < 1


# Convergence
fit_pre_garch@fit$convergence
fit_post_garch@fit$convergence

# Hessian condition
fit_pre_garch@fit$condH
fit_post_garch@fit$condH

# Robust parameter significance
fit_pre_garch@fit$robust.matcoef
fit_post_garch@fit$robust.matcoef



library(FinTS)

# Standardized residuals
z_pre <- as.numeric(fit_pre_garch@fit$z)

z_post <- as.numeric(fit_post_garch@fit$z)

# BEFORE OUTLIERS
cat("BEFORE OUTLIERS\n")

Box.test(z_pre, lag = 6,
         type = "Ljung-Box", fitdf = 1)

Box.test(z_pre^2, lag = 6,
         type = "Ljung-Box")

ArchTest(z_pre, lags = 6)


# AFTER OUTLIERS
cat("AFTER OUTLIERS\n")

Box.test(z_post, lag = 6,
         type = "Ljung-Box", fitdf = 1)

Box.test(z_post^2, lag = 6,
         type = "Ljung-Box")

ArchTest(z_post, lags = 6)



# STEP 9: Full Model Diagnostics

# Before Outliers
cat("BEFORE OUTLIERS\n")
show(fit_pre_garch)

# After Outliers
cat("AFTER OUTLIERS\n")
show(fit_post_garch)


# Before-Outliers GARCH full diagnostics
show(fit_pre_garch)







library(rugarch)

# Original Exchange Rate Returns
returns_original <- as.numeric(returns)

# Check observations
length(returns_original)
sum(is.na(returns_original))

# AR(1)-IGARCH(1,1)-Student-t Specification
spec_igarch_original <- ugarchspec(
  
  variance.model = list(
    model = "iGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)

# Fit IGARCH Model
fit_igarch_original <- ugarchfit(
  spec = spec_igarch_original,
  data = returns_original,
  solver = "hybrid"
)

# Display results
show(fit_igarch_original)




# Estimated Parameters
coef(fit_igarch_original)

# IGARCH Persistence
alpha <- coef(fit_igarch_original)["alpha1"]
beta  <- coef(fit_igarch_original)["beta1"]

alpha + beta

# Model Convergence
fit_igarch_original@fit$convergence

# Hessian Condition
fit_igarch_original@fit$condH

# Robust Parameter Significance
fit_igarch_original@fit$robust.matcoef





# Re-estimate the same IGARCH model
# using a different optimizer

fit_igarch_nlminb <- ugarchfit(
  spec = spec_igarch_original,
  data = returns_original,
  solver = "nlminb"
)

# Estimated parameters
coef(fit_igarch_nlminb)

# Convergence
fit_igarch_nlminb@fit$convergence

# Hessian condition
fit_igarch_nlminb@fit$condH

# Log likelihood
likelihood(fit_igarch_nlminb)





library(rugarch)

# AR(1)-IGARCH(1,1)-GED Specification

spec_igarch_ged <- ugarchspec(
  variance.model = list(
    model = "iGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  
  distribution.model = "ged"
)

# Fit model using Original Returns

fit_igarch_ged <- ugarchfit(
  spec = spec_igarch_ged,
  data = returns_original,
  solver = "hybrid"
)

# Estimated parameters
coef(fit_igarch_ged)

# Convergence
fit_igarch_ged@fit$convergence

# Hessian condition
fit_igarch_ged@fit$condH

# Robust p-values
fit_igarch_ged@fit$robust.matcoef




# Student-t model
infocriteria(fit_igarch_original)

# GED model
infocriteria(fit_igarch_ged)


# STEP 5: GED Model Diagnostics

show(fit_igarch_ged)




library(rugarch)

# AR(1)-IGARCH(1,1)-Skewed Student-t

spec_igarch_sstd <- ugarchspec(
  
  variance.model = list(
    model = "iGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  
  distribution.model = "sstd"
)

# Fit with Original Returns

fit_igarch_sstd <- ugarchfit(
  spec = spec_igarch_sstd,
  data = returns_original,
  solver = "hybrid"
)

# Model parameters
coef(fit_igarch_sstd)

# Convergence
fit_igarch_sstd@fit$convergence

# Hessian condition
fit_igarch_sstd@fit$condH

# AIC and BIC
infocriteria(fit_igarch_sstd)

# Full diagnostics
show(fit_igarch_sstd)






# Skewness parameter
skew <- coef(fit_igarch_sstd)["skew"]

# Robust Standard Error
se_skew <- fit_igarch_sstd@fit$robust.matcoef["skew", 2]

# Z statistic (H0: skew = 1)
z <- (skew - 1) / se_skew

# Two-sided p-value
p_value <- 2 * pnorm(-abs(z))

# Results
cat("Skewness:", skew, "\n")
cat("Standard Error:", se_skew, "\n")
cat("Z statistic:", z, "\n")
cat("P-value:", p_value, "\n")



LR <- 2 * (
  likelihood(fit_igarch_sstd) -
    likelihood(fit_igarch_original)
)

p_LR <- pchisq(LR, df = 1, lower.tail = FALSE)

cat("LR Statistic:", LR, "\n")
cat("LR P-value:", p_LR, "\n")




# Fit SSTD using nlminb optimizer

fit_sstd_nlminb <- ugarchfit(
  spec = spec_igarch_sstd,
  data = returns_original,
  solver = "nlminb"
)

# Parameter estimates
coef(fit_sstd_nlminb)

# Convergence
fit_sstd_nlminb@fit$convergence

# Hessian condition
fit_sstd_nlminb@fit$condH

# Log-likelihood
likelihood(fit_sstd_nlminb)



# Volatility from Student-t model
vol_t <- as.numeric(sigma(fit_igarch_original))

# Volatility from Skewed Student-t model
vol_sstd <- as.numeric(sigma(fit_igarch_sstd))

# Create comparison dataset
vol_compare <- data.frame(
  Date = dates,
  IGARCH_t = vol_t,
  IGARCH_sstd = vol_sstd
)

head(vol_compare)




# Descriptive statistics
summary(vol_compare[, c("IGARCH_t", "IGARCH_sstd")])

# Correlation
cor(vol_compare$IGARCH_t,
    vol_compare$IGARCH_sstd)

# Highest volatility dates
vol_compare[which.max(vol_compare$IGARCH_t), ]

vol_compare[which.max(vol_compare$IGARCH_sstd), ]



plot(
  vol_compare$Date,
  vol_compare$IGARCH_t,
  type = "l",
  col = "blue",
  lwd = 2,
  xlab = "Date",
  ylab = "Conditional Volatility (%)",
  main = "Exchange Rate Volatility Comparison"
)

lines(
  vol_compare$Date,
  vol_compare$IGARCH_sstd,
  col = "red",
  lwd = 2
)

legend(
  "topright",
  legend = c("IGARCH-t", "IGARCH-SSTD"),
  col = c("blue", "red"),
  lty = 1,
  lwd = 2
)


# STEP 10: Save Volatility Dataset

volatility_final <- data.frame(
  Date = dates,
  ER_Volatility = as.numeric(sigma(fit_igarch_sstd))
)

# Check dataset
head(volatility_final)
tail(volatility_final)

# Save CSV
write.csv(
  volatility_final,
  "IGARCH_SSTD_Volatility.csv",
  row.names = FALSE
)

getwd()



# AR(1) fit
fit_ar1 <- arima(returns, order = c(1, 0, 0), method = "ML")

# residuals
res_ar1 <- residuals(fit_ar1)

# ACF and PACF of residuals
par(mfrow = c(1,2))
acf(res_ar1, main = "ACF - AR(1) Residuals")
pacf(res_ar1, main = "PACF - AR(1) Residuals")


# Ljung-Box test for AR(1) residuals
Box.test(
  res_original,
  lag = 12,
  type = "Ljung-Box",
  fitdf = 1
)

Box.test(
  res_original,
  type = "Ljung-Box",
  fitdf = 1
)


par(mfrow = c(1, 2),
    mar = c(5, 5, 4, 2),   # bottom, left, top, right margins
    cex.axis = 1.3,        # axis number size
    cex.lab = 1.5,         # axis label size
    cex.main = 1.6)        # title size

acf(returns,
    lag.max = 21,
    main = "ACF - Returns",
    xlab = "Lag",
    ylab = "ACF",
    lwd = 2)

pacf(returns,
     lag.max = 21,
     main = "PACF - Returns",
     xlab = "Lag",
     ylab = "Partial ACF",
     lwd = 2)





# Outliers using IQR rule
Q1 <- quantile(returns, 0.25, na.rm = TRUE)
Q3 <- quantile(returns, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1

lower_out <- Q1 - 1.5 * IQR_val
upper_out <- Q3 + 1.5 * IQR_val

outliers <- returns[returns < lower_out | returns > upper_out]

# Histogram
hist(returns,
     breaks = 15,
     freq = FALSE,
     col = "steelblue",
     border = "white",
     main = "Monthly USD/LKR Log Returns: Distribution",
     xlab = "Monthly log return (%)",
     ylab = "Density",
     cex.main = 1.5,
     cex.lab = 1.4,
     cex.axis = 1.2,
     xlim = c(min(returns) - 1, max(returns) + 1))

# Normal curve
curve(dnorm(x, mean = mean(returns, na.rm = TRUE),
            sd = sd(returns, na.rm = TRUE)),
      col = "darkorange",
      lwd = 3,
      add = TRUE)

# Rug plot to show observations clearly
rug(returns, col = "navy", lwd = 1.2)

# Highlight outliers
abline(v = outliers, col = "red", lty = 2, lwd = 2)

legend("topright",
       legend = c("Observed monthly returns",
                  "Normal curve",
                  "Outliers"),
       col = c("steelblue", "darkorange", "red"),
       lwd = c(10, 3, 2),
       lty = c(1, 1, 2),
       bty = "n",
       cex = 1.1)






plot(date, returns,
     type = "l",
     lwd = 3,
     col = "navy",
     xlab = "Year",
     ylab = "Monthly log return (%)",
     main = "",
     cex.lab = 1.5,
     cex.axis = 1.3,
     xaxt = "n")

# Custom x-axis
axis.Date(1,
          at = seq(as.Date("2015-01-01"), as.Date("2026-01-01"), by = "1 year"),
          format = "%Y",
          cex.axis = 1.2)

# Horizontal zero line
abline(h = 0, col = "gray50", lwd = 1.5)

# Highlight 2022 crisis period
rect(as.Date("2022-03-01"), par("usr")[3],
     as.Date("2022-06-01"), par("usr")[4],
     col = rgb(1, 0.7, 0.7, 0.25), border = NA)

# Mark largest positive and negative returns
max_i <- which.max(returns)
min_i <- which.min(returns)

points(date[max_i], returns[max_i], pch = 19, col = "red", cex = 1.4)
points(date[min_i], returns[min_i], pch = 19, col = "red", cex = 1.4)

text(date[max_i], returns[max_i],
     labels = round(returns[max_i], 2),
     pos = 3, col = "red", cex = 1)

text(date[min_i], returns[min_i],
     labels = round(returns[min_i], 2),
     pos = 1, col = "red", cex = 1)










# Original monthly returns
r <- as.numeric(returns)
r <- r[is.finite(r)]

# Three most extreme observations
extreme <- order(abs(r), decreasing = TRUE)[1:3]

# Save high-quality image
png("Normality_Histogram_Final.png",
    width = 1600, height = 900, res = 170)

par(mar = c(5, 5, 3, 2),
    cex.axis = 1.2,
    cex.lab = 1.3,
    cex.main = 1.35,
    bty = "l")

# Histogram breaks
br <- seq(
  2 * floor(min(r)/2) - 2,
  2 * ceiling(max(r)/2) + 2,
  by = 2
)

h <- hist(r, breaks = br, plot = FALSE)

# Histogram
plot(h,
     freq = FALSE,
     col = "steelblue",
     border = "white",
     main = "Monthly USD/LKR Log Returns",
     xlab = "Monthly Log Return (%)",
     ylab = "Density",
     xaxt = "n",
     ylim = c(0, max(h$density) * 1.2))

axis(1, at = seq(-10, 25, by = 5))

# Normal distribution curve
curve(
  dnorm(x, mean = mean(r), sd = sd(r)),
  add = TRUE,
  col = "darkorange",
  lwd = 3,
  n = 500
)

# Highlight only the three most extreme returns
points(
  r[extreme],
  rep(max(h$density) * 0.025, 3),
  pch = 19,
  col = "red3",
  cex = 1.7
)

# Clean legend
legend(
  "topright",
  legend = c("Normal curve",
             "3 most extreme returns"),
  col = c("darkorange", "red3"),
  lty = c(1, NA),
  pch = c(NA, 19),
  lwd = c(3, NA),
  bty = "n",
  cex = 1
)

dev.off()










library(ggplot2)

# Original monthly log returns
r <- as.numeric(returns)
r <- r[is.finite(r)]

df_plot <- data.frame(Return = r)

# Histogram with adjusted scale
p <- ggplot(df_plot, aes(x = Return)) +
  
  geom_histogram(
    aes(y = after_stat(density)),
    binwidth = 1,
    fill = "steelblue",
    color = "white",
    linewidth = 0.3
  ) +
  
  # Normal distribution curve
  stat_function(
    fun = dnorm,
    args = list(mean = mean(r), sd = sd(r)),
    color = "darkorange",
    linewidth = 1.2
  ) +
  
  # Adjusted axes
  scale_x_continuous(
    breaks = seq(-10, 25, by = 5)
  ) +
  
  scale_y_sqrt() +
  
  labs(
    title = "Monthly USD/LKR Log Returns: Distribution",
    x = "Monthly Log Return (%)",
    y = "Density"
  ) +
  
  theme_classic(base_size = 15) +
  
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold",
      hjust = 0.5
    ),
    axis.title = element_text(size = 15),
    axis.text = element_text(size = 13),
    axis.line = element_line(linewidth = 0.6),
    axis.ticks = element_line(linewidth = 0.6)
  )

print(p)

# Save high-quality plot
ggsave(
  "Normality_Histogram_Final.png",
  plot = p,
  width = 10,
  height = 5.5,
  dpi = 300
)



