
rt<- read.csv("data/Sectoral_S01B_Date_Numeric_Logged.csv")

# Calculate monthly log returns
rt$Log_Return <- c(NA, 100 * diff(log(rt$Average.Exchange.Rate)))

# View results
head(rt)

# Remove first NA for GARCH modelling
returns <- na.omit(rt$Log_Return)

# Summary statistics
summary(returns)

# Plot log returns
plot(returns, type = "l",
     main = "Exchange Rate Log Returns",
     xlab = "Month",
     ylab = "Log Return (%)",
     col = "blue")




library(tseries)
# 1. ADF Test
adf_result <- adf.test(returns)
print(adf_result)

if (adf_result$p.value < 0.05) {
  cat("ADF Conclusion: Series is stationary\n")
} else {
  cat("ADF Conclusion: Cannot reject unit root\n")
}


# 2. Phillips-Perron Test
pp_result <- pp.test(returns)
print(pp_result)

if (pp_result$p.value < 0.05) {
  cat("PP Conclusion: Series is stationary\n")
} else {
  cat("PP Conclusion: Cannot reject unit root\n")
}


# 3. KPSS Test
kpss_result <- kpss.test(returns, null = "Level")

print(kpss_result)

if (kpss_result$p.value > 0.05) {
  cat("KPSS Conclusion: Consistent with stationarity\n")
} else {
  cat("KPSS Conclusion: Evidence of non-stationarity\n")
}





# Jarque-Bera Normality Test
jb_result <- jarque.bera.test(returns)

print(jb_result)

if (jb_result$p.value < 0.05) {
  cat("Conclusion: Returns are not normally distributed\n")
} else {
  cat("Conclusion: Cannot reject normality\n")
}



library(FinTS)

# Original Exchange Rate Returns
returns_original <- as.numeric(returns)

# Check observations
length(returns_original)

# ARCH-LM Test - Lag 3
ArchTest(returns_original, lags = 3, demean = TRUE)

# ARCH-LM Test - Lag 6
ArchTest(returns_original, lags = 6, demean = TRUE)

# ARCH-LM Test - Lag 12
ArchTest(returns_original, lags = 12, demean = TRUE)


# Fit AR(1) mean model
mean_model <- arima(returns, order = c(1, 0, 0))

# Extract residuals
mean_resid <- as.numeric(residuals(mean_model))

# ARCH LM Test
arch_result <- ArchTest(mean_resid, lags = 12)

print(arch_result)

if (arch_result$p.value < 0.05) {
  cat("Conclusion: No Significant ARCH effects detected\n")
} else {
  cat("Conclusion: significant ARCH effects detected\n")
}


arch_result <- ArchTest(mean_resid,lags = 4)

print(arch_result)




# Ljung-Box Test on Log Returns
lb_result <- Box.test(
  returns,
  lag = 12,
  type = "Ljung-Box"
)

print(lb_result)

if (lb_result$p.value < 0.05) {
  cat("Conclusion: Significant autocorrelation exists\n")
} else {
  cat("Conclusion: No significant autocorrelation detected\n")
}


# Ljung-Box Test on AR(1) Residuals
lb_res_result <- Box.test(
  mean_resid,
  lag = 12,
  type = "Ljung-Box",
  fitdf = 1
)

print(lb_res_result)

if (lb_res_result$p.value < 0.05) {
  cat("Conclusion: Residual autocorrelation exists\n")
} else {
  cat("Conclusion: No significant residual autocorrelation detected\n")
}




library(rugarch)

# Exchange Rate Log Returns
returns <- as.numeric(na.omit(rt$Log_Return))

# Check data
length(returns)
summary(returns)



# Specify AR(1)-GARCH(1,1) with GED

spec <- ugarchspec(
  
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  
  distribution.model = "norm"
)



# Fit GARCH Model
fit <- ugarchfit(
  spec = spec,
  data = returns,
  solver = "hybrid",
  fit.control = list(scale = 0)
)

# Display Model Results
show(fit)















# Estimated Coefficients
coef(fit)

# Coefficients with p-values
fit@fit$matcoef

# AIC, BIC
infocriteria(fit)

# Log-Likelihood
likelihood(fit)

# Convergence Check
fit@fit$convergence




# Calculate Persistence
alpha <- coef(fit)["alpha1"]
beta  <- coef(fit)["beta1"]

persistence <- alpha + beta

print(persistence)

if (persistence < 1) {
  cat("Persistence is below 1\n")
} else {
  cat("Persistence is at or above 1\n")
}




library(FinTS)

# Standardized Residuals
z <- as.numeric(residuals(fit, standardize = TRUE))

# Ljung-Box Test
lb <- Box.test(z, lag = 12, type = "Ljung-Box")
print(lb)

# Squared Residual Ljung-Box Test
lb_sq <- Box.test(z^2, lag = 12, type = "Ljung-Box")
print(lb_sq)

# ARCH-LM Test
arch <- ArchTest(z, lags = 12)
print(arch)

# Conclusions
cat("Ljung-Box:",
    ifelse(lb$p.value < 0.05,
           "Autocorrelation detected",
           "No significant autocorrelation detected"), "\n")

cat("Squared Ljung-Box:",
    ifelse(lb_sq$p.value < 0.05,
           "Remaining volatility dependence detected",
           "No significant squared autocorrelation detected"), "\n")

cat("ARCH-LM:",
    ifelse(arch$p.value < 0.05,
           "Remaining ARCH effects detected",
           "No significant ARCH effects detected"), "\n")



volatility <- as.numeric(sigma(fit))
# Add estimated volatility to dataset
rt$GARCH_Volatility <- NA_real_

rt$GARCH_Volatility[!is.na(rt$Log_Return)] <- volatility

# Save dataset
write.csv(rt,
          "GARCH_Volatility_Data.csv",
          row.names = FALSE)

# View
head(rt)







library(FinTS)

# Standardized Residuals
z <- as.numeric(residuals(fit, standardize = TRUE))

# Ljung-Box Test
lb <- Box.test(z, lag = 12, type = "Ljung-Box")
print(lb)

# Squared Residual Ljung-Box Test
lb_sq <- Box.test(z^2, lag = 12, type = "Ljung-Box")
print(lb_sq)

# ARCH-LM Test
arch <- ArchTest(z, lags = 12)
print(arch)

# Conclusions
cat("Ljung-Box:",
    ifelse(lb$p.value < 0.05,
           "Autocorrelation detected",
           "No significant autocorrelation detected"), "\n")

cat("Squared Ljung-Box:",
    ifelse(lb_sq$p.value < 0.05,
           "Remaining volatility dependence detected",
           "No significant squared autocorrelation detected"), "\n")

cat("ARCH-LM:",
    ifelse(arch$p.value < 0.05,
           "Remaining ARCH effects detected",
           "No significant ARCH effects detected"), "\n")

Box.test(fit,lag = 6,type= "Ljung-Box")






library(rugarch)

returns <- as.numeric(na.omit(rt$Log_Return))

# Function for GARCH models
fit_model <- function(model_name, order = c(1, 1)) {
  
  spec <- ugarchspec(
    variance.model = list(
      model = model_name,
      garchOrder = order
    ),
    mean.model = list(
      armaOrder = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "std"
  )
  
  ugarchfit(
    spec = spec,
    data = returns,
    solver = "hybrid",
    fit.control = list(scale = 0)
  )
}

# Fit alternative models
fit_ARCH   <- fit_model("sGARCH", c(1, 0))
fit_GARCH  <- fit_model("sGARCH")
fit_EGARCH <- fit_model("eGARCH")
fit_GJR    <- fit_model("gjrGARCH")
fit_IGARCH <- fit_model("iGARCH")
fit_APARCH <- fit_model("apARCH")



models <- list(
  ARCH = fit_ARCH,
  GARCH = fit_GARCH,
  EGARCH = fit_EGARCH,
  GJR_GARCH = fit_GJR,
  IGARCH = fit_IGARCH,
  APARCH = fit_APARCH
)

comparison <- data.frame(
  Model = names(models),
  
  AIC = sapply(models, function(x)
    infocriteria(x)[1]),
  
  BIC = sapply(models, function(x)
    infocriteria(x)[2]),
  
  LogLikelihood = sapply(models, likelihood),
  
  Convergence = sapply(models, function(x)
    x@fit$convergence)
)

print(comparison)




fit_ARCH 



# ARCH(1)
coef(fit_ARCH)

# GARCH(1,1)
coef(fit_GARCH)

# EGARCH(1,1)
coef(fit_EGARCH)

# GJR-GARCH(1,1)
coef(fit_GJR)

# IGARCH(1,1)
coef(fit_IGARCH)

# APARCH(1,1)
coef(fit_APARCH)











# Combine coefficients
coefficients <- lapply(models, coef)

# Display coefficients
print(coefficients)






show(fit_ARCH)
show(fit_GARCH)
show(fit_EGARCH)
show(fit_GJR)
show(fit_IGARCH)
show(fit_APARCH)




# Check model persistence
persistence(fit_ARCH)
persistence(fit_GARCH)
persistence(fit_EGARCH)
persistence(fit_GJR)
persistence(fit_IGARCH)
persistence(fit_APARCH)



# EGARCH full results
show(fit_EGARCH)

# APARCH full results
show(fit_APARCH)






# Information criteria
infocriteria(fit_EGARCH)
infocriteria(fit_APARCH)

# Convergence
fit_EGARCH@fit$convergence
fit_APARCH@fit$convergence

# Coefficient significance
fit_EGARCH@fit$matcoef
fit_APARCH@fit$matcoef




library(rugarch)

# EGARCH with GED Distribution
spec_ged <- ugarchspec(
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1, 1)
  ),
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  distribution.model = "ged"
)

fit_EGARCH_GED <- ugarchfit(
  spec = spec_ged,
  data = returns,
  solver = "hybrid",
  fit.control = list(scale = 0)
)

# Full Results
show(fit_EGARCH_GED)

# Persistence
persistence(fit_EGARCH_GED)

# Information Criteria
infocriteria(fit_EGARCH_GED)




















library(rugarch)

# Exchange Rate Log Returns
returns <- as.numeric(na.omit(rt$Log_Return))

# Specify IGARCH-t model
spec_IGARCH <- ugarchspec(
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

# Fit model
fit_IGARCH <- ugarchfit(
  spec = spec_IGARCH,
  data = returns,
  solver = "hybrid",
  fit.control = list(scale = 0)
)

# Full results
show(fit_IGARCH)




# Coefficients
coef(fit_IGARCH)

# Coefficient significance
fit_IGARCH@fit$matcoef

# Robust standard errors
fit_IGARCH@fit$robust.matcoef

# Persistence
persistence(fit_IGARCH)

# AIC and BIC
infocriteria(fit_IGARCH)

# Log-Likelihood
likelihood(fit_IGARCH)

# Convergence
fit_IGARCH@fit$convergence





# Extract conditional volatility
volatility <- as.numeric(sigma(fit_IGARCH))

# Check alignment
stopifnot(
  length(volatility) == sum(!is.na(rt$Log_Return))
)

# Add volatility column
rt$IGARCH_Volatility <- NA_real_

rt$IGARCH_Volatility[!is.na(rt$Log_Return)] <- volatility

# View
head(rt)





plot(volatility,
     type = "l",
     col = "blue",
     main = "Estimated Exchange Rate Volatility - IGARCH(1,1)-t",
     xlab = "Month",
     ylab = "Conditional Volatility (%)")


write.csv(
  rt,
  "IGARCH_Volatility_Data.csv",
  row.names = FALSE
)



library(rugarch)

spec_check <- ugarchspec(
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

# Change Student-t shape lower bound
setbounds(spec_check) <- list(shape = c(2.01, 100))

# Refit
fit_check <- ugarchfit(
  spec = spec_check,
  data = returns,
  solver = "hybrid",
  fit.control = list(scale = 0)
)

# Check results
show(fit_check)


coef(fit_check)

infocriteria(fit_check)

fit_check@fit$convergence





# Volatility from previous model
vol_old <- as.numeric(sigma(fit_IGARCH))

# Volatility from new model
vol_new <- as.numeric(sigma(fit_check))

# Compare
cor(vol_old, vol_new)

mean(abs(vol_old - vol_new))

max(abs(vol_old - vol_new))








plot(vol_old, type = "l", col = "blue",
     main = "IGARCH Volatility Comparison",
     xlab = "Month",
     ylab = "Conditional Volatility (%)")

lines(vol_new, col = "red")

legend("topright",
       legend = c("Previous IGARCH", "New IGARCH"),
       col = c("blue", "red"),
       lty = 1)


# Extract conditional volatility
volatility <- as.numeric(sigma(fit_check))

# Check number of observations
idx <- which(!is.na(rt$Log_Return))

stopifnot(length(idx) == length(volatility))

# Add volatility to dataset
rt$IGARCH_Volatility <- NA_real_

rt$IGARCH_Volatility[idx] <- volatility

# Save CSV
write.csv(rt,
          "IGARCH_t_Volatility_Data.csv",
          row.names = FALSE)


# Extract IGARCH volatility
volatility <- as.numeric(sigma(fit_check))

# Add to dataset
rt$IGARCH_Volatility <- NA_real_

rt$IGARCH_Volatility[!is.na(rt$Log_Return)] <- volatility

# Save dataset
write.csv(rt, "IGARCH_Final_Dataset.csv", row.names = FALSE)

getwd()











