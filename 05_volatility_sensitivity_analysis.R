

# ==========================================
# NEW EXCHANGE RATE VOLATILITY ANALYSIS
# STEP 1: DATA LOADING AND VERIFICATION
# ==========================================

# Select uploaded data.csv file
df <- read.csv("data/data.csv")

# Convert Date column
df$Date <- as.Date(
  df$Date,
  format = "%m/%d/%Y"
)

# Sort by date
df <- df[order(df$Date), ]
rownames(df) <- NULL

# Check dataset
dim(df)
names(df)
head(df)
tail(df)

# Check missing values
colSums(is.na(df))

# Check date range
range(df$Date)

# Check exchange rate
summary(df$Average.Exchange.Rate)

# Check March 2022 and March 2025 values
df[df$Date %in% as.Date(c(
  "2022-03-01", "2025-03-01"
)), c("Date", "Average.Exchange.Rate")]





#Exchange Rate Log Returns Calculate

# Calculate original exchange rate returns
df$Return_pct <- c(
  NA_real_,
  100 * diff(log(df$Average.Exchange.Rate))
)

# View returns
head(df[, c(
  "Date",
  "Average.Exchange.Rate",
  "Return_pct"
)])

# Check 2022 crisis
df[
  df$Date >= as.Date("2022-01-01") &
    df$Date <= as.Date("2022-06-01"),
  c("Date", "Average.Exchange.Rate", "Return_pct")
]




#2015–2021 Pre-crisis Dataset
# Select January 2015 - December 2021
pre <- subset(
  df,
  Date <= as.Date("2021-12-01")
)

# Pre-crisis log returns
r_pre <- na.omit(pre$Return_pct)

# Check
length(r_pre)
summary(r_pre)
sd(r_pre)



plot(
  pre$Date,
  pre$Return_pct,
  type = "l",
  col = "blue",
  lwd = 2,
  main = "Pre-Crisis Exchange Rate Returns (2015-2021)",
  xlab = "Year",
  ylab = "Monthly Log Returns (%)"
)

abline(h = 0, col = "red", lty = 2)


#Stationarity and ARCH Effect Test

# Install only if necessary
#install.packages(c("tseries", "FinTS"))

library(tseries)
library(FinTS)

# ADF stationarity test
adf.test(r_pre)

# KPSS stationarity test
kpss.test(r_pre, null = "Level")

# Fit AR(1) mean model
mean_model <- arima(
  r_pre,
  order = c(1, 0, 0),
  method = "ML"
)

print(mean_model)

# Extract residuals
res <- residuals(mean_model)

# ARCH-LM test
ArchTest(res, lags = 6)

# ACF of squared residuals
acf(
  res^2,
  main = "ACF of Squared Residuals (2015-2021)"
)

# Ljung-Box test on squared residuals
Box.test(
  res^2,
  lag = 12,
  type = "Ljung-Box"
)




#March 2022 Outlier

# Preserve original exchange rate
df$ER_Original <- df$Average.Exchange.Rate

# Create separate scenario
df$ER_Imputed <- df$ER_Original

# Mark March 2022 as missing
df$ER_Imputed[
  df$Date == as.Date("2022-03-01")
] <- NA_real_

# Verify
df[
  df$Date >= as.Date("2022-02-01") &
    df$Date <= as.Date("2022-04-01"),
  c("Date", "ER_Original", "ER_Imputed")
]





#Compare Pre-Crisis Volatility Models
# Install only once
#install.packages("rugarch")

library(rugarch)

# Model specifications
specs <- list(
  
  ARCH = ugarchspec(
    variance.model = list(
      model = "sGARCH",
      garchOrder = c(1, 0)
    ),
    mean.model = list(
      armaOrder = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "norm"
  ),
  
  GARCH = ugarchspec(
    variance.model = list(
      model = "sGARCH",
      garchOrder = c(1, 1)
    ),
    mean.model = list(
      armaOrder = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "norm"
  ),
  
  GARCH_t = ugarchspec(
    variance.model = list(
      model = "sGARCH",
      garchOrder = c(1, 1)
    ),
    mean.model = list(
      armaOrder = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "std"
  ),
  
  IGARCH = ugarchspec(
    variance.model = list(
      model = "iGARCH",
      garchOrder = c(1, 1)
    ),
    mean.model = list(
      armaOrder = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "norm"
  )
)

# Estimate models
fits <- lapply(specs, function(s) {
  tryCatch(
    ugarchfit(
      spec = s,
      data = as.numeric(r_pre),
      solver = "hybrid"
    ),
    error = function(e) NULL
  )
})

# Compare AIC and BIC
comparison <- data.frame()

for (name in names(fits)) {
  
  fit <- fits[[name]]
  
  if (is.null(fit)) next
  
  # Only include converged models
  if (fit@fit$convergence != 0) {
    cat(name, ": convergence failed\n")
    next
  }
  
  ic <- infocriteria(fit)
  
  comparison <- rbind(
    comparison,
    data.frame(
      Model = name,
      AIC = as.numeric(ic[1]),
      BIC = as.numeric(ic[2])
    )
  )
}

print(comparison, row.names = FALSE)

# Parameter estimates
for (name in names(fits)) {
  
  fit <- fits[[name]]
  
  if (is.null(fit)) next
  if (fit@fit$convergence != 0) next
  
  cat("\nMODEL:", name, "\n")
  print(coef(fit))
}




#Compare Student-t Models and Run Diagnostics
library(rugarch)
library(FinTS)

# Constant variance with Student-t
spec_constant_t <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(0, 0)
  ),
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  distribution.model = "std"
)

# ARCH(1) with Student-t
spec_arch_t <- ugarchspec(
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

# Estimate
fit_constant_t <- ugarchfit(
  spec_constant_t,
  data = as.numeric(r_pre),
  solver = "hybrid"
)

fit_arch_t <- ugarchfit(
  spec_arch_t,
  data = as.numeric(r_pre),
  solver = "hybrid"
)

# Compare with existing GARCH-t model
fit_garch_t <- fits[["GARCH_t"]]

# Information criteria
new_comparison <- data.frame(
  Model = c("Constant-t", "ARCH-t", "GARCH-t"),
  AIC = c(
    infocriteria(fit_constant_t)[1],
    infocriteria(fit_arch_t)[1],
    infocriteria(fit_garch_t)[1]
  ),
  BIC = c(
    infocriteria(fit_constant_t)[2],
    infocriteria(fit_arch_t)[2],
    infocriteria(fit_garch_t)[2]
  )
)

print(new_comparison, row.names = FALSE)






#Parameter Significance

# GARCH-t model
fit <- fits[["GARCH_t"]]

# Conventional parameter estimates and p-values
print(fit@fit$matcoef)

# Robust parameter estimates and p-values
print(fit@fit$robust.matcoef)

# Full model diagnostics
show(fit)




#Standardized Residual Diagnostics
# Standardized residuals
z <- as.numeric(
  residuals(fit, standardize = TRUE)
)

# Autocorrelation
Box.test(
  z,
  lag = 6,
  type = "Ljung-Box"
)

# Remaining volatility clustering
Box.test(
  z^2,
  lag = 6,
  type = "Ljung-Box"
)

# Remaining ARCH effects
ArchTest(z, lags = 6)

# Diagnostic plots
par(mfrow = c(1, 2))

acf(z, main = "Standardized Residual ACF")

acf(z^2, main = "Squared Standardized Residual ACF")

par(mfrow = c(1, 1))












library(rugarch)
library(FinTS)

# =====================================
# STEP 1 - ARCH(1)-t MODEL
# =====================================

fit_arch <- fit_arch_t

# Model coefficients
coef(fit_arch)

# Conventional parameter significance
fit_arch@fit$matcoef

# Robust parameter significance
fit_arch@fit$robust.matcoef

# Complete diagnostics
show(fit_arch)


# =====================================
# STEP 2 - STANDARDIZED RESIDUAL TESTS
# =====================================

z_arch <- as.numeric(
  residuals(fit_arch, standardize = TRUE)
)

# Residual autocorrelation
Box.test(
  z_arch,
  lag = 6,
  type = "Ljung-Box"
)

# Squared residual autocorrelation
Box.test(
  z_arch^2,
  lag = 6,
  type = "Ljung-Box"
)

# Remaining ARCH effect
ArchTest(
  z_arch,
  lags = 6
)


# =====================================
# STEP 3 - CONSTANT VARIANCE-t MODEL
# =====================================

fit_const <- fit_constant_t

# Model coefficients
coef(fit_const)

# Robust significance
fit_const@fit$robust.matcoef

# Complete diagnostics
#show(fit_const)


# =========================================
# CONSTANT VARIANCE MODEL RESULTS
# =========================================

# Model coefficients
print(fit_const@fit$coef)

# Conventional significance
print(fit_const@fit$matcoef)

# Robust significance
print(fit_const@fit$robust.matcoef)

# Log-likelihood
print(fit_const@fit$LLH)

# AIC and BIC
print(rugarch::infocriteria(fit_const))


# =========================================
# RESIDUAL DIAGNOSTICS
# =========================================

# Standardized residuals
z_const <- as.numeric(
  fit_const@fit$residuals /
    fit_const@fit$sigma
)

# Ljung-Box test
print(
  Box.test(
    z_const,
    lag = 6,
    type = "Ljung-Box"
  )
)

# Squared residual Ljung-Box test
print(
  Box.test(
    z_const^2,
    lag = 6,
    type = "Ljung-Box"
  )
)

# ARCH-LM test
print(
  FinTS::ArchTest(
    z_const,
    lags = 6
  )
)

# =====================================
# STEP 4 - RESIDUAL ACF PLOTS
# =====================================

par(mfrow = c(1, 2))

acf(
  z_arch,
  main = "ARCH-t Standardized Residual ACF"
)

acf(
  z_arch^2,
  main = "ARCH-t Squared Residual ACF"
)

par(mfrow = c(1, 1))












# =====================================
# STEP 1: OUTLIER DETECTION
# =====================================

# Pre-crisis returns
pre_returns <- df$Return_pct[
  df$Date >= as.Date("2015-02-01") &
    df$Date <= as.Date("2021-12-01")
]

# Pre-crisis median
med <- median(pre_returns, na.rm = TRUE)

# Median Absolute Deviation
mad_value <- mad(
  pre_returns,
  constant = 1.4826,
  na.rm = TRUE
)

# Modified Z-scores for all months
df$Modified_Z <- (
  df$Return_pct - med
) / mad_value

# Flag extreme returns
df$Outlier <- abs(df$Modified_Z) > 3.5

# View crisis period
outlier_results <- df[
  df$Date >= as.Date("2022-01-01") &
    df$Date <= as.Date("2022-06-01"),
  c(
    "Date",
    "Average.Exchange.Rate",
    "Return_pct",
    "Modified_Z",
    "Outlier"
  )
]

print(outlier_results, row.names = FALSE)













# Preserve original series
df$ER_Original <- df$Average.Exchange.Rate

# Create adjusted series
df$ER_Adjusted <- df$ER_Original

# March 2022
i <- which(df$Date == as.Date("2022-03-01"))

# Make March NA
df$ER_Adjusted[i] <- NA_real_

# Fill March using interpolation
df$ER_Adjusted[i] <- mean(
  c(df$ER_Original[i - 1],
    df$ER_Original[i + 1])
)

# Calculate adjusted returns
df$Return_Adjusted <- c(
  NA_real_,
  100 * diff(log(df$ER_Adjusted))
)

# Compare
comparison <- df[
  df$Date >= as.Date("2022-02-01") &
    df$Date <= as.Date("2022-06-01"),
  c("Date", "ER_Original", "ER_Adjusted",
    "Return_pct", "Return_Adjusted")
]

print(comparison, row.names = FALSE)










#March, April සහ May 2022 returns
# Pre-crisis benchmark
med <- median(r_pre, na.rm = TRUE)

mad_value <- mad(
  r_pre,
  constant = 1.4826,
  na.rm = TRUE
)

# Modified Z-scores for adjusted returns
df$Adjusted_Z <- (
  df$Return_Adjusted - med
) / mad_value

# Detect remaining outliers
df$Adjusted_Outlier <- abs(df$Adjusted_Z) > 3.5

# Results
adjusted_check <- df[
  df$Date >= as.Date("2022-02-01") &
    df$Date <= as.Date("2022-06-01"),
  c(
    "Date",
    "Return_pct",
    "Return_Adjusted",
    "Adjusted_Z",
    "Adjusted_Outlier"
  )
]

print(adjusted_check, row.names = FALSE)



# Save complete updated dataset
write.csv(
  df,
  "data/Exchange_Rate_Adjusted_Dataset.csv",
  row.names = FALSE
)

# Verify file saved
file.exists(
  "data/Exchange_Rate_Adjusted_Dataset.csv"
)




library(rugarch)

# STEP 1: Use pre-crisis ARCH-t parameters
spec_fixed <- getspec(fit_arch_t)

setfixed(spec_fixed) <- as.list(coef(fit_arch_t))

# STEP 2: Original returns (Feb 2015 - Dec 2025)
returns_original <- as.numeric(df$Return_pct[-1])

# STEP 3: Adjusted returns (Feb 2015 - Dec 2025)
returns_adjusted <- as.numeric(df$Return_Adjusted[-1])

# Check
stopifnot(
  length(returns_original) == 131,
  length(returns_adjusted) == 131,
  !anyNA(returns_original),
  !anyNA(returns_adjusted)
)

# STEP 4: Filter original returns
filter_original <- ugarchfilter(
  spec = spec_fixed,
  data = returns_original,
  n.old = length(r_pre)
)

# STEP 5: Filter adjusted returns
filter_adjusted <- ugarchfilter(
  spec = spec_fixed,
  data = returns_adjusted,
  n.old = length(r_pre)
)

# STEP 6: Extract conditional standard deviations
df$Vol_Original <- c(
  NA_real_,
  as.numeric(sigma(filter_original))
)

df$Vol_Adjusted <- c(
  NA_real_,
  as.numeric(sigma(filter_adjusted))
)

# STEP 7: Compare 2022 crisis period
vol_comparison <- df[
  df$Date >= as.Date("2022-01-01") &
    df$Date <= as.Date("2022-12-01"),
  c(
    "Date",
    "Vol_Original",
    "Vol_Adjusted"
  )
]

print(vol_comparison, row.names = FALSE)










plot(
  df$Date[-1],
  df$Vol_Original[-1],
  type = "l",
  col = "blue",
  lwd = 2,
  main = "Exchange Rate Volatility: Original vs Adjusted",
  xlab = "Year",
  ylab = "Conditional Volatility (%)"
)

lines(
  df$Date[-1],
  df$Vol_Adjusted[-1],
  col = "red",
  lwd = 2,
  lty = 2
)

legend(
  "topleft",
  legend = c("Original", "March-Imputed"),
  col = c("blue", "red"),
  lty = c(1, 2),
  lwd = 2
)

vol_dataset <- df[, c(
  "Date",
  "ER_Original",
  "ER_Adjusted",
  "Return_pct",
  "Return_Adjusted",
  "Vol_Original",
  "Vol_Adjusted"
)]

write.csv(
  vol_dataset,
  "data/Volatility_Comparison.csv",
  row.names = FALSE
)






library(rugarch)

# ARCH(1)-Student-t specification
spec_full <- ugarchspec(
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

# Full sample: original returns
fit_full_original <- ugarchfit(
  spec = spec_full,
  data = na.omit(df$Return_pct),
  solver = "hybrid"
)

# Full sample: March-imputed returns
fit_full_adjusted <- ugarchfit(
  spec = spec_full,
  data = na.omit(df$Return_Adjusted),
  solver = "hybrid"
)

# Check convergence
cat("Original:",
    fit_full_original@fit$convergence, "\n")

cat("Adjusted:",
    fit_full_adjusted@fit$convergence, "\n")

# Parameter estimates
coef(fit_full_original)
coef(fit_full_adjusted)

# AIC / BIC comparison
comparison_full <- data.frame(
  Model = c("Original", "March-Imputed"),
  
  AIC = c(
    infocriteria(fit_full_original)[1],
    infocriteria(fit_full_adjusted)[1]
  ),
  
  BIC = c(
    infocriteria(fit_full_original)[2],
    infocriteria(fit_full_adjusted)[2]
  )
)

print(comparison_full, row.names = FALSE)

# Robust parameter significance
fit_full_original@fit$robust.matcoef

fit_full_adjusted@fit$robust.matcoef






write.csv(
  df,
  "data/Exchange_Rate_Adjusted_Dataset.csv",
  row.names = FALSE
)

















#Full-Sample GARCH Model Comparison
library(rugarch)

# Original full-sample returns
r_full <- na.omit(df$Return_pct)

# Function for model specification
make_spec <- function(model, order) {
  
  ugarchspec(
    variance.model = list(
      model = model,
      garchOrder = order
    ),
    mean.model = list(
      armaOrder = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "std"
  )
}

# Model specifications
specs_full <- list(
  
  ARCH_t = make_spec("sGARCH", c(1, 0)),
  
  GARCH_t = make_spec("sGARCH", c(1, 1)),
  
  EGARCH_t = make_spec("eGARCH", c(1, 1)),
  
  GJR_GARCH_t = make_spec("gjrGARCH", c(1, 1))
)

# Fit models
fits_full <- lapply(specs_full, function(s) {
  
  tryCatch(
    ugarchfit(
      spec = s,
      data = r_full,
      solver = "hybrid"
    ),
    error = function(e) NULL
  )
})

# Model comparison
comparison_models <- data.frame()

for (name in names(fits_full)) {
  
  fit <- fits_full[[name]]
  
  if (is.null(fit)) next
  
  if (fit@fit$convergence != 0) {
    cat(name, ": convergence failed\n")
    next
  }
  
  ic <- infocriteria(fit)
  
  comparison_models <- rbind(
    comparison_models,
    data.frame(
      Model = name,
      AIC = as.numeric(ic[1]),
      BIC = as.numeric(ic[2])
    )
  )
}

# Display results
print(comparison_models, row.names = FALSE)





for (name in names(fits_full)) {
  
  fit <- fits_full[[name]]
  
  if (is.null(fit)) next
  if (fit@fit$convergence != 0) next
  
  cat("\n======================\n")
  cat("MODEL:", name, "\n")
  cat("======================\n")
  
  print(coef(fit))
  
  cat("\nRobust p-values:\n")
  print(fit@fit$robust.matcoef)
}












#GDE 

library(rugarch)

# Full sample original returns
r_full <- as.numeric(na.omit(df$Return_pct))

# Function for GED model specification
make_ged_spec <- function(model, order) {
  
  ugarchspec(
    variance.model = list(
      model = model,
      garchOrder = order
    ),
    mean.model = list(
      armaOrder = c(1, 0),
      include.mean = TRUE
    ),
    distribution.model = "ged"
  )
}

# Model specifications
specs_ged <- list(
  
  ARCH_GED = make_ged_spec(
    "sGARCH", c(1, 0)
  ),
  
  GARCH_GED = make_ged_spec(
    "sGARCH", c(1, 1)
  ),
  
  EGARCH_GED = make_ged_spec(
    "eGARCH", c(1, 1)
  ),
  
  GJR_GED = make_ged_spec(
    "gjrGARCH", c(1, 1)
  )
)

# Estimate models
fits_ged <- lapply(specs_ged, function(s) {
  
  tryCatch(
    ugarchfit(
      spec = s,
      data = r_full,
      solver = "hybrid"
    ),
    error = function(e) NULL
  )
})







# Combine previously estimated Student-t models
# with newly estimated GED models

all_fits <- c(fits_full, fits_ged)

comparison_all <- data.frame()

for (name in names(all_fits)) {
  
  fit <- all_fits[[name]]
  
  if (is.null(fit)) next
  
  if (fit@fit$convergence != 0) {
    cat(name, ": convergence failed\n")
    next
  }
  
  ic <- infocriteria(fit)
  
  comparison_all <- rbind(
    comparison_all,
    data.frame(
      Model = name,
      AIC = as.numeric(ic[1]),
      BIC = as.numeric(ic[2])
    )
  )
}

# Sort by BIC
comparison_all <- comparison_all[
  order(comparison_all$BIC),
]

print(comparison_all, row.names = FALSE)

















for (name in names(fits_ged)) {
  
  fit <- fits_ged[[name]]
  
  if (is.null(fit)) next
  if (fit@fit$convergence != 0) next
  
  cat("\n======================\n")
  cat("MODEL:", name, "\n")
  cat("======================\n")
  
  print(coef(fit))
  
  cat("\nRobust significance:\n")
  print(fit@fit$robust.matcoef)
}












# Check GED model estimation details

for (name in names(fits_ged)) {
  
  fit <- fits_ged[[name]]
  
  if (is.null(fit)) next
  
  cat("\n====================\n")
  cat("MODEL:", name, "\n")
  
  cat("Convergence:",
      fit@fit$convergence, "\n")
  
  cat("Log-Likelihood:",
      fit@fit$LLH, "\n")
  
  cat("Hessian Condition:")
  print(fit@fit$condH)
  
  cat("Conditional SD Range:\n")
  print(range(
    as.numeric(sigma(fit)),
    na.rm = TRUE
  ))
}











# Try different optimization algorithms

solvers <- c("solnp", "nlminb")

for (s in solvers) {
  
  cat("\n====================\n")
  cat("SOLVER:", s, "\n")
  
  f <- tryCatch(
    ugarchfit(
      spec = specs_ged[["ARCH_GED"]],
      data = r_full,
      solver = s
    ),
    error = function(e) e
  )
  
  if (inherits(f, "error")) {
    print(conditionMessage(f))
    next
  }
  
  cat("Convergence:", f@fit$convergence, "\n")
  cat("Log-Likelihood:", f@fit$LLH, "\n")
  
  print(coef(f))
  print(infocriteria(f))
  
  cat("Standard Errors:\n")
  print(f@fit$matcoef)
}






# Original returns
r_full <- as.numeric(df$Return_pct[-1])

# Dates corresponding to returns
dates_r <- df$Date[-1]

# March-May 2022 crisis dummy
crisis_dummy <- matrix(
  as.numeric(
    dates_r >= as.Date("2022-03-01") &
      dates_r <= as.Date("2022-05-01")
  ),
  ncol = 1
)

colnames(crisis_dummy) <- "Crisis_2022"

# Check
stopifnot(
  length(r_full) == nrow(crisis_dummy),
  !anyNA(r_full)
)






library(rugarch)

# GARCH without crisis dummy
spec_no_dummy <- ugarchspec(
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

# GARCH with crisis dummy
spec_with_dummy <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1, 1),
    external.regressors = crisis_dummy
  ),
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE
  ),
  distribution.model = "norm"
)

# Estimate
fit_no_dummy <- ugarchfit(
  spec_no_dummy,
  data = r_full,
  solver = "hybrid"
)

fit_with_dummy <- ugarchfit(
  spec_with_dummy,
  data = r_full,
  solver = "hybrid"
)

# Compare
comparison_crisis <- data.frame(
  Model = c("Without Dummy", "With Crisis Dummy"),
  Convergence = c(
    fit_no_dummy@fit$convergence,
    fit_with_dummy@fit$convergence
  ),
  AIC = c(
    infocriteria(fit_no_dummy)[1],
    infocriteria(fit_with_dummy)[1]
  ),
  BIC = c(
    infocriteria(fit_no_dummy)[2],
    infocriteria(fit_with_dummy)[2]
  )
)

print(comparison_crisis, row.names = FALSE)

# Parameter estimates
coef(fit_with_dummy)

# Robust significance
fit_with_dummy@fit$robust.matcoef

# Hessian diagnostics
fit_with_dummy@fit$condH















#Mean model comparisson
library(FinTS)

# Full sample original returns
r_full <- as.numeric(df$Return_pct[-1])

# Crisis dummy already created
# March-May 2022 = 1, other months = 0

# AR(1) without crisis dummy
mean_base <- arima(
  r_full,
  order = c(1, 0, 0),
  method = "ML"
)

# AR(1) with crisis dummy
mean_crisis <- arima(
  r_full,
  order = c(1, 0, 0),
  xreg = crisis_dummy,
  method = "ML"
)

# Compare AIC / BIC
mean_comparison <- data.frame(
  Model = c("AR1", "AR1_Crisis"),
  AIC = c(
    AIC(mean_base),
    AIC(mean_crisis)
  ),
  BIC = c(
    BIC(mean_base),
    BIC(mean_crisis)
  )
)

print(mean_comparison, row.names = FALSE)

# Crisis model coefficients
print(mean_crisis)












# ARCH effect without crisis dummy
ArchTest(
  residuals(mean_base),
  lags = 6
)

# ARCH effect after accounting for crisis
ArchTest(
  residuals(mean_crisis),
  lags = 6
)

# Squared residual autocorrelation
Box.test(
  residuals(mean_crisis)^2,
  lag = 6,
  type = "Ljung-Box"
)













#ARCH-t with Crisis Dummy in the Mean Equation
library(rugarch)
library(FinTS)

# Original exchange rate returns
r_full <- as.numeric(df$Return_pct[-1])

# March-May 2022 dummy
dates_r <- df$Date[-1]

crisis_dummy <- matrix(
  as.numeric(
    dates_r >= as.Date("2022-03-01") &
      dates_r <= as.Date("2022-05-01")
  ),
  ncol = 1
)

# ARCH(1)-Student-t with crisis dummy
spec_arch_crisis <- ugarchspec(
  
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1, 0)
  ),
  
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE,
    external.regressors = crisis_dummy
  ),
  
  distribution.model = "std"
)

# Estimate model
fit_arch_crisis <- ugarchfit(
  spec = spec_arch_crisis,
  data = r_full,
  solver = "hybrid"
)

# Check convergence
fit_arch_crisis@fit$convergence

# Check Hessian
fit_arch_crisis@fit$condH

# Parameters
coef(fit_arch_crisis)

# Robust significance
fit_arch_crisis@fit$robust.matcoef

# Full diagnostics
show(fit_arch_crisis)









# Original full-sample ARCH-t model
fit_without <- fit_full_original

# ARCH-t with crisis dummy in mean
fit_with <- fit_arch_crisis

comparison_mean_dummy <- data.frame(
  
  Model = c(
    "ARCH-t Without Dummy",
    "ARCH-t With Mean Dummy"
  ),
  
  AIC = c(
    infocriteria(fit_without)[1],
    infocriteria(fit_with)[1]
  ),
  
  BIC = c(
    infocriteria(fit_without)[2],
    infocriteria(fit_with)[2]
  ),
  
  Convergence = c(
    fit_without@fit$convergence,
    fit_with@fit$convergence
  )
)

print(comparison_mean_dummy, row.names = FALSE)






# =====================================
# STEP 1: EXTRACT VOLATILITY SERIES
# =====================================

vol_compare <- data.frame(
  
  Date = df$Date[-1],
  
  Return_pct = df$Return_pct[-1],
  
  Vol_Full_NoDummy = as.numeric(
    sigma(fit_full_original)
  ),
  
  Vol_Full_MeanDummy = as.numeric(
    sigma(fit_arch_crisis)
  ),
  
  Vol_PreCrisis_Filtered = df$Vol_Original[-1]
  
)

# =====================================
# STEP 2: COMPARE 2022 VOLATILITY
# =====================================

crisis_vol <- subset(
  vol_compare,
  Date >= as.Date("2022-01-01") &
    Date <= as.Date("2022-12-01")
)

print(crisis_vol, row.names = FALSE)







plot(
  vol_compare$Date,
  vol_compare$Vol_Full_NoDummy,
  type = "l",
  col = "blue",
  lwd = 2,
  ylim = range(
    vol_compare[, 3:5],
    na.rm = TRUE
  ),
  main = "Exchange Rate Volatility Comparison",
  xlab = "Year",
  ylab = "Conditional Volatility (%)"
)

lines(
  vol_compare$Date,
  vol_compare$Vol_Full_MeanDummy,
  col = "red",
  lwd = 2
)

lines(
  vol_compare$Date,
  vol_compare$Vol_PreCrisis_Filtered,
  col = "darkgreen",
  lwd = 2
)

legend(
  "topleft",
  legend = c(
    "Full Sample - No Dummy",
    "Full Sample - Crisis Mean Dummy",
    "Pre-Crisis Fixed Model"
  ),
  col = c("blue", "red", "darkgreen"),
  lty = 1,
  lwd = 2,
  cex = 0.8
)


models <- c(
  "Vol_Full_NoDummy",
  "Vol_Full_MeanDummy",
  "Vol_PreCrisis_Filtered"
)

peak_results <- data.frame()

for (m in models) {
  
  i <- which.max(vol_compare[[m]])
  
  peak_results <- rbind(
    peak_results,
    data.frame(
      Model = m,
      Peak_Month = vol_compare$Date[i],
      Peak_Volatility = vol_compare[[m]][i]
    )
  )
}

print(peak_results, row.names = FALSE)



write.csv(
  vol_compare,
  "data/Volatility_Model_Comparison.csv",
  row.names = FALSE
)







# ====================================
# STEP 1: DEFINE VOLATILITY COLUMNS
# ====================================

vol_cols <- c(
  "Vol_Full_NoDummy",
  "Vol_Full_MeanDummy",
  "Vol_PreCrisis_Filtered"
)

# Verify column names
print(names(vol_compare))

stopifnot(
  all(vol_cols %in% names(vol_compare))
)

# Count valid values
sapply(
  vol_compare[vol_cols],
  function(x) sum(is.finite(x))
)


# ====================================
# STEP 2: IDENTIFY PEAK VOLATILITY
# ====================================

peak_results <- data.frame()

for (m in vol_cols) {
  
  x <- as.numeric(vol_compare[[m]])
  
  # Indices with valid values
  valid <- which(is.finite(x))
  
  if (length(valid) == 0) {
    cat("No valid values for:", m, "\n")
    next
  }
  
  # Index of maximum volatility
  i <- valid[which.max(x[valid])]
  
  peak_results <- rbind(
    peak_results,
    data.frame(
      Model = m,
      Peak_Month = as.character(vol_compare$Date[i]),
      Peak_Volatility = round(x[i], 4)
    )
  )
}

print(peak_results, row.names = FALSE)






# ====================================
# STEP 1: DEFINE VOLATILITY COLUMNS
# ====================================

vol_cols <- c(
  "Vol_Full_NoDummy",
  "Vol_Full_MeanDummy",
  "Vol_PreCrisis_Filtered"
)

# Verify column names
print(names(vol_compare))

stopifnot(
  all(vol_cols %in% names(vol_compare))
)

# Count valid values
sapply(
  vol_compare[vol_cols],
  function(x) sum(is.finite(x))
)


# ====================================
# STEP 2: IDENTIFY PEAK VOLATILITY
# ====================================

peak_results <- data.frame()

for (m in vol_cols) {
  
  x <- as.numeric(vol_compare[[m]])
  
  # Indices with valid values
  valid <- which(is.finite(x))
  
  if (length(valid) == 0) {
    cat("No valid values for:", m, "\n")
    next
  }
  
  # Index of maximum volatility
  i <- valid[which.max(x[valid])]
  
  peak_results <- rbind(
    peak_results,
    data.frame(
      Model = m,
      Peak_Month = as.character(vol_compare$Date[i]),
      Peak_Volatility = round(x[i], 4)
    )
  )
}

print(peak_results, row.names = FALSE)










# Summary statistics for volatility models

vol_summary <- data.frame(
  Model = vol_cols,
  
  Mean = sapply(
    vol_compare[vol_cols],
    mean,
    na.rm = TRUE
  ),
  
  Median = sapply(
    vol_compare[vol_cols],
    median,
    na.rm = TRUE
  ),
  
  SD = sapply(
    vol_compare[vol_cols],
    sd,
    na.rm = TRUE
  ),
  
  Max = sapply(
    vol_compare[vol_cols],
    max,
    na.rm = TRUE
  )
)

print(vol_summary, row.names = FALSE)






# Add volatility estimates to full dataset
df$Vol_Full_NoDummy <- c(
  NA_real_,
  vol_compare$Vol_Full_NoDummy
)

df$Vol_Full_MeanDummy <- c(
  NA_real_,
  vol_compare$Vol_Full_MeanDummy
)

df$Vol_PreCrisis_Filtered <- c(
  NA_real_,
  vol_compare$Vol_PreCrisis_Filtered
)

# Save full working dataset
write.csv(
  df,
  "data/Volatility_Analysis_Working_Dataset.csv",
  row.names = FALSE
)

# Save comparison summary
summary_final <- data.frame(
  Model = vol_cols,
  Mean = round(as.numeric(vol_summary$Mean), 4),
  Median = round(as.numeric(vol_summary$Median), 4),
  SD = round(as.numeric(vol_summary$SD), 4),
  Maximum = round(as.numeric(vol_summary$Max), 4),
  Peak_Month = peak_results$Peak_Month
)

write.csv(
  summary_final,
  "data/Volatility_Model_Summary.csv",
  row.names = FALSE
)

print(summary_final, row.names = FALSE)












#GARCH Without Crisis Dummy

library(rugarch)

# Full sample original returns
r_full <- as.numeric(df$Return_pct[-1])

# IGARCH(1,1) Student-t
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

fit_igarch <- ugarchfit(
  spec = spec_igarch,
  data = r_full,
  solver = "hybrid"
)

# Results
fit_igarch@fit$convergence

fit_igarch@fit$condH

coef(fit_igarch)

fit_igarch@fit$robust.matcoef

show(fit_igarch)















#IGARCH With Crisis Mean Dummy

# March-May 2022 dummy
dates_r <- df$Date[-1]

crisis_dummy <- matrix(
  as.numeric(
    dates_r >= as.Date("2022-03-01") &
      dates_r <= as.Date("2022-05-01")
  ),
  ncol = 1
)

# IGARCH with crisis dummy in mean equation
spec_igarch_crisis <- ugarchspec(
  
  variance.model = list(
    model = "iGARCH",
    garchOrder = c(1, 1)
  ),
  
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE,
    external.regressors = crisis_dummy
  ),
  
  distribution.model = "std"
)

fit_igarch_crisis <- ugarchfit(
  spec = spec_igarch_crisis,
  data = r_full,
  solver = "hybrid"
)

# Results
fit_igarch_crisis@fit$convergence

fit_igarch_crisis@fit$condH

coef(fit_igarch_crisis)

fit_igarch_crisis@fit$robust.matcoef

show(fit_igarch_crisis)







igarch_comparison <- data.frame(
  
  Model = c(
    "GARCH-t",
    "IGARCH-t",
    "IGARCH-t Crisis Dummy"
  ),
  
  AIC = c(
    infocriteria(fits_full[["GARCH_t"]])[1],
    infocriteria(fit_igarch)[1],
    infocriteria(fit_igarch_crisis)[1]
  ),
  
  BIC = c(
    infocriteria(fits_full[["GARCH_t"]])[2],
    infocriteria(fit_igarch)[2],
    infocriteria(fit_igarch_crisis)[2]
  )
)

print(igarch_comparison, row.names = FALSE)
















library(rugarch)

# GARCH(1,1)-Student-t with crisis mean dummy
spec_garch_crisis_t <- ugarchspec(
  variance.model = list(
    model = "sGARCH",
    garchOrder = c(1, 1)
  ),
  mean.model = list(
    armaOrder = c(1, 0),
    include.mean = TRUE,
    external.regressors = crisis_dummy
  ),
  distribution.model = "std"
)

fit_garch_crisis_t <- ugarchfit(
  spec = spec_garch_crisis_t,
  data = r_full,
  solver = "hybrid"
)

# Check model estimation
fit_garch_crisis_t@fit$convergence
fit_garch_crisis_t@fit$condH

# Parameters
coef(fit_garch_crisis_t)

# Robust significance
fit_garch_crisis_t@fit$robust.matcoef

# Full diagnostics
show(fit_garch_crisis_t)









# Same sample and crisis mean dummy
models_final <- list(
  ARCH_t = fit_arch_crisis,
  GARCH_t = fit_garch_crisis_t,
  IGARCH_t = fit_igarch_crisis
)

final_comparison <- data.frame(
  Model = names(models_final),
  
  AIC = sapply(
    models_final,
    function(f) infocriteria(f)[1]
  ),
  
  BIC = sapply(
    models_final,
    function(f) infocriteria(f)[2]
  ),
  
  Convergence = sapply(
    models_final,
    function(f) f@fit$convergence
  ),
  
  condH = sapply(
    models_final,
    function(f) f@fit$condH
  )
)

print(final_comparison, row.names = FALSE)













# Pre-crisis IGARCH(1,1)-Student-t
spec_pre_igarch <- ugarchspec(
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

fit_pre_igarch <- ugarchfit(
  spec = spec_pre_igarch,
  data = as.numeric(r_pre),
  solver = "hybrid"
)

# Compare with pre-crisis ARCH-t and GARCH-t
pre_models <- list(
  ARCH_t = fit_arch_t,
  GARCH_t = fit_garch_t,
  IGARCH_t = fit_pre_igarch
)

pre_comparison <- data.frame(
  Model = names(pre_models),
  
  AIC = sapply(
    pre_models,
    function(f) infocriteria(f)[1]
  ),
  
  BIC = sapply(
    pre_models,
    function(f) infocriteria(f)[2]
  )
)

print(pre_comparison, row.names = FALSE)

coef(fit_pre_igarch)
fit_pre_igarch@fit$condH









# Extract IGARCH coefficients
fit_pre_igarch@fit$coef

# Extract IGARCH conditional volatility
head(fit_igarch_crisis@fit$sigma)










# ==========================================
# EXTRACT IGARCH VOLATILITY
# ==========================================

# Verify model convergence
fit_igarch@fit$convergence
fit_igarch_crisis@fit$convergence

# Extract conditional standard deviations
vol_primary <- as.numeric(
  fit_igarch@fit$sigma
)

vol_crisis <- as.numeric(
  fit_igarch_crisis@fit$sigma
)

# Check lengths
length(vol_primary)
length(vol_crisis)

# Check for missing values
sum(is.na(vol_primary))
sum(is.na(vol_crisis))

# Verify alignment with dataset
stopifnot(
  length(vol_primary) == nrow(df) - 1,
  length(vol_crisis) == nrow(df) - 1,
  all(is.finite(vol_primary)),
  all(is.finite(vol_crisis))
)

# Add to full dataset
df$IGARCH_Primary <- c(
  NA_real_,
  vol_primary
)

df$IGARCH_Crisis_Adjusted <- c(
  NA_real_,
  vol_crisis
)

# ==========================================
# COMPARE 2022 IGARCH VOLATILITY
# ==========================================

igarch_2022 <- df[
  df$Date >= as.Date("2022-01-01") &
    df$Date <= as.Date("2022-12-01"),
  c(
    "Date",
    "Return_pct",
    "IGARCH_Primary",
    "IGARCH_Crisis_Adjusted"
  )
]

print(igarch_2022, row.names = FALSE)



# Check all column names
names(df)

# Identify missing columns
required_cols <- c(
  "Date",
  "Return_pct",
  "IGARCH_Primary",
  "IGARCH_Crisis_Adjusted"
)

setdiff(required_cols, names(df))









# ======================================
# STEP 1: PREPARE ORIGINAL RETURNS
# ======================================

df$Return_pct <- c(
  NA_real_,
  100 * diff(log(df$Average.Exchange.Rate))
)

# ======================================
# STEP 2: EXTRACT IGARCH VOLATILITY
# ======================================

vol_primary <- as.numeric(
  fit_igarch@fit$sigma
)

vol_crisis <- as.numeric(
  fit_igarch_crisis@fit$sigma
)

# Verify lengths
length(vol_primary)
length(vol_crisis)

stopifnot(
  length(vol_primary) == nrow(df) - 1,
  length(vol_crisis) == nrow(df) - 1
)

# ======================================
# STEP 3: ADD VOLATILITY COLUMNS
# ======================================

df$IGARCH_Primary <- c(
  NA_real_,
  vol_primary
)

df$IGARCH_Crisis_Adjusted <- c(
  NA_real_,
  vol_crisis
)

# Check
names(df)

head(df[, c(
  "Date",
  "IGARCH_Primary",
  "IGARCH_Crisis_Adjusted"
)])

# ======================================
# STEP 4: COMPARE 2022 VOLATILITY
# ======================================

igarch_2022 <- df[
  df$Date >= as.Date("2022-01-01") &
    df$Date <= as.Date("2022-12-01"),
  c(
    "Date",
    "Return_pct",
    "IGARCH_Primary",
    "IGARCH_Crisis_Adjusted"
  )
]

print(igarch_2022, row.names = FALSE)





write.csv(
  df,
  "data/IGARCH_Working_Dataset.csv",
  row.names = FALSE
)

# Verify
file.exists(
  "data/IGARCH_Working_Dataset.csv"
)



# =========================================
# ADD IGARCH VOLATILITY TO DATASET
# =========================================

# Extract conditional volatility
vol_primary <- as.numeric(
  fit_igarch@fit$sigma
)

vol_crisis <- as.numeric(
  fit_igarch_crisis@fit$sigma
)

# Verify observations
length(vol_primary)
length(vol_crisis)

stopifnot(
  length(vol_primary) == nrow(df) - 1,
  length(vol_crisis) == nrow(df) - 1,
  all(is.finite(vol_primary)),
  all(is.finite(vol_crisis))
)

# Add to dataset
df$IGARCH_Primary <- c(NA_real_, vol_primary)

df$IGARCH_Crisis_Adjusted <- c(NA_real_, vol_crisis)

# Verify new columns
tail(names(df), 2)





igarch_2022 <- df[
  df$Date >= as.Date("2022-01-01") &
    df$Date <= as.Date("2022-12-01"),
  c(
    "Date",
    "Return_pct",
    "IGARCH_Primary",
    "IGARCH_Crisis_Adjusted"
  )
]

print(igarch_2022, row.names = FALSE)



# Check columns
names(df)

# Primary candidate volatility
df$ER_Volatility <- df$IGARCH_Primary

# Check important values
df[
  df$Date >= as.Date("2022-01-01") &
    df$Date <= as.Date("2022-12-01"),
  c("Date", "ER_Volatility", "IGARCH_Crisis_Adjusted")
]

# Save full working dataset
write.csv(
  df,
  "data/IGARCH_Final_Candidate_Dataset.csv",
  row.names = FALSE
)

# Verify
file.exists(
  "data/IGARCH_Final_Candidate_Dataset.csv"
)





#install.packages(
 # c("tseries", "FinTS"),
  #repos = "https://cloud.r-project.org"
#)
