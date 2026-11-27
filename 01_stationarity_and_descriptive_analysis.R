




# Load libraries
library(moments)
library(tseries)

# Load final adjusted dataset
rt <- read.csv(
  "data/X13_Seasonally_Adjusted_Dataset.csv"
)

# Select variables
variables <- c(
  "Ln_Apparel_SA",
  "Ln_Tea_SA",
  "Ln_Rubber_SA",
  "Ln_Engineering_SA",
  "Ln_Food_SA",
  "Ln_Base_Metal_SA",
  "Ln_Wood_SA",
  "Ln_IIP_SA",
  "Ln_Exchange_Rate",
  "Ln_REER",
  "IGARCH_Volatility"
)

# Check columns
stopifnot(all(variables %in% names(rt)))

# Descriptive statistics
descriptive <- data.frame(
  Variable = variables,
  N = sapply(rt[variables], function(x)
    sum(!is.na(x))),
  Mean = sapply(rt[variables], function(x)
    mean(x, na.rm = TRUE)),
  Median = sapply(rt[variables], function(x)
    median(x, na.rm = TRUE)),
  SD = sapply(rt[variables], function(x)
    sd(x, na.rm = TRUE)),
  Minimum = sapply(rt[variables], function(x)
    min(x, na.rm = TRUE)),
  Maximum = sapply(rt[variables], function(x)
    max(x, na.rm = TRUE)),
  Skewness = sapply(rt[variables], function(x)
    skewness(na.omit(x))),
  Kurtosis = sapply(rt[variables], function(x)
    kurtosis(na.omit(x))),
  JB_P_Value = sapply(rt[variables], function(x)
    jarque.bera.test(na.omit(x))$p.value)
)

# Round results
descriptive[-c(1, 2)] <- round(descriptive[-c(1, 2)], 4)

# Display
print(descriptive, row.names = FALSE)

# Save CSV
write.csv(
  descriptive,
  "Descriptive_Statistics.csv",
  row.names = FALSE
)






library(tseries)

# Sort by month
rt <- rt[order(rt$Month), ]

# Stationarity test function
stationarity_test <- function(variable, x, kpss_null) {
  
  x <- as.numeric(na.omit(x))
  
  # Unit root tests
  adf <- suppressWarnings(adf.test(x))
  pp <- suppressWarnings(pp.test(x))
  
  # KPSS stationarity test
  kpss <- suppressWarnings(
    kpss.test(x, null = kpss_null)
  )
  
  data.frame(
    Variable = variable,
    ADF_P = adf$p.value,
    PP_P = pp$p.value,
    KPSS_P = kpss$p.value
  )
}

# Run tests for all variables
stationarity_level <- do.call(
  rbind,
  lapply(variables, function(v) {
    
    null_type <- if (v == "IGARCH_Volatility") {
      "Level"
    } else {
      "Trend"
    }
    
    stationarity_test(
      v, rt[[v]], null_type
    )
  })
)

# Display results
print(stationarity_level, row.names = FALSE)

# Save results
write.csv(
  stationarity_level,
  "Stationarity_Level_Results.csv",
  row.names = FALSE
)





stationarity_level$Conclusion <- with(
  stationarity_level,
  
  ifelse(
    ADF_P < 0.05 & PP_P < 0.05 & KPSS_P >= 0.05,
    "Evidence of Stationarity",
    
    ifelse(
      ADF_P >= 0.05 & PP_P >= 0.05 & KPSS_P < 0.05,
      "Evidence of Non-Stationarity",
      "Mixed Evidence - Review Needed"
    )
  )
)

# Display final table
print(stationarity_level, row.names = FALSE)







adf.test(na.omit(rt$IGARCH_Volatility_Pct))

adf.test(na.omit(rt$IGARCH_Volatility))





# First Difference Stationarity Tests
stationarity_diff <- do.call(
  rbind,
  lapply(variables, function(v) {
    
    x <- as.numeric(na.omit(rt[[v]]))
    
    dx <- diff(x)
    
    stationarity_test(
      paste0("D_", v),
      dx,
      "Level"
    )
  })
)

# Add conclusions
stationarity_diff$Conclusion <- with(
  stationarity_diff,
  
  ifelse(
    ADF_P < 0.05 & PP_P < 0.05 & KPSS_P >= 0.05,
    "Evidence of Stationarity",
    "Review Required"
  )
)

# Display
print(stationarity_diff, row.names = FALSE)

# Save
write.csv(
  stationarity_diff,
  "Stationarity_First_Difference.csv",
  row.names = FALSE
)



adf.test(na.omit(rt$GARCH_Volatility))
adf.test(rt$Ln_Apparel)
kpss.test(rt$Ln_Apparel)
adf.test(rt$Ln_Apparel_SA)
kpss.test(rt$Ln_Apparel_SA)






library(tseries)

# Load dataset
rt <- read.csv(
  "data/X13_Seasonally_Adjusted_Dataset.csv"
)

# Sort by month
rt <- rt[order(rt$Month), ]

# Variables
variables <- c(
  "Ln_Apparel",
  "Ln_Tea",
  "Ln_Rubber",
  "Ln_Engineering",
  "Ln_Food",
  "Ln_Base_Metal",
  "Ln_Wood",
  "Ln_IIP"
)



#comprisson of Stationary at level and deseasonality


stationarity_test <- function(x) {
  
  # ADF Test
  adf <- adf.test(x)$p.value
  
  # PP Test
  pp <- pp.test(x)$p.value
  
  # KPSS Test (Trend Stationarity)
  kpss <- kpss.test(x, null = "Trend")$p.value
  
  # Conclusion
  conclusion <- if (adf < 0.05 & pp < 0.05 & kpss >= 0.05) {
    "Stationary"
  } else if (adf >= 0.05 & pp >= 0.05 & kpss < 0.05) {
    "Non-Stationary Evidence"
  } else {
    "Mixed Results"
  }
  
  return(list(
    ADF = adf,
    PP = pp,
    KPSS = kpss,
    Conclusion = conclusion
  ))
}





comparison <- data.frame()

for (v in variables) {
  
  # Original and adjusted series
  before <- as.numeric(rt[[v]])
  after <- as.numeric(rt[[paste0(v, "_SA")]])
  
  # Use same observations
  valid <- is.finite(before) & is.finite(after)
  
  before <- before[valid]
  after <- after[valid]
  
  # Run tests
  b <- stationarity_test(before)
  a <- stationarity_test(after)
  
  # Create comparison table
  row <- data.frame(
    Variable = v,
    
    ADF_Before = b$ADF,
    ADF_After = a$ADF,
    
    PP_Before = b$PP,
    PP_After = a$PP,
    
    KPSS_Before = b$KPSS,
    KPSS_After = a$KPSS,
    
    Before_Conclusion = b$Conclusion,
    After_Conclusion = a$Conclusion
  )
  
  comparison <- rbind(comparison, row)
}

# Round p-values
comparison[, 2:7] <- round(comparison[, 2:7], 4)

# Display
print(comparison, row.names = FALSE)






# Function to determine stationarity
check_stationarity <- function(adf, pp, kpss) {
  
  if (adf < 0.05 & pp < 0.05 & kpss >= 0.05) {
    return("Stationary Evidence")
  }
  
  if (adf >= 0.05 & pp >= 0.05 & kpss < 0.05) {
    return("Non-Stationary Evidence")
  }
  
  return("Mixed Evidence")
}

# Before seasonal adjustment
comparison$Before <- mapply(
  check_stationarity,
  comparison$ADF_Before,
  comparison$PP_Before,
  comparison$KPSS_Before
)

# After seasonal adjustment
comparison$After <- mapply(
  check_stationarity,
  comparison$ADF_After,
  comparison$PP_After,
  comparison$KPSS_After
)

# Final conclusion
comparison$Final_Conclusion <- mapply(
  function(before, after) {
    
    if (before == "Stationary Evidence" &
        after == "Stationary Evidence") {
      return("Stationarity evidence maintained")
    }
    
    if (before == "Stationary Evidence" &
        after == "Mixed Evidence") {
      return("Stationarity evidence became mixed")
    }
    
    if (before == "Mixed Evidence" &
        after == "Stationary Evidence") {
      return("Stationarity evidence improved")
    }
    
    if (before == "Mixed Evidence" &
        after == "Mixed Evidence") {
      return("Inconclusive before and after")
    }
    
    if (after == "Non-Stationary Evidence") {
      return("Evidence of non-stationarity after adjustment")
    }
    
    return("Further investigation required")
  },
  comparison$Before,
  comparison$After
)

# Display summary
final_results <- comparison[, c(
  "Variable", "Before", "After", "Final_Conclusion"
)]

print(final_results, row.names = FALSE)

# Save results
write.csv(final_results,
          "Stationarity_Final_Conclusions.csv",
          row.names = FALSE)









library(urca)

# Load dataset
rt <- read.csv(
  "data/X13_Seasonally_Adjusted_Dataset.csv"
)

# Sort by month
rt <- rt[order(rt$Month), ]

# Mixed stationarity variables
variables <- c(
  "Ln_Apparel_SA",
  "Ln_Tea_SA",
  "Ln_Rubber_SA",
  "Ln_Engineering_SA",
  "Ln_Base_Metal_SA"
)



# Function for ADF Test
adf_check <- function(x, model) {
  
  fit <- ur.df(
    x,
    type = model,
    lags = 12,
    selectlags = "BIC"
  )
  
  # ADF test statistic
  stat <- fit@teststat[1, 1]
  
  # Critical value at 5%
  critical <- fit@cval[1, "5pct"]
  
  # Conclusion
  conclusion <- ifelse(
    stat < critical,
    "Reject Unit Root",
    "Cannot Reject Unit Root"
  )
  
  return(c(
    Statistic = stat,
    Critical_5pct = critical,
    Conclusion = conclusion
  ))
}

# Example: Apparel
x <- na.omit(rt$Ln_Apparel_SA)

# Constant only
adf_check(x, "drift")

# Constant + Trend
adf_check(x, "trend")




# Zivot-Andrews Test
za <- ur.za(
  x,
  model = "both",
  lag = 2
)

summary(za)

# Plot test statistics
plot(za)




# Function to check ADF rejection at 5%
adf_result <- function(x, type) {
  
  fit <- ur.df(
    x,
    type = type,
    lags = 12,
    selectlags = "BIC"
  )
  
  stat <- as.numeric(fit@teststat[1, 1])
  cv <- as.numeric(fit@cval[1, "5pct"])
  
  return(c(Statistic = stat,
           Reject = as.numeric(stat < cv)))
}

results <- data.frame()

for (v in variables) {
  
  x <- as.numeric(na.omit(rt[[v]]))
  
  # ADF at level
  drift <- adf_result(x, "drift")
  trend <- adf_result(x, "trend")
  
  # ADF at first difference
  dx <- diff(x)
  diff_test <- adf_result(dx, "drift")
  
  # Zivot-Andrews structural break test
  za <- ur.za(x, model = "both", lag = 2)
  
  za_stat <- as.numeric(za@teststat)
  za_cv <- as.numeric(za@cval[2])
  
  break_reject <- za_stat < za_cv
  
  # Preliminary integration-order assessment
  conclusion <- if (drift["Reject"] == 1 &&
                    trend["Reject"] == 1) {
    
    "I(0) evidence"
    
  } else if (trend["Reject"] == 1) {
    
    "Trend-stationary candidate"
    
  } else if (break_reject) {
    
    "Break-stationary candidate"
    
  } else if (drift["Reject"] == 0 &&
             trend["Reject"] == 0 &&
             diff_test["Reject"] == 1) {
    
    "I(1) candidate"
    
  } else {
    
    "Further investigation"
  }
  
  results <- rbind(results, data.frame(
    Variable = v,
    
    ADF_Drift_Stat = drift["Statistic"],
    ADF_Drift_Reject = as.logical(drift["Reject"]),
    
    ADF_Trend_Stat = trend["Statistic"],
    ADF_Trend_Reject = as.logical(trend["Reject"]),
    
    Diff_ADF_Reject = as.logical(diff_test["Reject"]),
    
    ZA_Statistic = za_stat,
    ZA_Critical_5pct = za_cv,
    ZA_Reject = break_reject,
    
    Conclusion = conclusion,
    row.names = NULL
  ))
}

# Round numerical results
numeric_cols <- sapply(results, is.numeric)
results[numeric_cols] <- round(results[numeric_cols], 4)

# Display results
print(results, row.names = FALSE)




library(urca)

check_adf_diagnostics <- function(x) {
  
  fit <- ur.df(
    na.omit(x),
    type = "trend",
    lags = 12,
    selectlags = "BIC"
  )
  
  print(summary(fit))
  
  # Check residual autocorrelation
  print(Box.test(
    residuals(fit@testreg),
    lag = 12,
    type = "Ljung-Box"
  ))
}

# Rubber
check_adf_diagnostics(rt$Ln_Rubber_SA)

# Tea
check_adf_diagnostics(rt$Ln_Tea_SA)

# Base Metal
check_adf_diagnostics(rt$Ln_Base_Metal_SA)

# REER
check_adf_diagnostics(rt$Ln_REER)














# Exchange Rate
check_adf_diagnostics(rt$Ln_Exchange_Rate)

# IGARCH Volatility
check_adf_diagnostics(rt$IGARCH_Volatility)

# Structural break test - Exchange Rate
za_er <- ur.za(
  na.omit(rt$Ln_Exchange_Rate),
  model = "both",
  lag = 2
)
summary(za_er)

# Structural break test - Volatility
za_vol <- ur.za(
  na.omit(rt$IGARCH_Volatility),
  model = "both",
  lag = 2
)
summary(za_vol)






# Exchange rate break
er_dates <- rt$Month[!is.na(rt$Ln_Exchange_Rate)]
er_dates[za_er@bpoint]

# Volatility break
vol_dates <- rt$Month[!is.na(rt$IGARCH_Volatility)]
vol_dates[za_vol@bpoint]





#Creating dummy variable
# Exchange rate structural break
rt$ER_Break <- ifelse(
  rt$Month >= "2022-02", 1, 0
)

# Volatility structural break
rt$VOL_Break <- ifelse(
  rt$Month >= "2022-03", 1, 0
)

# Check
table(rt$ER_Break)
table(rt$VOL_Break)






library(urca)

# Load final dataset
rt <- read.csv(
  "data/X13_Seasonally_Adjusted_Dataset.csv"
)

# Sort by month
rt <- rt[order(rt$Month), ]

# Extract volatility and corresponding dates
valid <- is.finite(rt$IGARCH_Volatility)

vol <- as.numeric(rt$IGARCH_Volatility[valid])
dates <- as.Date(paste0(rt$Month[valid], "-01"))

# Verify monthly continuity
stopifnot(
  !anyNA(dates),
  !anyDuplicated(dates),
  identical(dates,
            seq(dates[1], by = "month",
                length.out = length(dates)))
)

length(vol)



# Zivot-Andrews Test
za_vol <- ur.za(
  vol,
  model = "both",
  lag = 2
)

# Full results
summary(za_vol)

# Test statistic
za_vol@teststat

# Critical values
za_vol@cval

# Structural break date
dates[za_vol@bpoint]




# Different lag orders
lags <- c(1, 2, 3, 6, 12)

results <- data.frame()

for (k in lags) {
  
  fit <- ur.za(
    vol,
    model = "both",
    lag = k
  )
  
  stat <- as.numeric(fit@teststat)
  cv <- as.numeric(fit@cval[2])
  
  conclusion <- ifelse(
    stat < cv,
    "Reject Unit Root",
    "Cannot Reject Unit Root"
  )
  
  results <- rbind(
    results,
    data.frame(
      Lag = k,
      Statistic = round(stat, 4),
      Critical_5pct = cv,
      Break_Date = as.character(dates[fit@bpoint]),
      Conclusion = conclusion
    )
  )
}

print(results, row.names = FALSE)




models <- c("intercept", "trend", "both")

break_results <- data.frame()

for (m in models) {
  
  fit <- ur.za(
    vol,
    model = m,
    lag = 2
  )
  
  stat <- as.numeric(fit@teststat)
  cv <- as.numeric(fit@cval[2])
  
  break_results <- rbind(
    break_results,
    data.frame(
      Model = m,
      Statistic = round(stat, 4),
      Critical_5pct = cv,
      Break_Date = as.character(dates[fit@bpoint]),
      Conclusion = ifelse(
        stat < cv,
        "Reject Unit Root",
        "Cannot Reject Unit Root"
      )
    )
  )
}

print(break_results, row.names = FALSE)








plot(
  dates, vol,
  type = "l",
  col = "blue",
  lwd = 2,
  main = "IGARCH Volatility with Structural Break",
  xlab = "Year",
  ylab = "IGARCH Volatility (%)"
)

abline(
  v = as.Date("2022-03-01"),
  col = "red",
  lty = 2,
  lwd = 2
)

legend(
  "topleft",
  legend = c("IGARCH Volatility", "March 2022 Break"),
  col = c("blue", "red"),
  lty = c(1, 2),
  lwd = 2
)



write.csv(
  results,
  "data/IGARCH_ZA_Lag_Results.csv",
  row.names = FALSE
)

write.csv(
  break_results,
  "data/IGARCH_ZA_Break_Results.csv",
  row.names = FALSE
)





# Sort dataset
rt <- rt[order(rt$Month), ]

# Time trend
rt$Trend <- seq_len(nrow(rt))

# Structural break date
break_date <- "2022-03"

# Intercept shift dummy
rt$Break_Dummy <- as.integer(
  rt$Month >= break_date
)

# Trend shift after break
break_index <- match(break_date, rt$Month)

rt$Break_Trend <- pmax(
  0, rt$Trend - break_index + 1
)

# View
tail(rt[, c("Month", "Break_Dummy", "Break_Trend")])



rt[rt$Month %in% c(
  "2022-02", "2022-03", "2022-04", "2025-12"
), c("Month", "Break_Dummy", "Break_Trend")]





# Remove missing volatility observations
vol_data <- rt[!is.na(rt$IGARCH_Volatility), ]

# Fit deterministic break model
break_model <- lm(
  IGARCH_Volatility ~ Trend + Break_Dummy + Break_Trend,
  data = vol_data
)

# Model results
summary(break_model)

# Extract detrended, break-adjusted residuals
vol_data$Adjusted_Residual <- residuals(break_model)

# Plot
plot(vol_data$Adjusted_Residual,
     type = "l",
     col = "blue",
     main = "IGARCH Volatility - Break Adjusted Residuals",
     xlab = "Month",
     ylab = "Residual")

abline(h = 0, col = "red", lty = 2)












# Residuals
e <- residuals(break_model)

# Ljung-Box Test
Box.test(e, lag = 12, type = "Ljung-Box")

# Plot actual and fitted volatility
plot(vol_data$IGARCH_Volatility,
     type = "l",
     col = "blue",
     main = "IGARCH Volatility: Actual vs Fitted",
     xlab = "Month",
     ylab = "Volatility (%)")

lines(fitted(break_model),
      col = "red", lwd = 2)

legend("topright",
       legend = c("Actual", "Break-adjusted fitted"),
       col = c("blue", "red"),
       lty = 1)








# Sort dataset
rt <- rt[order(rt$Month), ]

# Create break variables if not already present
rt$Trend <- seq_len(nrow(rt))

rt$Break_Dummy <- as.integer(
  rt$Month >= "2022-03"
)

break_index <- match("2022-03", rt$Month)

rt$Break_Trend <- pmax(
  0, rt$Trend - break_index + 1
)

# Save updated dataset
write.csv(
  rt,
  "data/Updated_Dataset_With_Breaks.csv",
  row.names = FALSE
)

cat("Updated dataset saved successfully!")













library(urca)
library(tseries)

# Variables
variables <- c(
  "Ln_Apparel_SA",
  "Ln_Tea_SA",
  "Ln_Rubber_SA",
  "Ln_Engineering_SA",
  "Ln_Food_SA",
  "Ln_Base_Metal_SA",
  "Ln_Wood_SA",
  "Ln_IIP_SA",
  "Ln_Exchange_Rate",
  "Ln_REER",
  "IGARCH_Volatility"
)

# Sort data
rt <- rt[order(rt$Month), ]

# ADF test function
adf_test <- function(x, model) {
  
  fit <- ur.df(
    x,
    type = model,
    lags = 12,
    selectlags = "BIC"
  )
  
  stat <- as.numeric(fit@teststat[1, 1])
  cv <- as.numeric(fit@cval[1, "5pct"])
  
  stat < cv
}

# Zivot-Andrews test function
za_test <- function(x, model) {
  
  fit <- ur.za(
    x,
    model = model,
    lag = 2
  )
  
  as.numeric(fit@teststat) <
    as.numeric(fit@cval[2])
}

# Create results table
results <- data.frame()

for (v in variables) {
  
  x <- as.numeric(rt[[v]])
  x <- x[is.finite(x)]
  
  # ADF at level
  adf_drift <- adf_test(x, "drift")
  adf_trend <- adf_test(x, "trend")
  
  # PP Test
  pp_p <- suppressWarnings(
    pp.test(x)$p.value
  )
  
  # KPSS Test
  kpss_type <- if (v == "IGARCH_Volatility") {
    "Level"
  } else {
    "Trend"
  }
  
  kpss_p <- suppressWarnings(
    kpss.test(x, null = kpss_type)$p.value
  )
  
  # First Difference ADF
  diff_adf <- adf_test(diff(x), "drift")
  
  # Structural break tests
  za_intercept <- za_test(x, "intercept")
  za_trend <- za_test(x, "trend")
  za_both <- za_test(x, "both")
  
  results <- rbind(
    results,
    data.frame(
      Variable = v,
      ADF_Drift = adf_drift,
      ADF_Trend = adf_trend,
      PP_p = pp_p,
      KPSS_p = kpss_p,
      Diff_ADF = diff_adf,
      ZA_Intercept = za_intercept,
      ZA_Trend = za_trend,
      ZA_Both = za_both
    )
  )
}

print(results, row.names = FALSE)





classify_series <- function(drift, trend, pp,
                            kpss, diff_adf,
                            za_int, za_trend, za_both) {
  
  pp_reject <- pp < 0.05
  kpss_accept <- kpss >= 0.05
  
  # Consistent level-stationarity evidence
  if (drift && trend &&
      pp_reject && kpss_accept) {
    
    return("I(0) evidence")
  }
  
  # Trend-stationary evidence
  if (trend && pp_reject &&
      kpss_accept) {
    
    return("Trend-stationary candidate")
  }
  
  # Conventional I(1) evidence versus break evidence
  if (!drift && !trend &&
      !pp_reject && !kpss_accept &&
      diff_adf && za_both) {
    
    return("I(1) vs Break-stationary conflict")
  }
  
  # Consistent I(1) evidence
  if (!drift && !trend &&
      !pp_reject && !kpss_accept &&
      diff_adf && !za_both) {
    
    return("I(1) evidence")
  }
  
  # Structural break sensitivity
  if (za_both) {
    
    return("Break-stationary candidate / Mixed")
  }
  
  return("Mixed evidence")
}

results$Classification <- mapply(
  classify_series,
  results$ADF_Drift,
  results$ADF_Trend,
  results$PP_p,
  results$KPSS_p,
  results$Diff_ADF,
  results$ZA_Intercept,
  results$ZA_Trend,
  results$ZA_Both
)

# Special caution for estimated IGARCH volatility
results$Classification[
  results$Variable == "IGARCH_Volatility"
] <- "Break-sensitive IGARCH volatility - I(0) unconfirmed"

# Final summary
final_classification <- results[
  , c("Variable", "Classification")
]

print(final_classification, row.names = FALSE)








classify_series <- function(drift, trend, pp,
                            kpss, diff_adf,
                            za_int, za_trend, za_both) {
  
  pp_reject <- pp < 0.05
  kpss_accept <- kpss >= 0.05
  
  # Consistent level-stationarity evidence
  if (drift && trend &&
      pp_reject && kpss_accept) {
    
    return("I(0) evidence")
  }
  
  # Trend-stationary evidence
  if (trend && pp_reject &&
      kpss_accept) {
    
    return("Trend-stationary candidate")
  }
  
  # Conventional I(1) evidence versus break evidence
  if (!drift && !trend &&
      !pp_reject && !kpss_accept &&
      diff_adf && za_both) {
    
    return("I(1) vs Break-stationary conflict")
  }
  
  # Consistent I(1) evidence
  if (!drift && !trend &&
      !pp_reject && !kpss_accept &&
      diff_adf && !za_both) {
    
    return("I(1) evidence")
  }
  
  # Structural break sensitivity
  if (za_both) {
    
    return("Break-stationary candidate / Mixed")
  }
  
  return("Mixed evidence")
}

results$Classification <- mapply(
  classify_series,
  results$ADF_Drift,
  results$ADF_Trend,
  results$PP_p,
  results$KPSS_p,
  results$Diff_ADF,
  results$ZA_Intercept,
  results$ZA_Trend,
  results$ZA_Both
)

# Special caution for estimated IGARCH volatility
results$Classification[
  results$Variable == "IGARCH_Volatility"
] <- "Break-sensitive IGARCH volatility - I(0) unconfirmed"

# Final summary
final_classification <- results[
  , c("Variable", "Classification")
]

print(final_classification, row.names = FALSE)






# Save stationarity classification
write.csv(
  results,
  "data/Final_Stationarity_Classification.csv",
  row.names = FALSE
)

cat("Stationarity classification saved successfully!")







# Sort dataset
rt <- rt[order(rt$Month), ]

# Variables retained at level
level_vars <- c(
  "Ln_Apparel_SA",
  "Ln_Engineering_SA",
  "Ln_Wood_SA",
  "Ln_IIP_SA"
)

# Variables differenced for working dataset
diff_vars <- c(
  "Ln_Tea_SA",
  "Ln_Rubber_SA",
  "Ln_Food_SA",
  "Ln_Base_Metal_SA",
  "Ln_Exchange_Rate",
  "Ln_REER",
  "IGARCH_Volatility"
)

# Create working dataset
stationary_data <- data.frame(Month = rt$Month)

# Retain level variables
for (v in level_vars) {
  stationary_data[[v]] <- as.numeric(rt[[v]])
}

# First differences
for (v in diff_vars) {
  stationary_data[[paste0("D_", v)]] <- c(
    NA_real_,
    diff(as.numeric(rt[[v]]))
  )
}

# Structural break control
stationary_data$Break_Dummy <- as.integer(
  rt$Month >= "2022-03"
)

# Remove initial missing observations
stationary_data <- na.omit(stationary_data)

# Check
dim(stationary_data)

# Save
write.csv(
  stationary_data,
  "data/Stationary_Working_Dataset.csv",
  row.names = FALSE
)

cat("Stationary working dataset saved successfully!")











# ==========================================
# FINAL RESEARCH DATASET
# ==========================================

# 1. Load seasonally adjusted dataset
folder <- "data/data_final"

rt <- read.csv(
  file.path(folder, "X13_Seasonally_Adjusted_Dataset.csv")
)

# 2. Sort by month
rt$Month <- as.character(rt$Month)
rt <- rt[order(rt$Month), ]
rownames(rt) <- NULL

# 3. Select research variables
variables <- c(
  "Ln_Apparel_SA",
  "Ln_Tea_SA",
  "Ln_Rubber_SA",
  "Ln_Engineering_SA",
  "Ln_Food_SA",
  "Ln_Base_Metal_SA",
  "Ln_Wood_SA",
  "Ln_IIP_SA",
  "Ln_Exchange_Rate",
  "Ln_REER",
  "IGARCH_Volatility"
)

# Verify columns exist
stopifnot(all(variables %in% names(rt)))

# 4. Create final master dataset
final_data <- rt[, c("Month", variables)]

# Convert variables to numeric
for (v in variables) {
  final_data[[v]] <- as.numeric(final_data[[v]])
}

# 5. Create first differences
for (v in variables) {
  final_data[[paste0("D_", v)]] <- c(
    NA_real_,
    diff(final_data[[v]])
  )
}

# 6. Time trend
final_data$Trend <- seq_len(nrow(final_data))

# 7. Exchange Rate break - February 2022
er_index <- match("2022-02", final_data$Month)
stopifnot(!is.na(er_index))

final_data$ER_Break_Dummy <- as.integer(
  final_data$Month >= "2022-02"
)

final_data$ER_Break_Trend <- pmax(
  0, final_data$Trend - er_index + 1
)

# 8. IGARCH Volatility break - March 2022
vol_index <- match("2022-03", final_data$Month)
stopifnot(!is.na(vol_index))

final_data$VOL_Break_Dummy <- as.integer(
  final_data$Month >= "2022-03"
)

final_data$VOL_Break_Trend <- pmax(
  0, final_data$Trend - vol_index + 1
)

# 9. Save final master dataset
write.csv(
  final_data,
  file.path(folder, "Final_Modeling_Dataset.csv"),
  row.names = FALSE,
  na = ""
)

cat("Final Modeling Dataset Saved!\n")
cat("Rows:", nrow(final_data), "\n")
cat("Columns:", ncol(final_data), "\n")






# ==========================================
# STATIONARY SHORT-RUN WORKING DATASET
# ==========================================

# 1. Variables retained at level
level_vars <- c(
  "Ln_Apparel_SA",
  "Ln_Engineering_SA",
  "Ln_Wood_SA",
  "Ln_IIP_SA"
)

# 2. Variables used as first differences
diff_vars <- c(
  "Ln_Tea_SA",
  "Ln_Rubber_SA",
  "Ln_Food_SA",
  "Ln_Base_Metal_SA",
  "Ln_Exchange_Rate",
  "Ln_REER",
  "IGARCH_Volatility"
)

# 3. Create short-run dataset
stationary_data <- data.frame(
  Month = final_data$Month
)

# Retain selected variables at level
for (v in level_vars) {
  stationary_data[[v]] <- final_data[[v]]
}

# Add first differences
for (v in diff_vars) {
  stationary_data[[paste0("D_", v)]] <-
    final_data[[paste0("D_", v)]]
}

# 4. Add structural break controls
stationary_data$Trend <- final_data$Trend

stationary_data$ER_Break_Dummy <-
  final_data$ER_Break_Dummy

stationary_data$ER_Break_Trend <-
  final_data$ER_Break_Trend

stationary_data$VOL_Break_Dummy <-
  final_data$VOL_Break_Dummy

stationary_data$VOL_Break_Trend <-
  final_data$VOL_Break_Trend

# 5. Remove rows with missing transformations
stationary_data <- na.omit(stationary_data)
rownames(stationary_data) <- NULL

# 6. Save working dataset
write.csv(
  stationary_data,
  file.path(folder, "Final_Stationary_Working_Dataset.csv"),
  row.names = FALSE
)

cat("Stationary Working Dataset Saved!\n")
cat("Rows:", nrow(stationary_data), "\n")
cat("Columns:", ncol(stationary_data), "\n")



# Reload datasets
master_check <- read.csv(
  file.path(folder, "Final_Modeling_Dataset.csv")
)

stationary_check <- read.csv(
  file.path(folder, "Final_Stationary_Working_Dataset.csv")
)

# Check dimensions
dim(master_check)
dim(stationary_check)

# Check missing values
colSums(is.na(master_check))
colSums(is.na(stationary_check))

# Check date range
range(master_check$Month)
range(stationary_check$Month)





ty <- read.csv("data/IGARCH_Working_Dataset_New.csv")
head(ty)
plot(ty$ER_Volatility,type = "l",col="darkgreen")
adf.test(na.omit(diff(ty$ER_Volatility)))
kpss.test(na.omit(diff(ty$ER_Volatility)))
pp.test(na.omit(diff(ty$ER_Volatility)))



all.equal(
  ty$ER_Volatility,
  ty$IGARCH_Primary
)
