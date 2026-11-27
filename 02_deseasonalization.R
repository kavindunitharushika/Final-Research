data <- read.csv("data/data.csv")
head(data)


library(sandwich)

# 2. Correct Date conversion using Month column
dates <- as.Date(paste0(rt$Month, "-01"),
                 format = "%Y-%m-%d")

# Sort chronologically
ord <- order(dates)
rt <- rt[ord, ]
dates <- dates[ord]

# Verify dates
print(range(dates))
print(table(format(dates, "%m")))

if (anyNA(dates) ||
    anyDuplicated(dates) ||
    !identical(dates,
               seq(dates[1], by = "month", length.out = length(dates)))) {
  stop("Invalid, missing or duplicate months")
}

# 3. Select logged variables and volatility
variables <- grep("^Ln_", names(rt), value = TRUE)

variables <- variables[!grepl("_SA$", variables)]

variables <- c(variables, "IGARCH_Volatility")

# 4. Seasonality checking function
check_seasonality <- function(variable) {
  
  y <- as.numeric(rt[[variable]])
  
  # Remove missing observations
  valid <- which(is.finite(y))
  
  if (length(valid) < 36 || any(diff(valid) != 1)) {
    stop(paste("Insufficient or interrupted data:", variable))
  }
  
  y <- y[valid]
  d <- dates[valid]
  
  # Monthly time series
  x <- ts(
    y,
    start = c(as.integer(format(d[1], "%Y")),
              as.integer(format(d[1], "%m"))),
    frequency = 12
  )
  
  # STL decomposition
  fit_stl <- stl(x, s.window = "periodic", robust = TRUE)
  
  S <- fit_stl$time.series[, "seasonal"]
  R <- fit_stl$time.series[, "remainder"]
  
  strength <- max(0, min(1,
                         1 - var(R) / var(S + R)
  ))
  
  # Monthly dummy regression
  dat <- data.frame(
    y = y,
    trend = seq_along(y),
    month = factor(format(d, "%m"))
  )
  
  fit <- lm(y ~ trend + month, data = dat)
  
  # HAC robust covariance
  V <- NeweyWest(fit, lag = 12, prewhite = FALSE)
  
  ids <- grep("^month", names(coef(fit)))
  
  b <- coef(fit)[ids]
  W <- V[ids, ids, drop = FALSE]
  
  statistic <- as.numeric(t(b) %*% solve(W, b))
  
  p_value <- pchisq(
    statistic,
    df = length(b),
    lower.tail = FALSE
  )
  
  data.frame(
    Variable = variable,
    Seasonal_Strength = round(strength, 4),
    P_Value = round(p_value, 4),
    Conclusion = ifelse(
      p_value < 0.05,
      "Evidence of Seasonality",
      "No Significant Seasonality"
    )
  )
}

# 5. Apply to all variables
results <- do.call(
  rbind,
  lapply(variables, check_seasonality)
)

# 6. Display results
print(results, row.names = FALSE)

# 7. Save results
write.csv(
  results,
  "Seasonality_Check_Results.csv",
  row.names = FALSE
)






library(seasonal)

# Variables requiring seasonal adjustment
sa_variables <- c(
  "Ln_IIP",
  "Ln_Apparel",
  "Ln_Tea",
  "Ln_Rubber",
  "Ln_Engineering",
  "Ln_Food",
  "Ln_Base_Metal",
  "Ln_Wood"
)

# Check X-13 installation
checkX13()

# Store fitted models
sa_models <- list()
failed <- character(0)

# Perform seasonal adjustment
for (variable in sa_variables) {
  
  cat("\nAdjusting:", variable, "\n")
  
  x <- ts(
    as.numeric(rt[[variable]]),
    start = c(
      as.integer(format(dates[1], "%Y")),
      as.integer(format(dates[1], "%m"))
    ),
    frequency = 12
  )
  
  if (anyNA(x)) {
    stop(paste("Missing data in", variable))
  }
  
  model <- tryCatch(
    seas(
      x,
      transform.function = "none",
      regression.aictest = "td",
      seats.noadmiss = "yes"
    ),
    error = function(e) {
      cat("Adjustment failed:", conditionMessage(e), "\n")
      NULL
    }
  )
  
  if (is.null(model)) {
    failed <- c(failed, variable)
    next
  }
  
  adjusted <- as.numeric(final(model))
  
  if (length(adjusted) != nrow(rt) ||
      any(!is.finite(adjusted))) {
    failed <- c(failed, variable)
    next
  }
  
  rt[[paste0(variable, "_SA")]] <- adjusted
  
  sa_models[[variable]] <- model
  
  cat("Successfully adjusted:", variable, "\n")
}

# Check failures before saving
if (length(failed) > 0) {
  cat("Variables needing review:",
      paste(failed, collapse = ", "), "\n")
} else {
  write.csv(
    rt,
    "X13_Seasonally_Adjusted_Dataset.csv",
    row.names = FALSE
  )
  
  saveRDS(sa_models, "X13_Fitted_Models.rds")
  
  cat("All 8 variables adjusted and saved.\n")
}

