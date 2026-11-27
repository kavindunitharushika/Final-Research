library(ggplot2)
library(tidyr)

df <- read.csv("data/Finalist.csv")

# Convert dates
date_col <- if ("Date" %in% names(df)) "Date" else "Month"

dates <- as.character(df[[date_col]])

dates <- ifelse(
  grepl("^\\d{4}-\\d{2}$", dates),
  paste0(dates, "-01"),
  dates
)

df$Date <- as.Date(
  dates,
  tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%m/%d/%Y")
)

df <- df[order(df$Date), ]

head(df)





sectors <- c(
  "Ln_Apparel_SA",
  "Ln_Tea_SA",
  "Ln_Rubber_SA",
  "Ln_Engineering_SA",
  "Ln_Food_SA",
  "Ln_Base_Metal_SA",
  "Ln_Wood_SA"
)

sector_data <- pivot_longer(
  df,
  cols = all_of(sectors),
  names_to = "Sector",
  values_to = "Log_Exports"
)

p1 <- ggplot(sector_data, aes(x = Date, y = Log_Exports)) +
  geom_line(color = "#06266A", linewidth = 0.6) +
  facet_wrap(~Sector, scales = "free_y", ncol = 2) +
  labs(
    title = "Sectoral Export Trends in Sri Lanka",
    x = "Year",
    y = "Seasonally Adjusted Log Exports"
  ) +
  theme_minimal()

print(p1)

ggsave("Sectoral_Export_Trends.png",
       p1, width = 11, height = 9, dpi = 300)






library(ggplot2)

# Create folder to save plots
dir.create("Macroeconomic_Plots", showWarnings = FALSE)

# Variables
macro_variables <- c(
  "Ln_IIP_SA",
  "Ln_Exchange_Rate",
  "Ln_REER"
)

# Save each plot separately
for (var in macro_variables) {
  
  p <- ggplot(df, aes(x = Date, y = .data[[var]])) +
    geom_line(color = "#06266A", linewidth = 0.8) +
    labs(
      title = paste("Time Series Plot of", var),
      x = "Year",
      y = "Log Value"
    ) +
    theme_minimal(base_size = 13)
  
  # Display plot
  print(p)
  
  # Save plot
  ggsave(
    filename = paste0("Macroeconomic_Plots/", var, ".png"),
    plot = p,
    width = 9,
    height = 5,
    dpi = 300
  )
}





# Create folder
dir.create("Sector_Plots", showWarnings = FALSE)

for (var in sectors) {
  
  p <- ggplot(df, aes(x = Date, y = .data[[var]])) +
    geom_line(color = "#06266A", linewidth = 0.8) +
    labs(
      title = paste("Time Series Plot of", var),
      x = "Year",
      y = "Log Exports"
    ) +
    theme_minimal(base_size = 13)
  
  print(p)
  
  ggsave(
    filename = paste0("Sector_Plots/", var, ".png"),
    plot = p,
    width = 9,
    height = 5,
    dpi = 300
  )
}
getwd()
