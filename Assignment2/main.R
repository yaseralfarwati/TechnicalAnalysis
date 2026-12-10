# main.R
# Runs the full Assignment 2 workflow.
# Open TechnicalAnalysis/Assignment2 as the working directory, then run:
#   source("main.R")

# install.packages(c("quantmod", "TTR", "xts", "zoo", "ggplot2"))  # run once

source("R/stock_functions.R")
source("R/display_functions.R")

# 1. Load the data for every symbol in portfolio.txt
stocks <- load_stock_data("portfolio.txt", from = "2025-01-01", to = "2026-01-01")

# 2. Compute statistics
results <- calculate_all_statistics(stocks)

# 3. Display the data
display_stock_data(results$data, n = 5)
for (sym in names(results$data)) display_quote_summary(results$data[[sym]], sym)
display_statistics(results$summary)

# 4. Charts
print(plot_growth(results$data))
for (sym in names(results$data)) {
  print(plot_price_ma(results$data[[sym]], sym))
  plot_candles(results$data[[sym]], sym)
}
