# display_functions.R
# Functions to display the loaded stock data and statistics.
# BDA400 Assignment 2 - Technical Analysis using R, Preliminary Stage

library(quantmod)
library(ggplot2)

# First and last rows of each stock's data frame
display_stock_data <- function(stocks, n = 5) {
  for (sym in names(stocks)) {
    df <- stocks[[sym]][, c("Date", "Open", "High", "Low", "Close",
                            "Volume", "Adjusted")]
    num <- c("Open", "High", "Low", "Close", "Adjusted")
    df[num] <- round(df[num], 2)
    cat("\n=====", sym, "=====",
        format(min(df$Date)), "to", format(max(df$Date)),
        "(", nrow(df), "days )\n")
    cat("First", n, "rows:\n"); print(head(df, n), row.names = FALSE)
    cat("Last", n, "rows:\n");  print(tail(df, n), row.names = FALSE)
  }
}

# Yahoo Finance style quote summary for the last trading day
display_quote_summary <- function(df, symbol) {
  last <- tail(df, 1)
  prev <- df$Close[nrow(df) - 1]
  change <- last$Close - prev
  cat("\n", symbol, " - ", format(last$Date), "\n", sep = "")
  cat(sprintf("  Close           %10.2f  (%+.2f, %+.2f%%)\n",
              last$Close, change, change / prev * 100))
  cat(sprintf("  Previous Close  %10.2f\n", prev))
  cat(sprintf("  Open            %10.2f\n", last$Open))
  cat(sprintf("  Day's Range     %10.2f - %.2f\n", last$Low, last$High))
  cat(sprintf("  52 Week Range   %10.2f - %.2f\n", min(df$Low), max(df$High)))
  cat(sprintf("  Volume          %10s\n", format(last$Volume, big.mark = ",")))
  cat(sprintf("  Avg. Volume     %10s\n",
              format(round(mean(df$Volume)), big.mark = ",")))
}

# Summary statistics table for all stocks
display_statistics <- function(summary_df) {
  cat("\nSummary statistics (closing prices)\n")
  print(summary_df, row.names = FALSE)
}

# Line chart: closing price with 20- and 50-day moving averages
plot_price_ma <- function(df, symbol) {
  long <- rbind(
    data.frame(Date = df$Date, Value = df$Close,  Series = "Close"),
    data.frame(Date = df$Date, Value = df$SMA_20, Series = "SMA 20"),
    data.frame(Date = df$Date, Value = df$SMA_50, Series = "SMA 50")
  )
  ggplot(long, aes(Date, Value, colour = Series)) +
    geom_line(na.rm = TRUE) +
    scale_colour_manual(values = c("Close" = "grey30",
                                   "SMA 20" = "#2E6F9E",
                                   "SMA 50" = "#D9822B")) +
    labs(title = paste(symbol, "closing price and moving averages"),
         x = NULL, y = "Price", colour = NULL) +
    theme_minimal()
}

# Candlestick chart with volume and 20-day SMA (quantmod)
plot_candles <- function(df, symbol) {
  x <- xts::xts(df[, c("Open", "High", "Low", "Close", "Volume")],
                order.by = df$Date)
  chartSeries(x, name = symbol, theme = chartTheme("white"),
              TA = "addVo(); addSMA(n = 20)")
}

# Growth of $100 invested at the start, all stocks on one chart
plot_growth <- function(stocks) {
  growth <- do.call(rbind, lapply(names(stocks), function(sym) {
    df <- stocks[[sym]]
    data.frame(Date = df$Date, Value = 100 * df$Close / df$Close[1],
               Symbol = sym)
  }))
  ggplot(growth, aes(Date, Value, colour = Symbol)) +
    geom_line() +
    labs(title = "Growth of $100 invested on the first trading day",
         x = NULL, y = "Value ($)") +
    theme_minimal()
}
