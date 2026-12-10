# stock_functions.R
# Functions to load stock data and compute basic statistics.
# BDA400 Assignment 2 - Technical Analysis using R, Preliminary Stage

library(quantmod)
library(TTR)

# Read stock symbols from portfolio.txt (one symbol per line)
read_portfolio <- function(file = "portfolio.txt") {
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[symbols != ""]
  unique(toupper(symbols))
}

# Import daily prices for every symbol in portfolio.txt using quantmod.
# Returns a named list with one data frame per stock.
load_stock_data <- function(file = "portfolio.txt",
                            from = "2025-01-01", to = "2026-01-01") {
  symbols <- read_portfolio(file)
  stocks  <- list()

  for (sym in symbols) {
    prices <- tryCatch(
      getSymbols(sym, src = "yahoo", from = from, to = to,
                 auto.assign = FALSE),
      error = function(e) {
        warning("Could not download ", sym, ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(prices)) next

    stocks[[sym]] <- data.frame(
      Date     = index(prices),
      Open     = as.numeric(Op(prices)),
      High     = as.numeric(Hi(prices)),
      Low      = as.numeric(Lo(prices)),
      Close    = as.numeric(Cl(prices)),
      Volume   = as.numeric(Vo(prices)),
      Adjusted = as.numeric(Ad(prices))
    )
    message("Loaded ", sym, ": ", nrow(stocks[[sym]]), " trading days")
  }
  if (length(stocks) == 0) {
    stop("No stock data was downloaded. Check your internet connection ",
         "and the symbols in ", file, ".")
  }
  stocks
}

# Mode of closing prices, rounded to the nearest dollar
# (exact prices almost never repeat, so we round first)
calc_mode <- function(x) {
  counts <- table(round(x))
  as.numeric(names(counts)[which.max(counts)])
}

# Simple moving average; NA if there are fewer rows than the window
safe_sma <- function(x, n) {
  if (length(x) < n) return(rep(NA_real_, length(x)))
  SMA(x, n = n)
}

# Statistics for one stock's data frame.
# Returns a list: the data with moving-average columns added, and a
# one-row summary data frame.
calculate_statistics <- function(df, symbol = "") {
  df$SMA_20 <- safe_sma(df$Close, 20)
  df$SMA_50 <- safe_sma(df$Close, 50)
  df$Daily_Return <- c(NA, diff(df$Close) / head(df$Close, -1))

  summary <- data.frame(
    Symbol        = symbol,
    Days          = nrow(df),
    Mean          = round(mean(df$Close), 2),
    Median        = round(median(df$Close), 2),
    Mode          = calc_mode(df$Close),
    Std_Dev       = round(sd(df$Close), 2),
    Min           = round(min(df$Close), 2),
    Max           = round(max(df$Close), 2),
    Last_Close    = round(tail(df$Close, 1), 2),
    SMA_20_Last   = round(tail(df$SMA_20, 1), 2),
    SMA_50_Last   = round(tail(df$SMA_50, 1), 2),
    Avg_Return_Pct = round(mean(df$Daily_Return, na.rm = TRUE) * 100, 3)
  )
  list(data = df, summary = summary)
}

# Run calculate_statistics() for every stock.
# Returns the updated data frames and one combined summary table.
calculate_all_statistics <- function(stocks) {
  results <- lapply(names(stocks), function(sym) {
    calculate_statistics(stocks[[sym]], sym)
  })
  names(results) <- names(stocks)
  list(
    data    = lapply(results, `[[`, "data"),
    summary = do.call(rbind, lapply(results, `[[`, "summary"))
  )
}
