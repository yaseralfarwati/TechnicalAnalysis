# TechnicalAnalysis

Stock technical analysis in R for **BDA400 – Data Science Tools and
Techniques**. Each assignment has its own folder.

| Folder | Assignment |
| --- | --- |
| `Assignment2/` | Technical Analysis using R, Preliminary Stage |

## Assignment 2

- `portfolio.txt` – stock symbols, one per line
- `R/stock_functions.R` – `load_stock_data()` and `calculate_statistics()`
- `R/display_functions.R` – functions to display the data, statistics and charts
- `main.R` – runs everything

### How to run

```r
install.packages(c("quantmod", "TTR", "xts", "zoo", "ggplot2"))
setwd("path/to/TechnicalAnalysis/Assignment2")
source("main.R")
```

Data comes from Yahoo Finance through `quantmod` (January 1 to December 31, 2025).
