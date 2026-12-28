library(dplyr)
library(tidyr)

setwd("C:/Investment Management")

fix_decimal <- function(x) {
  x <- as.character(x)
  n_dots <- nchar(x) - nchar(gsub(".", "", x, fixed = TRUE))
  multi <- !is.na(n_dots) & n_dots > 1
  x[multi] <- paste0(sub("\\..*$", "", x[multi]), ".",
                     gsub(".", "", sub("^[^.]*\\.", "", x[multi]), fixed = TRUE))
  x
}

n_months <- 11 * 12

selected_tickers <- c("UYM", "INOD", "PCM", "IPAR", "IBP", "WEN", "BLK", "HBM",
                      "VIRC", "GE", "MNDO", "CNA", "RMCF", "RMTI", "SILC", "ESCA",
                      "HBAN", "LOAN", "REMX", "WDAY")

data <- read.csv("stockmarket_dataset.csv", sep = ";", stringsAsFactors = FALSE) %>%
  mutate(
    year  = as.integer(year),
    month = as.integer(month),
    ret   = as.numeric(fix_decimal(ret))
  ) %>%
  filter(year >= 2015, year <= 2025, ticker %in% selected_tickers)

check <- data %>%
  filter(!is.na(ret)) %>%
  group_by(ticker) %>%
  summarise(n_rows = n(), n_ym = n_distinct(year, month), .groups = "drop")

if (nrow(check) != length(selected_tickers) ||
    any(check$n_rows != n_months) || any(check$n_ym != n_months)) {
  stop("Each of the 20 stocks must have exactly ", n_months, " valid monthly returns.")
}

stock_wide <- data %>%
  select(year, month, ticker, ret) %>%
  pivot_wider(names_from = ticker, values_from = ret) %>%
  select(year, month, all_of(selected_tickers)) %>%
  arrange(year, month)

ff_lines <- readLines("French and Fama 5 factors.csv", warn = FALSE)
ff_lines <- ff_lines[grepl("^\\s*[0-9]{6}\\s*;", ff_lines)]

ff <- read.table(text = ff_lines, sep = ";", header = FALSE, strip.white = TRUE,
                 col.names = c("yyyymm", "Mkt_RF", "SMB", "HML", "RMW", "CMA", "RF"),
                 colClasses = c("character", rep("numeric", 6))) %>%
  mutate(
    year  = as.integer(substr(yyyymm, 1, 4)),
    month = as.integer(substr(yyyymm, 5, 6))
  ) %>%
  filter(year >= 2015, year <= 2025) %>%
  mutate(across(c(Mkt_RF, SMB, HML, RMW, CMA, RF), ~ .x / 100)) %>%
  select(year, month, Mkt_RF, SMB, HML, RMW, CMA, RF)

if (nrow(ff) != n_months || anyNA(ff)) {
  stop("Fama-French data does not cover January 2015 to December 2025 completely.")
}

week5_data <- stock_wide %>%
  inner_join(ff, by = c("year", "month")) %>%
  mutate(date = as.Date(sprintf("%d-%02d-01", year, month))) %>%
  relocate(date) %>%
  arrange(date)

if (nrow(week5_data) != n_months || anyNA(week5_data)) {
  stop("Merged data is incomplete.")
}

cat("Merged data:", nrow(week5_data), "months x", ncol(week5_data), "columns\n")
cat("Period:", format(min(week5_data$date)), "to", format(max(week5_data$date)), "\n")
print(summary(week5_data[, c("Mkt_RF", "SMB", "HML", "RMW", "CMA", "RF")]))

write.csv(week5_data, "week5_merged_data.csv", row.names = FALSE)