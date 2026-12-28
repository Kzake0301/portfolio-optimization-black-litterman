library(dplyr)

setwd("C:/Investment Management")
data <- read.csv("stockmarket_dataset.csv", sep = ";", stringsAsFactors = FALSE)
fix_decimal <- function(x) {
  x <- as.character(x)
  n_dots <- nchar(x) - nchar(gsub(".", "", x, fixed = TRUE))
  multi <- !is.na(n_dots) & n_dots > 1
  x[multi] <- paste0(sub("\\..*$", "", x[multi]), ".",
                     gsub(".", "", sub("^[^.]*\\.", "", x[multi]), fixed = TRUE))
  x
}

data <- data %>%
  mutate(
    year  = as.integer(year),
    month = as.integer(month),
    price = as.numeric(fix_decimal(price)),
    ret   = as.numeric(fix_decimal(ret))
  ) %>%
  filter(year >= 2015, year <= 2025)

n_months <- 11 * 12

obs_by_stock <- data %>%
  filter(!is.na(ret)) %>%
  group_by(PERMNO) %>%
  summarise(n_obs = n_distinct(year, month), .groups = "drop")

complete_stocks <- obs_by_stock %>%
  filter(n_obs == n_months) %>%
  pull(PERMNO)

cat("Number of stocks with complete data:", length(complete_stocks), "\n")


selected_tickers <- c("UYM", "INOD", "PCM", "IPAR", "IBP", "WEN", "BLK", "HBM",
                      "VIRC", "GE", "MNDO", "CNA", "RMCF", "RMTI", "SILC", "ESCA",
                      "HBAN", "LOAN", "REMX", "WDAY")

ticker_permno <- data %>%
  filter(ticker %in% selected_tickers) %>%
  distinct(ticker, PERMNO)

missing_tickers <- setdiff(selected_tickers, ticker_permno$ticker)
if (length(missing_tickers) > 0) {
  stop("Tickers not found in data: ", paste(missing_tickers, collapse = ", "))}

if (any(duplicated(ticker_permno$ticker))) {
  stop("Tickers matched to multiple PERMNOs: ",
       paste(ticker_permno$ticker[duplicated(ticker_permno$ticker)], collapse = ", "))}

incomplete <- ticker_permno %>%
  left_join(obs_by_stock, by = "PERMNO") %>%
  mutate(n_obs = ifelse(is.na(n_obs), 0L, n_obs)) %>%
  filter(n_obs < n_months)
if (nrow(incomplete) > 0) {
  stop("Tickers with incomplete data for 2015-2025: ",
       paste0(incomplete$ticker, " (", incomplete$n_obs, "/", n_months, " months)",
              collapse = ", "))}

selected_stocks <- ticker_permno$PERMNO


data20 <- data %>%
  filter(PERMNO %in% selected_stocks) %>%
  arrange(PERMNO, year, month)


length(unique(data20$PERMNO))
table(data20$PERMNO)
sum(is.na(data20$ret))
unique(data20[, c("PERMNO", "ticker")])

install.packages("fPortfolio")
library(fPortfolio)
library(dplyr)
library(tidyr)
library(officer)
library(flextable)

tick_map <- data20 %>%
  arrange(PERMNO, year, month) %>%
  group_by(PERMNO) %>%
  summarise(ticker = last(ticker), .groups = "drop")

ret_wide <- data20 %>%
  select(PERMNO, year, month, ret) %>%
  left_join(tick_map, by = "PERMNO") %>%
  mutate(date = as.Date(sprintf("%d-%02d-01", year, month))) %>%
  select(date, ticker, ret) %>%
  pivot_wider(names_from = ticker, values_from = ret) %>%
  arrange(date)

returns <- timeSeries(as.matrix(ret_wide[, -1]),
                      charvec = as.character(ret_wide$date))
colnames(returns) <- colnames(ret_wide)[-1]


rf_annual  <- 0.0520
rf_monthly <- rf_annual / 12

spec <- portfolioSpec()
setRiskFreeRate(spec) <- rf_monthly
setSolver(spec)       <- "solveRquadprog"
setNFrontierPoints(spec) <- 50

constraints <- "LongOnly"

frontier <- portfolioFrontier(returns, spec, constraints)


mvp <- minvariancePortfolio(returns, spec, constraints)
tp  <- tangencyPortfolio(returns, spec, constraints)

stats <- getStatistics(frontier)
mu    <- stats$mean
sigma <- sqrt(diag(stats$Cov))

png("efficient_frontier.png", width = 2600, height = 1500, res = 200)

par(mar = c(5, 5, 4, 15))

frontierPlot(frontier, col = c("black", "grey40"), pch = 19, cex = 0.8,
             title = FALSE)
minvariancePoints(frontier, col = "blue", pch = 19, cex = 2.2)
tangencyPoints(frontier, col = "red", pch = 19, cex = 2.2)
tangencyLines(frontier, col = "darkgreen", lwd = 2)
singleAssetPoints(frontier, col = "darkorange", pch = 19, cex = 1.3)
text(sigma, mu, labels = names(mu), pos = 3, cex = 0.6, col = "darkorange4")

title(main = "Efficient Frontier of 20 Stocks (Long-only, monthly returns 2015-2025)",
      xlab = "Risk (monthly standard deviation)",
      ylab = "Expected return (monthly mean)")

usr <- par("usr")
legend(x = usr[2] + 0.02 * (usr[2] - usr[1]), y = usr[4],
       xpd = TRUE,
       legend = c("Efficient frontier", "Minimum variance portfolio",
                  "Tangency portfolio", "Capital market line", "Individual stocks"),
       col = c("black", "blue", "red", "darkgreen", "darkorange"),
       pch = c(NA, 19, 19, NA, 19), lty = c(1, NA, NA, 1, NA),
       lwd = c(2, NA, NA, 2, NA), bty = "n", cex = 0.8)

dev.off()

w <- getWeights(tp)
print(w)

tang_table <- data.frame(
  Stock  = names(w),
  Weight = as.numeric(w),
  stringsAsFactors = FALSE
)

tang_table <- tang_table[tang_table$Weight > 1e-4, ]
tang_table <- tang_table[order(tang_table$Weight, decreasing = TRUE), ]
tang_table$`Weight (%)` <- sprintf("%.2f%%", tang_table$Weight * 100)
tang_table <- tang_table[, c("Stock", "Weight (%)")]
rownames(tang_table) <- NULL

print(tang_table)
cat("Total weight:", sum(w), "\n")


doc <- read_docx() %>%
  body_add_par("Week 4 Results", style = "heading 1") %>%
  body_add_par(sprintf("Risk-free rate: %.2f%% per year (%.4f%% per month), US 3-month T-bill, 29 Sep 2026",
                       rf_annual * 100, rf_monthly * 100), style = "Normal") %>%
  body_add_par("Efficient frontier of the 20 stocks (long-only)", style = "heading 2") %>%
  body_add_img("efficient_frontier.png", width = 6.3, height = 3.63) %>%
  body_add_par("Tangency portfolio weights", style = "heading 2") %>%
  body_add_flextable(autofit(flextable(tang_table)))

print(doc, target = "Week4_results.docx")




install.packages("quantmod")
library(quantmod)


spy <- getSymbols("SPY", src = "yahoo", from = "2014-12-01",
                  to = "2026-01-10", auto.assign = FALSE)
mkt_xts <- monthlyReturn(Ad(spy), type = "arithmetic")

mkt <- data.frame(
  date = as.Date(format(index(mkt_xts), "%Y-%m-01")),
  mkt  = as.numeric(mkt_xts)
)
mkt <- mkt[mkt$date >= as.Date("2015-01-01") & mkt$date <= as.Date("2025-12-01"), ]
nrow(mkt)


rf_monthly <- 0.052 / 12

all_data <- merge(as.data.frame(ret_wide), mkt, by = "date")
all_data <- all_data[order(all_data$date), ]
tickers  <- setdiff(colnames(ret_wide), "date")

excess <- all_data
excess[, tickers] <- all_data[, tickers] - rf_monthly
excess$mkt        <- all_data$mkt - rf_monthly


est <- excess[excess$date >= as.Date("2020-01-01"), ]
nrow(est)

capm <- do.call(rbind, lapply(tickers, function(tk) {
  d <- data.frame(y = est[[tk]], x = est$mkt)
  m <- lm(y ~ x, data = d)
  s <- summary(m)$coefficients
  data.frame(
    Stock      = tk,
    Alpha      = s["(Intercept)", "Estimate"],
    Alpha_SE   = s["(Intercept)", "Std. Error"],
    Alpha_t    = s["(Intercept)", "t value"],
    Alpha_p    = s["(Intercept)", "Pr(>|t|)"],
    Beta       = s["x", "Estimate"],
    Beta_SE    = s["x", "Std. Error"],
    R2         = summary(m)$r.squared,
    stringsAsFactors = FALSE
  )
}))


capm_sorted <- capm[order(capm$Beta), ]

png("beta_ranking.png", width = 2000, height = 1500, res = 200)
par(mar = c(5, 6, 4, 2))
bp <- barplot(capm_sorted$Beta, names.arg = capm_sorted$Stock, horiz = TRUE,
              las = 1, col = ifelse(capm_sorted$Beta > 1, "tomato", "steelblue"),
              xlab = "Estimated beta (monthly data, 2020-2025)",
              main = "Stocks Ranked by CAPM Beta", xlim = c(0, max(capm_sorted$Beta) * 1.15))
abline(v = 1, lty = 2, lwd = 2)
text(capm_sorted$Beta, bp, labels = sprintf("%.2f", capm_sorted$Beta), pos = 4, cex = 0.8)
legend("bottomright", legend = c("Beta > 1", "Beta < 1"),
       fill = c("tomato", "steelblue"), bty = "n")
dev.off()


t_crit <- qt(0.975, df = nrow(est) - 2)

alpha_table <- data.frame(
  Stock         = capm$Stock,
  Alpha         = sprintf("%.4f", capm$Alpha),
  `Std. Error`  = sprintf("%.4f", capm$Alpha_SE),
  `t-statistic` = sprintf("%.3f", capm$Alpha_t),
  `p-value`     = sprintf("%.3f", capm$Alpha_p),
  `Significant at 5%` = ifelse(capm$Alpha_p < 0.05, "Yes", "No"),
  check.names = FALSE, stringsAsFactors = FALSE
)
print(alpha_table)

cat("Critical t-value (5%):", round(t_crit, 3), "\n")
cat("Number of statistically significant alphas at 5% level:", sum(capm$Alpha_p < 0.05), "/ 20\n")
print(capm$Stock[capm$Alpha_p < 0.05])


library(officer); library(flextable)
doc <- read_docx(path = "Week4_results.docx")
doc <- body_add_par(doc, "Part 2: CAPM", style = "heading 1")
doc <- body_add_par(doc, "Beta ranking (monthly excess returns, 2020-2025)", style = "heading 2")
doc <- body_add_img(doc, "beta_ranking.png", width = 6, height = 4.5)
doc <- body_add_par(doc, "Alpha estimates from CAPM regressions", style = "heading 2")
doc <- body_add_flextable(doc, autofit(flextable(alpha_table)))
print(doc, target = "Week4_results.docx")