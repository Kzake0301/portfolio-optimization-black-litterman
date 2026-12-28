for (pkg in c("ggplot2", "officer", "flextable", "quadprog")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(dplyr)
library(tidyr)
library(ggplot2)
library(officer)
library(flextable)

setwd("C:/Investment Management")

data_file <- "week5_merged_data.csv"
if (!file.exists(data_file)) {
  stop("File not found: ", normalizePath(data_file, mustWork = FALSE),
       "\nRun week5_data_prep.R first or set data_file to the full path.")
}

factors       <- c("Mkt_RF", "SMB", "HML", "RMW", "CMA")
factor_labels <- gsub("_", "-", factors)

week5_data <- read.csv(data_file, stringsAsFactors = FALSE) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

tickers  <- setdiff(names(week5_data), c("date", "year", "month", factors, "RF"))
n_stocks <- length(tickers)

if (n_stocks != 20) stop("Expected 20 stocks but found ", n_stocks, ".")
if (nrow(week5_data) != 132 || anyNA(week5_data)) {
  stop("The merged data must contain 132 complete months.")
}

company_names <- c(
  UYM = "ProShares Trust", INOD = "Innodata Inc", PCM = "PCM Fund Inc",
  IPAR = "Interparfums Inc", IBP = "Installed Building Products", WEN = "Wendy's Co",
  BLK = "BlackRock Inc", HBM = "Hudbay Minerals Inc", VIRC = "Virco Mfg Corp",
  GE = "General Electric Co", MNDO = "MIND C.T.I. Ltd", CNA = "CNA Financial Corp",
  RMCF = "Rocky Mountain Chocolate Factory", RMTI = "Rockwell Medical Inc",
  SILC = "Silicom Ltd", ESCA = "Escalade Inc", HBAN = "Huntington Bancshares Inc",
  LOAN = "Manhattan Bridge Capital Inc", REMX = "VanEck ETF Trust", WDAY = "Workday Inc"
)

stars <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))


w_eq    <- setNames(rep(1 / n_stocks, n_stocks), tickers)
ret_mat <- as.matrix(week5_data[, tickers])

week5_data$Port_EW    <- as.numeric(ret_mat %*% w_eq)
week5_data$Port_EW_ex <- week5_data$Port_EW - week5_data$RF

cat("Equally weighted portfolio: mean monthly return =",
    sprintf("%.3f%%", 100 * mean(week5_data$Port_EW)),
    "| mean monthly excess return =",
    sprintf("%.3f%%", 100 * mean(week5_data$Port_EW_ex)), "\n")


reg <- week5_data %>%
  mutate(ex_port = 100 * Port_EW_ex, across(all_of(factors), ~ 100 * .x)) %>%
  select(date, ex_port, all_of(factors))

m_capm <- lm(ex_port ~ Mkt_RF, data = reg)
m_ff3  <- lm(ex_port ~ Mkt_RF + SMB + HML, data = reg)
m_ff5  <- lm(ex_port ~ Mkt_RF + SMB + HML + RMW + CMA, data = reg)

term_names  <- c("(Intercept)", factors)
term_labels <- c("Alpha (% per month)", factor_labels)

reg_table <- function(models) {
  cols <- lapply(models, function(m) {
    s  <- summary(m)
    cf <- s$coefficients
    coef_rows <- unlist(lapply(term_names, function(t) {
      if (t %in% rownames(cf)) {
        c(sprintf("%.3f%s", cf[t, "Estimate"], stars(cf[t, "Pr(>|t|)"])),
          sprintf("(%.3f)", cf[t, "Std. Error"]))
      } else {
        c("", "")
      }
    }))
    c(coef_rows, sprintf("%.3f", s$r.squared), sprintf("%.3f", s$adj.r.squared),
      as.character(nobs(m)))
  })
  out <- data.frame(
    Variable = c(as.vector(rbind(term_labels, "")), "R-squared", "Adjusted R-squared", "Observations"),
    do.call(cbind, cols),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  rownames(out) <- NULL
  out
}

comp_table <- reg_table(list("CAPM" = m_capm,
                             "Fama-French 3-factor" = m_ff3,
                             "Fama-French 5-factor" = m_ff5))
print(comp_table, row.names = FALSE)

an   <- anova(m_capm, m_ff3, m_ff5)
p_f3 <- an[["Pr(>F)"]][2]
p_f5 <- an[["Pr(>F)"]][3]
cat("F-test, CAPM vs 3-factor: p-value =", sprintf("%.4f", p_f3), "\n")
cat("F-test, 3-factor vs 5-factor: p-value =", sprintf("%.4f", p_f5), "\n")

r2  <- c(summary(m_capm)$r.squared, summary(m_ff3)$r.squared, summary(m_ff5)$r.squared)
adj <- c(summary(m_capm)$adj.r.squared, summary(m_ff3)$adj.r.squared, summary(m_ff5)$adj.r.squared)

fit_comment <- sprintf(
  paste0("The R-squared of the equally weighted portfolio rises from %.1f%% in the CAPM to %.1f%% in the ",
         "three-factor model and %.1f%% in the five-factor model (adjusted R-squared: %.3f, %.3f and %.3f). ",
         "Adding SMB and HML to the CAPM is %s (F-test p-value = %.3f), while adding RMW and CMA to the ",
         "three-factor model is %s (F-test p-value = %.3f)."),
  100 * r2[1], 100 * r2[2], 100 * r2[3], adj[1], adj[2], adj[3],
  ifelse(p_f3 < 0.05, "statistically significant", "not statistically significant"), p_f3,
  ifelse(p_f5 < 0.05, "statistically significant", "not statistically significant"), p_f5
)
cat("\n", fit_comment, "\n\n")


stock_ex <- 100 * (as.matrix(week5_data[, tickers]) - week5_data$RF)

stock_fits <- lapply(tickers, function(tk) {
  lm(y ~ Mkt_RF + SMB + HML + RMW + CMA,
     data = data.frame(y = stock_ex[, tk], reg[, factors]))
})
names(stock_fits) <- tickers

B_all  <- t(sapply(stock_fits, coef))
P_all  <- t(sapply(stock_fits, function(m) summary(m)$coefficients[, "Pr(>|t|)"]))
R2_all <- sapply(stock_fits, function(m) summary(m)$r.squared)

contrib       <- B_all[, factors] * w_eq
port_loadings <- colSums(contrib)

cat("Check - contributions sum to portfolio loadings:",
    isTRUE(all.equal(unname(port_loadings), unname(coef(m_ff5)[factors]))), "\n")

loadings_df <- data.frame(
  Stock   = tickers,
  Company = unname(company_names[tickers]),
  sapply(factors, function(f) sprintf("%.2f%s", B_all[, f], stars(P_all[, f]))),
  sprintf("%.2f", R2_all),
  stringsAsFactors = FALSE, check.names = FALSE
)
names(loadings_df) <- c("Stock", "Company", factor_labels, "R-squared")
rownames(loadings_df) <- NULL
print(loadings_df, row.names = FALSE)

describe_tilt <- function(f, v) {
  switch(f,
         Mkt_RF = if (v > 1) "more aggressive than the market (beta above 1)" else "more defensive than the market (beta below 1)",
         SMB    = if (v > 0) "tilted toward small-cap stocks" else "tilted toward large-cap stocks",
         HML    = if (v > 0) "tilted toward value stocks" else "tilted toward growth stocks",
         RMW    = if (v > 0) "tilted toward robust (high-profitability) firms" else "tilted toward weak (low-profitability) firms",
         CMA    = if (v > 0) "tilted toward conservative-investment firms" else "tilted toward aggressive-investment firms"
  )
}

pv_ff5 <- summary(m_ff5)$coefficients[factors, "Pr(>|t|)"]

drivers_df <- do.call(rbind, lapply(factors, function(f) {
  v   <- port_loadings[[f]]
  sgn <- if (v >= 0) 1 else -1
  top <- head(order(sgn * contrib[, f], decreasing = TRUE), 3)
  data.frame(
    Factor        = gsub("_", "-", f),
    Loading       = sprintf("%.3f", v),
    Significance  = if (pv_ff5[[f]] < 0.05) "significant at 5%" else "not significant at 5%",
    Tilt          = describe_tilt(f, v),
    Contributors  = paste0(tickers[top], " (", sprintf("%+.3f", contrib[top, f]), ")", collapse = ", "),
    stringsAsFactors = FALSE
  )
}))
names(drivers_df) <- c("Factor", "Portfolio loading", "Significance", "Tilt", "Largest contributors (weight x loading)")
rownames(drivers_df) <- NULL
print(drivers_df, row.names = FALSE)

heat_df <- as.data.frame(B_all[, factors]) %>%
  mutate(Stock = rownames(B_all)) %>%
  pivot_longer(all_of(factors), names_to = "Factor", values_to = "Loading") %>%
  mutate(Factor = factor(gsub("_", "-", Factor), levels = factor_labels),
         Stock  = factor(Stock, levels = rev(tickers)))

lim <- max(abs(heat_df$Loading))

p_heat <- ggplot(heat_df, aes(x = Factor, y = Stock, fill = Loading)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", Loading)), size = 3) +
  scale_fill_gradient2(low = "tomato", mid = "white", high = "steelblue",
                       midpoint = 0, limits = c(-lim, lim)) +
  labs(title = "Fama-French five-factor loadings by stock", x = NULL, y = NULL) +
  theme_minimal(base_size = 11)

heat_path <- "factor_loadings_heatmap.png"
ggsave(heat_path, p_heat, width = 6.5, height = 7, dpi = 300)


chosen_name <- "Minimum variance"
max_w       <- 1

target <- c(Mkt_RF = 1.0, SMB = 0.2, HML = 0.3, RMW = 0.3, CMA = 0.2)
lambda <- 0.5

design_choices <- c("Minimum variance", "Maximum Sharpe", "Factor target")
if (!chosen_name %in% design_choices) {
  stop("chosen_name must be one of: ", paste(design_choices, collapse = ", "))
}
if (max_w * n_stocks < 1) stop("max_w is too small: weights cannot sum to one.")

B  <- t(B_all[, factors])
w0 <- unname(w_eq)

mu_ex <- colMeans(stock_ex)
Sigma <- cov(stock_ex)

Amat_box <- cbind(rep(1, n_stocks), diag(n_stocks), -diag(n_stocks))
bvec_box <- c(1, rep(0, n_stocks), rep(-max_w, n_stocks))

clean_w <- function(w) {
  w[w < 1e-6] <- 0
  w <- w / sum(w)
  names(w) <- tickers
  w
}

solve_min_variance <- function() {
  sol <- quadprog::solve.QP(Dmat = 2 * Sigma, dvec = rep(0, n_stocks),
                            Amat = Amat_box, bvec = bvec_box, meq = 1)
  clean_w(sol$solution)
}

solve_max_sharpe <- function() {
  Amat <- cbind(unname(mu_ex), diag(n_stocks), max_w * matrix(1, n_stocks, n_stocks) - diag(n_stocks))
  bvec <- c(1, rep(0, 2 * n_stocks))
  sol  <- quadprog::solve.QP(Dmat = 2 * Sigma, dvec = rep(0, n_stocks),
                             Amat = Amat, bvec = bvec, meq = 1)
  clean_w(sol$solution)
}

solve_factor_target <- function() {
  Dmat <- 2 * (crossprod(B) + lambda * diag(n_stocks))
  dvec <- as.numeric(2 * (t(B) %*% target[factors] + lambda * w0))
  sol  <- quadprog::solve.QP(Dmat = Dmat, dvec = dvec,
                             Amat = Amat_box, bvec = bvec_box, meq = 1)
  clean_w(sol$solution)
}

candidates <- list(
  "Minimum variance" = solve_min_variance(),
  "Maximum Sharpe"   = solve_max_sharpe(),
  "Factor target"    = solve_factor_target()
)

evaluate <- function(w) {
  y   <- as.numeric(stock_ex %*% w)
  fit <- lm(y ~ Mkt_RF + SMB + HML + RMW + CMA, data = data.frame(y = y, reg[, factors]))
  c(coef(fit)[factors], R2 = summary(fit)$r.squared, Mean = mean(y), SD = sd(y),
    Sharpe = mean(y) / sd(y), Stocks = sum(w > 0), EffN = 1 / sum(w^2))
}

all_portfolios <- c(list("Equal-weighted" = w_eq), candidates)
eval_mat       <- sapply(all_portfolios, evaluate)

metric_labels <- c("Mkt-RF loading", "SMB loading", "HML loading", "RMW loading", "CMA loading",
                   "R-squared", "Mean excess return (% per month)", "Std. deviation (% per month)",
                   "Sharpe ratio (annualised)", "Stocks held", "Effective number of stocks")

strategy_df <- data.frame(
  Metric = metric_labels,
  sapply(colnames(eval_mat), function(p) {
    v <- eval_mat[, p]
    c(sprintf("%.2f", v[factors]), sprintf("%.2f", v[["R2"]]), sprintf("%.2f", v[["Mean"]]),
      sprintf("%.2f", v[["SD"]]), sprintf("%.2f", v[["Sharpe"]] * sqrt(12)),
      sprintf("%d", as.integer(v[["Stocks"]])), sprintf("%.1f", v[["EffN"]]))
  }),
  stringsAsFactors = FALSE, check.names = FALSE
)
rownames(strategy_df) <- NULL
print(strategy_df, row.names = FALSE)

w_new <- candidates[[chosen_name]]
cat("Chosen redesign:", chosen_name, "\n")

week5_data$Port_New <- as.numeric(ret_mat %*% w_new)
reg$ex_port_new     <- 100 * (week5_data$Port_New - week5_data$RF)

m_ff5_new <- lm(ex_port_new ~ Mkt_RF + SMB + HML + RMW + CMA, data = reg)

cat("Check - loadings from regression equal weighted stock loadings:",
    isTRUE(all.equal(unname(coef(m_ff5_new)[factors]), as.numeric(B %*% w_new))), "\n")

ord <- order(w_new, decreasing = TRUE)
weights_df <- data.frame(
  Stock              = tickers,
  Company            = unname(company_names[tickers]),
  `Equal-weighted`   = sprintf("%.1f%%", 100 * w_eq),
  `Minimum variance` = sprintf("%.1f%%", 100 * candidates[["Minimum variance"]]),
  `Maximum Sharpe`   = sprintf("%.1f%%", 100 * candidates[["Maximum Sharpe"]]),
  `Factor target`    = sprintf("%.1f%%", 100 * candidates[["Factor target"]]),
  stringsAsFactors = FALSE, check.names = FALSE
)[ord, ]
rownames(weights_df) <- NULL
print(weights_df, row.names = FALSE)

loadings_cmp <- data.frame(
  Factor           = factor_labels,
  `Equal-weighted` = sprintf("%.3f", unname(coef(m_ff5)[factors])),
  Redesigned       = sprintf("%.3f", unname(coef(m_ff5_new)[factors])),
  stringsAsFactors = FALSE, check.names = FALSE
)
print(loadings_cmp, row.names = FALSE)

new_table <- reg_table(list("Equal-weighted (FF5)" = m_ff5, "Redesigned (FF5)" = m_ff5_new))
print(new_table, row.names = FALSE)

cmp_long <- data.frame(
  Factor    = factor(rep(factor_labels, 2), levels = factor_labels),
  Portfolio = rep(c("Equal-weighted", "Redesigned"), each = length(factors)),
  Loading   = c(unname(coef(m_ff5)[factors]), unname(coef(m_ff5_new)[factors]))
)

p_cmp <- ggplot(cmp_long, aes(x = Factor, y = Loading, fill = Portfolio)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c("Equal-weighted" = "grey60", "Redesigned" = "steelblue")) +
  labs(title = paste0("Factor loadings: equal-weighted vs redesigned (", chosen_name, ")"),
       x = NULL, y = "Loading") +
  theme_minimal(base_size = 11)

cmp_path <- "loadings_comparison.png"
ggsave(cmp_path, p_cmp, width = 6.5, height = 4, dpi = 300)


style_ft <- function(df, center_from = NULL) {
  ft <- flextable(df) %>%
    font(fontname = "Calibri", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    align_text_col(align = "left") %>%
    align_nottext_col(align = "right") %>%
    border_remove() %>%
    hline_top(border = fp_border(color = "black", width = 1.5), part = "header") %>%
    hline_bottom(border = fp_border(color = "black", width = 1.0), part = "header") %>%
    hline_bottom(border = fp_border(color = "black", width = 1.5), part = "body") %>%
    set_table_properties(layout = "autofit", align = "center")
  if (!is.null(center_from)) {
    ft <- align(ft, j = center_from:ncol(df), align = "center", part = "all")
  }
  ft
}

intro_text <- sprintf(
  paste0("Monthly data from %s to %s (%d observations). Excess returns are computed with the Fama-French ",
         "monthly risk-free rate (RF). The equally weighted portfolio holds the 20 stocks selected in Week 4 ",
         "with a weight of %.0f%% each, rebalanced monthly."),
  format(min(reg$date), "%B %Y"), format(max(reg$date), "%B %Y"), nrow(reg), 100 / n_stocks
)

table_note <- "Standard errors in parentheses. *** p<0.01, ** p<0.05, * p<0.1. Alpha is expressed in % per month."

cap_text <- if (max_w >= 1) "no cap on individual weights" else sprintf("a cap of %.0f%% per stock", 100 * max_w)

design_text <- switch(chosen_name,
                      "Minimum variance" = sprintf(
                        paste0("The redesigned portfolio is the minimum variance portfolio of the 20 stocks (long-only, %s). ",
                               "It is estimated from the sample covariance matrix of monthly excess returns and is the ",
                               "combination of weights that gives the lowest portfolio volatility. The factor loadings are then ",
                               "re-estimated by regressing its excess returns on the five factors."),
                        cap_text),
                      "Maximum Sharpe" = sprintf(
                        paste0("The redesigned portfolio is the maximum Sharpe ratio (tangency) portfolio of the 20 stocks (long-only, ",
                               "%s). It is estimated from the sample mean and covariance of monthly excess returns ",
                               "and is the combination of weights with the highest in-sample reward per unit of risk. The factor loadings ",
                               "are then re-estimated by regressing its excess returns on the five factors."),
                        cap_text),
                      "Factor target" = sprintf(
                        paste0("Target loadings: Mkt-RF %.2f, SMB %.2f, HML %.2f, RMW %.2f, CMA %.2f. The weights are chosen by quadratic ",
                               "programming to minimise the squared distance between the portfolio loadings and these targets, with a ",
                               "penalty of %.2f on deviations from equal weights, long-only weights summing to one and %s. ",
                               "The loadings are then re-estimated by regressing the redesigned portfolio's excess returns ",
                               "on the five factors."),
                        target[["Mkt_RF"]], target[["SMB"]], target[["HML"]], target[["RMW"]], target[["CMA"]],
                        lambda, cap_text)
)

doc <- read_docx() %>%
  body_add_par("Week 5 Results - Factor Models", style = "heading 1") %>%
  body_add_par(intro_text, style = "Normal") %>%
  body_add_par("Regression results: CAPM, three-factor and five-factor models", style = "heading 2") %>%
  body_add_flextable(autofit(style_ft(comp_table, center_from = 2))) %>%
  body_add_par(table_note, style = "Normal") %>%
  body_add_par(fit_comment, style = "Normal") %>%
  body_add_par("Factor loadings and the stocks driving the tilts", style = "heading 2") %>%
  body_add_flextable(autofit(style_ft(drivers_df))) %>%
  body_add_par("", style = "Normal") %>%
  body_add_img(src = heat_path, width = 5.5, height = 5.9) %>%
  body_add_par("Five-factor loadings of each stock (excess returns, % per month)", style = "heading 2") %>%
  body_add_flextable(autofit(style_ft(loadings_df, center_from = 3))) %>%
  body_add_par("*** p<0.01, ** p<0.05, * p<0.1.", style = "Normal") %>%
  body_add_par(paste0("Redesigned portfolio: ", chosen_name), style = "heading 2") %>%
  body_add_par(design_text, style = "Normal") %>%
  body_add_par("Candidate portfolios compared (in-sample)", style = "heading 2") %>%
  body_add_flextable(autofit(style_ft(strategy_df, center_from = 2))) %>%
  body_add_par("", style = "Normal") %>%
  body_add_flextable(autofit(style_ft(weights_df, center_from = 3))) %>%
  body_add_par("", style = "Normal") %>%
  body_add_flextable(autofit(style_ft(loadings_cmp, center_from = 2))) %>%
  body_add_par("", style = "Normal") %>%
  body_add_img(src = cmp_path, width = 6, height = 3.7) %>%
  body_add_par("Five-factor regressions: equal-weighted vs redesigned portfolio", style = "heading 2") %>%
  body_add_flextable(autofit(style_ft(new_table, center_from = 2))) %>%
  body_add_par(table_note, style = "Normal")

print(doc, target = "Week5_results.docx")
cat("Saved: Week5_results.docx\n")