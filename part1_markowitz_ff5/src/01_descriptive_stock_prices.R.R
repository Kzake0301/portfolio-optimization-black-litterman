install.packages(c("dplyr", "ggplot2", "tidyr"))
install.packages(c("officer", "flextable"))
library(dplyr)
library(ggplot2)
library(tidyr)
library(officer)
library(flextable)
setwd("C:/Investment Management")
data <- read.csv2("stockmarket_dataset.csv")
data <- data %>% 
  mutate(date = as.Date(date, format = "%d/%m/%Y"),
         price = as.numeric(price),
         ret = as.numeric(ret))
data <- data %>%arrange(ticker, date)
delisted_ticker <- data %>% filter(is.na(ticker) | ticker == "" | is.na(date)) %>% pull(ticker) %>% unique()
completed_data <- data %>% filter(!ticker %in% delisted_ticker) %>%  filter(!is.na(ticker) & ticker != "" & !is.na(date))
View(completed_data)
data1 <-completed_data %>%arrange(ticker, date)
View(data1)
set.seed(123)
unique_tickers <- unique(data1$ticker)
random_tickers <- sample(unique_tickers, 5)
stockselect <- subset(data1, ticker %in% random_tickers)
data5 <- subset(stockselect, select = c(date, ticker, price, company_name, ret))
data5 <- data5 %>% arrange(ticker, date)
head(data5)
View(data5)
print("Panel data structure:")
print(head(data5, 10))
print("Companies in dataset:")
print(unique(data5$ticker))
doc <- read_docx()
doc <- doc %>% body_add_par("Data analysis")
print(doc, target = "report_week2.docx")
doc <- read_docx()
intro_text <- paste0(
  "This report presents a descriptive analysis of ", length(random_tickers),
  " randomly selected stocks (", paste(random_tickers, collapse = ", "),
  ").")
doc <- doc %>% body_add_par("Report Week 2", style = "heading 1") %>% body_add_par(paste("Generated on:", Sys.Date())) %>% body_add_par(intro_text)
price_stats <- data5 %>%
  group_by(ticker) %>%
  summarise(
    n_obs      = sum(!is.na(price)),
    mean_price = mean(price, na.rm = TRUE),
    sd_price   = sd(price, na.rm = TRUE),.groups = "drop") %>% mutate(across(c(mean_price, sd_price), ~ round(.x, 2)))
ft <- flextable(price_stats) %>%
  set_header_labels(
    ticker = "Stock", n_obs = "Months",
    mean_price = "Mean Price", sd_price = "SD Price"
  ) %>% autofit()
highest_price_ticker <- price_stats$ticker[which.max(price_stats$mean_price)]
most_volatile_ticker <- price_stats$ticker[which.max(price_stats$sd_price)]

comment_stats <- paste0(
  "Over the sample period, ", highest_price_ticker,
  " recorded the highest average price among the selected stocks, while ",
  most_volatile_ticker, " exhibited the largest price dispersion (highest standard deviation), ",
  "indicating relatively higher price volatility.")
doc <- doc %>%
  body_add_par("Price statistics by stock", style = "heading 2") %>%
  body_add_flextable(ft) %>%
  body_add_par(comment_stats)
p <- data5 %>%
  ggplot(aes(date, price, color = ticker, group = ticker)) +
  geom_line(linewidth = 0.6, na.rm = TRUE) +
  geom_point(size = 1.8, shape = 16, na.rm = TRUE) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Stock prices over time", x = "Date", y = "Price") +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom") +
  guides(color = guide_legend(override.aes = list(linetype = 1, shape = 16)))
conclusion_text <- paste0(
  "The chart above shows the price evolution of the selected stocks over time. ",
  "Notable trends and co-movements across the series can be observed, ",
  "which will be examined further in the return and risk analysis of this report.")
doc <- doc %>%
  body_add_par("Stock price timeline", style = "heading 2") %>%
  body_add_gg(p, width = 8.5, height = 4.5) %>%  # 'style' here is optional; use only if your template has a "centered" paragraph style
  body_add_par(conclusion_text)
print(doc, target = "report_week2.docx")
