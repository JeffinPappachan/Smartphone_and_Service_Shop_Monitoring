# ============================================================
# 1_prep_data.R — Prepare Data for LSTM Forecasting (2 features)
# ============================================================

library(tidyverse)
library(lubridate)
library(here)

sales_path <- here("data", "Mobile_Phone_Shop_Sales.csv")

if (!file.exists(sales_path)) stop("❌ Missing dataset.")

df <- read.csv(sales_path)

df <- df %>%
  mutate(
    Selling_Date = as.Date(Selling_Date, format = "%d-%m-%Y"),
    Total_Sale_Value = Selling_Price * Quantity_Sold
  ) %>%
  filter(!is.na(Selling_Date))

# DAILY
daily_sales <- df %>%
  group_by(Selling_Date) %>%
  summarise(Total_Sales = sum(Total_Sale_Value), .groups='drop')

write_csv(daily_sales, here("data", "total_sales_per_day.csv"))

# MONTHLY (with MONTH FEATURE)
monthly_sales <- df %>%
  mutate(YearMonth = floor_date(Selling_Date, "month"),
         Month = month(Selling_Date)) %>%       # <── NEW FEATURE
  group_by(YearMonth, Month) %>%
  summarise(Total_Sales = sum(Total_Sale_Value), .groups='drop')

write_csv(monthly_sales, here("data", "total_sales_per_month.csv"))

cat("✅ Data prep completed with Month feature included.\n")
