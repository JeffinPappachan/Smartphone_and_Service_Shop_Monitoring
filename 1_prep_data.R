# ============================================================
# 1_prep_data.R — Prepare Sales Data for LSTM Forecasting
# ============================================================

library(tidyverse)
library(lubridate)
library(here)

# === Step 1: Load the main sales dataset ===
sales_path <- here("data", "Mobile_Phone_Shop_Sales.csv")

if (!file.exists(sales_path)) {
  showModal(modalDialog(
    title = "⚠️ Missing Sales Data",
    paste("The file", basename(sales_path), "was not found."),
    "Please place it inside the 'data' folder under your app directory.",
    easyClose = TRUE, footer = NULL
  ))
  stop("❌ Missing Mobile_Phone_Shop_Sales.csv in 'data' folder.")
}

sales_data <- read.csv(sales_path)

# === Step 2: Clean & standardize date columns ===
sales_data <- sales_data %>%
  mutate(
    Buying_Date = as.Date(Buying_Date),
    Selling_Date = as.Date(Selling_Date),
    Year = year(Selling_Date),
    Month = month(Selling_Date, label = TRUE, abbr = TRUE)
  )

# === Step 3: Filter out rows without Selling_Date or invalid entries ===
sales_data <- sales_data %>%
  filter(!is.na(Selling_Date))

# === Step 4: Compute total sales value ===
sales_data <- sales_data %>%
  mutate(Total_Sale_Value = Quantity_Sold * Selling_Price)

# === Step 5: Aggregate total sales by day ===
daily_sales <- sales_data %>%
  group_by(Selling_Date) %>%
  summarise(Total_Sales = sum(Total_Sale_Value, na.rm = TRUE)) %>%
  arrange(Selling_Date)

write_csv(daily_sales, here("data", "total_sales_per_day.csv"))
cat("✅ Saved total_sales_per_day.csv successfully\n")

# === Step 6: Create monthly aggregated data (for LSTM forecasting) ===
monthly_sales <- sales_data %>%
  mutate(YearMonth = floor_date(Selling_Date, "month")) %>%
  group_by(YearMonth) %>%
  summarise(Total_Sales = sum(Total_Sale_Value, na.rm = TRUE)) %>%
  arrange(YearMonth)

write_csv(monthly_sales, here("data", "total_sales_per_month.csv"))
cat("✅ Saved total_sales_per_month.csv successfully\n")

# === Step 7: Verify range and preview ===
cat("🗓️ Data covers range from", min(daily_sales$Selling_Date), "to", max(daily_sales$Selling_Date), "\n")
cat("📆 Total records (days):", nrow(daily_sales), "\n")
cat("📆 Total records (months):", nrow(monthly_sales), "\n")

# === Step 8: Save product-level yearly aggregated sales (for dashboard) ===
product_sales <- sales_data %>%
  group_by(Product_Name, Category, Brand, Year) %>%
  summarise(Yearly_Sales = sum(Total_Sale_Value, na.rm = TRUE), .groups = 'drop')

write_csv(product_sales, here("data", "product_yearly_sales.csv"))
cat("✅ Saved product_yearly_sales.csv successfully\n")
