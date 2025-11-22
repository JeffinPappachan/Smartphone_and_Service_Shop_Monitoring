# ============================================================
# 3_forecast_helper.R — FINAL VERSION (2-Feature LSTM Compatible)
# ============================================================

library(keras3)
library(tidyverse)
library(lubridate)
library(here)

# ------------------------------------------------------------
# Load model + scaler information
# ------------------------------------------------------------
load_env <- function() {
  model <- load_model(here("models", "lstm_model_total_sales.keras"))
  sc <- readRDS(here("models", "scaler_total_sales.rds"))
  
  list(
    model = model,
    mean_sales = sc$mean_sales,
    sd_sales = sc$sd_sales,
    lookback = sc$lookback
  )
}

# ------------------------------------------------------------
# Scalers
# ------------------------------------------------------------
scale_sales <- function(x, m, s) (x - m) / s
inv_scale_sales <- function(x, m, s) x * s + m

# Month scaling (fixed)
scale_month <- function(x) (x - 6.5) / 3.5  
inv_scale_month <- function(x) (x * 3.5) + 6.5

# ------------------------------------------------------------
# Main iterative forecasting function
# ------------------------------------------------------------
iter_forecast <- function(env, last_sales, last_months, steps) {
  preds <- numeric(steps)
  
  for (i in 1:steps) {
    
    # LSTM expects: array(batch, timesteps, features)
    X <- array(cbind(last_sales, last_months), dim = c(1, env$lookback, 2))
    
    # Predict (scaled)
    pred_scaled <- env$model |> predict(X)
    
    # Convert back to original scale
    pred <- inv_scale_sales(pred_scaled, env$mean_sales, env$sd_sales)
    
    preds[i] <- pred
    
    # ----------------------------------------------------
    # Compute next month (cyclic 1 → 12)
    # ----------------------------------------------------
    last_month_unscaled <- inv_scale_month(last_months[length(last_months)])
    next_month <- last_month_unscaled + 1
    if (next_month > 12) next_month <- 1
    next_month_scaled <- scale_month(next_month)
    
    # Shift sequence
    last_sales <- c(last_sales[-1], as.numeric(pred_scaled))
    last_months <- c(last_months[-1], next_month_scaled)
  }
  
  preds
}

# ------------------------------------------------------------
# Main forecast entry point (called by prediction module)
# ------------------------------------------------------------
forecast_future_sales <- function(steps = 12) {
  
  env <- load_env()
  
  df <- read_csv(here("data", "total_sales_per_month.csv"), show_col_types = FALSE)
  names(df)[1:3] <- c("YearMonth", "Month", "Total_Sales")
  
  df$Date <- as.Date(df$YearMonth, format = "%d-%m-%Y")
  df <- df |> arrange(Date)
  
  # Extract sequences
  last_sales <- tail(scale_sales(df$Total_Sales, env$mean_sales, env$sd_sales), env$lookback)
  last_month <- tail(scale_month(df$Month), env$lookback)
  
  # Predict multiple future months
  preds <- iter_forecast(env, last_sales, last_month, steps)
  
  future_dates <- seq.Date(
    from = max(df$Date) %m+% months(1),
    by = "month",
    length.out = steps
  )
  
  tibble(
    Forecast_Month = future_dates,
    Predicted_Sales = preds
  )
}
