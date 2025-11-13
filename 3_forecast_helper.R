# ============================================================
# 3_forecast_helper.R — Helper Functions for LSTM Forecasting
# ============================================================

library(keras3)
library(tidyverse)

# ------------------------------------------------------------
# Function: iterative_forecast
# Description:
#   Performs iterative LSTM-based forecasting for a given
#   number of future steps (e.g., months ahead).
# ------------------------------------------------------------
iterative_forecast <- function(model, last_sequence, steps_ahead, inv_scale_func) {
  preds <- numeric(steps_ahead)
  current_seq <- last_sequence
  
  for (i in 1:steps_ahead) {
    # reshape for model input: [1, lookback, 1]
    input_array <- array(current_seq, dim = c(1, length(current_seq), 1))
    
    # predict the next value
    pred <- model |> predict(input_array)
    preds[i] <- pred
    
    # slide the window: drop first, append new prediction
    current_seq <- c(current_seq[-1], pred)
  }
  
  # convert predictions back to original scale
  preds_unscaled <- inv_scale_func(preds)
  return(preds_unscaled)
}

# ------------------------------------------------------------
# Function: load_forecast_environment
# Description:
#   Loads model, scaler, and returns scaling functions.
# ------------------------------------------------------------
load_forecast_environment <- function() {
  model <- load_model(here::here("models", "lstm_model_total_sales.keras"))
  scaler <- readRDS(here::here("models", "scaler_total_sales.rds"))

  
  scale_func <- function(x) (x - scaler$mean) / scaler$sd
  inv_scale_func <- function(x) x * scaler$sd + scaler$mean
  
  list(model = model, scale = scale_func, inv_scale = inv_scale_func)
}

# ------------------------------------------------------------
# Function: prepare_forecast_input
# Description:
#   Prepares the final data input sequence for forecasting.
# ------------------------------------------------------------
prepare_forecast_input <- function(data_path = "total_sales_per_month.csv", lookback = 12) {
  df <- read_csv(data_path, show_col_types = FALSE)
  colnames(df) <- c("Date", "Total_Sales")
  df <- df %>% arrange(Date)
  
  # Load scaler and scale data
  scaler <- readRDS(here("models","scaler_total_sales.rds"))
  scale_func <- function(x) (x - scaler$mean) / scaler$sd
  scaled <- scale_func(df$Total_Sales)
  
  # Get the last 'lookback' months sequence
  last_seq <- tail(scaled, lookback)
  
  list(df = df, last_seq = last_seq)
}

# ------------------------------------------------------------
# Function: forecast_future_sales
# Description:
#   Full pipeline for forecasting future sales.
# ------------------------------------------------------------
forecast_future_sales <- function(months_ahead = 12) {
  env <- load_forecast_environment()
  input_data <- prepare_forecast_input()
  
  preds <- iterative_forecast(
    env$model,
    input_data$last_seq,
    steps_ahead = months_ahead,
    inv_scale_func = env$inv_scale
  )
  
  last_date <- max(input_data$df$Date)
  future_dates <- seq.Date(from = last_date + 30, by = "month", length.out = months_ahead)
  
  tibble(Forecast_Month = future_dates, Predicted_Sales = preds)
}

# ------------------------------------------------------------
# Example Usage (test outside Shiny)
# ------------------------------------------------------------
# test_forecast <- forecast_future_sales(12)
# print(test_forecast)
# ------------------------------------------------------------
