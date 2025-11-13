# ============================================================
# 2_train_total_sales_lstm.R — Train LSTM for Total Monthly Sales Forecast
# ============================================================

library(tidyverse)
library(keras3)
library(here)

# === Step 1: Load the prepared monthly dataset ===
data_path <- here("data", "total_sales_per_month.csv")

if (!file.exists(data_path)) {
  stop("❌ total_sales_per_month.csv not found in 'data' folder. Run 1_prep_data.R first.")
}

df <- read_csv(data_path, show_col_types = FALSE)

# Rename columns for clarity
colnames(df) <- c("Date", "Total_Sales")
df <- df %>% arrange(Date)

# === Step 2: Scale the data (Z-score normalization) ===
meanv <- mean(df$Total_Sales)
sdv <- sd(df$Total_Sales)

scale <- function(x) (x - meanv) / sdv
inv_scale <- function(x) x * sdv + meanv

scaled <- scale(df$Total_Sales)

# === Step 3: Create sequences for supervised learning ===
# Each input sequence (lookback months) predicts the next month's sales
lookback <- 12  # 12 months (1 year)

create_sequences <- function(x, lookback) {
  X <- list(); y <- list()
  for (i in 1:(length(x) - lookback)) {
    X[[i]] <- x[i:(i + lookback - 1)]
    y[[i]] <- x[i + lookback]
  }
  list(
    X = array(unlist(X), dim = c(length(X), lookback, 1)),
    y = array(unlist(y), dim = c(length(y), 1))
  )
}

seqs <- create_sequences(scaled, lookback)
X <- seqs$X; y <- seqs$y

# === Step 4: Split into training and validation sets ===
split <- floor(0.8 * dim(X)[1])
X_train <- X[1:split,,]; y_train <- y[1:split,]
X_val <- X[(split+1):dim(X)[1],,]; y_val <- y[(split+1):dim(X)[1],]

# === Step 5: Build the LSTM model ===
model <- keras_model_sequential(input_shape = c(lookback, 1)) |>
  layer_lstm(64, return_sequences = TRUE) |>
  layer_dropout(0.2) |>
  layer_lstm(32) |>
  layer_dropout(0.2) |>
  layer_dense(1)

model |> compile(
  optimizer = optimizer_adam(learning_rate = 0.001),
  loss = "mse",
  metrics = list("mae")
)

cat("🚀 Training model on monthly total sales...\n")

# === Step 6: Train the model ===
history <- model |> fit(
  X_train, y_train,
  epochs = 150,
  batch_size = 8,
  validation_data = list(X_val, y_val),
  verbose = 1
)

# === Step 7: Evaluate model performance ===
pred_train <- model |> predict(X_train)
pred_val <- model |> predict(X_val)

train_rmse <- sqrt(mean((inv_scale(pred_train) - inv_scale(y_train))^2))
val_rmse <- sqrt(mean((inv_scale(pred_val) - inv_scale(y_val))^2))

cat("📊 Train RMSE:", round(train_rmse, 3), "\n")
cat("📊 Validation RMSE:", round(val_rmse, 3), "\n")

# === Step 8: Save the trained model and scaler ===
models_dir <- here("models")

if (!dir.exists(models_dir)) dir.create(models_dir)

model_path <- file.path(models_dir, "lstm_model_total_sales.keras")
scaler_path <- file.path(models_dir, "scaler_total_sales.rds")

model |> save_model(model_path)
saveRDS(list(mean = meanv, sd = sdv), scaler_path)

cat("✅ Model and scaler saved successfully in /models folder.\n")

# === Step 9: Plot training progress (optional) ===
plot(history)
