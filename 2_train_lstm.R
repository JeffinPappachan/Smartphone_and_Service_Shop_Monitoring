# ============================================================
# 2_train_total_sales_lstm.R — Train 2-Feature LSTM
# ============================================================

library(tidyverse)
library(keras3)
library(here)

df <- read_csv(here("data", "total_sales_per_month.csv"))
colnames(df) <- c("Date", "Month", "Total_Sales")
df$Date <- as.Date(df$Date)

df <- df %>% arrange(Date)

# Scaling numeric variables
mean_sales <- mean(df$Total_Sales)
sd_sales <- sd(df$Total_Sales)

scale_sales <- function(x) (x - mean_sales) / sd_sales
scale_month <- function(x) (x - 6.5) / 3.5      # scale month 1–12

scaled_sales <- scale_sales(df$Total_Sales)
scaled_month <- scale_month(df$Month)

# Create multi-feature sequences
lookback <- 12

create_sequences <- function(sales, month, lookback) {
  X <- list(); y <- list()
  
  for (i in 1:(length(sales) - lookback)) {
    X[[i]] <- cbind(
      sales[i:(i+lookback-1)],
      month[i:(i+lookback-1)]
    )
    y[[i]] <- sales[i + lookback]
  }
  
  list(
    X = array(unlist(X), dim = c(length(X), lookback, 2)),
    y = array(unlist(y), dim = c(length(X), 1))
  )
}

seqs <- create_sequences(scaled_sales, scaled_month, lookback)
X <- seqs$X ; y <- seqs$y

# Split
split <- floor(0.8 * dim(X)[1])
X_train <- X[1:split,,]
y_train <- y[1:split,]
X_val <- X[(split+1):dim(X)[1],,]
y_val <- y[(split+1):dim(X)[1],]

# Model
model <- keras_model_sequential(input_shape = c(lookback, 2)) |>
  layer_lstm(64, return_sequences = TRUE) |>
  layer_dropout(0.2) |>
  layer_lstm(32) |>
  layer_dropout(0.2) |>
  layer_dense(1)

model |> compile(
  optimizer = optimizer_adam(0.001),
  loss = "mse",
  metrics = list("mae")
)

cat("🚀 Training 2-feature LSTM...\n")

history <- model |> fit(
  X_train, y_train,
  epochs = 150,
  batch_size = 16,
  validation_data = list(X_val, y_val),
  verbose = 1
)

# Save everything
save_model(model, here("models", "lstm_model_total_sales.keras"))
saveRDS(list(
  mean_sales = mean_sales,
  sd_sales = sd_sales,
  lookback = lookback
), here("models", "scaler_total_sales.rds"))

cat("✅ Model saved with Month feature.\n")
plot(history)
