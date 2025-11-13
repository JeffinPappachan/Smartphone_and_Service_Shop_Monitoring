# ============================================================
# 4_app_total_sales.R — Monthly LSTM Forecast Dashboard (Simplified)
# ============================================================

library(shiny)
library(plotly)
library(tidyverse)
library(lubridate)
library(keras3)
library(DT)

source("3_forecast_helper.R")

# ============================================================
# 🧭 USER INTERFACE
# ============================================================

ui <- fluidPage(
  titlePanel(div("📱 Mobile Shop — Monthly Sales Forecast Dashboard", style = "font-weight:bold;")),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("years_ahead", "Years Ahead:", value = 1, min = 0, max = 5, step = 1),
      numericInput("months_ahead", "Months Ahead:", value = 0, min = 0, max = 11, step = 1),
      actionButton("predict_btn", "Run Forecast", class = "btn-primary")
    ),
    
    mainPanel(
      plotlyOutput("sales_plot", height = "500px"),
      br(),
      DTOutput("forecast_table")
    )
  )
)

# ============================================================
# ⚙️ SERVER LOGIC
# ============================================================

server <- function(input, output, session) {
  
  forecast_result <- eventReactive(input$predict_btn, {
    isolate({
      # --- Convert years + months into total forecast months ---
      months_ahead <- input$months_ahead + (input$years_ahead * 12)
      
      # --- Define paths ---
      model_path <- file.path("models", "lstm_model_total_sales.keras")
      scaler_path <- file.path("models", "scaler_total_sales.rds")
      data_file <- file.path("data", "total_sales_per_month.csv")
      
      # --- Check file existence ---
      if (!file.exists(model_path) || !file.exists(scaler_path)) {
        showModal(modalDialog(
          title = "❌ Missing Model Files",
          "Please make sure the trained model and scaler exist inside the 'models' folder.",
          easyClose = TRUE, footer = NULL
        ))
        return(NULL)
      }
      if (!file.exists(data_file)) {
        showModal(modalDialog(
          title = "❌ Missing Data File",
          "Please run '1_prep_data.R' to generate total_sales_per_month.csv first.",
          easyClose = TRUE, footer = NULL
        ))
        return(NULL)
      }
      
      # --- Load model and scaler ---
      model <- load_model(model_path)
      scaler <- readRDS(scaler_path)
      
      # --- Load and prepare data ---
      df <- read_csv(data_file, show_col_types = FALSE)
      colnames(df) <- c("Date", "Total_Sales")
      df <- df %>% arrange(Date)
      
      # --- Scale data ---
      scale_func <- function(x) (x - scaler$mean) / scaler$sd
      inv_scale_func <- function(x) x * scaler$sd + scaler$mean
      
      scaled <- scale_func(df$Total_Sales)
      lookback <- 12
      last_seq <- tail(scaled, lookback)
      
      # --- Forecast future sales ---
      preds <- iterative_forecast(model, last_seq, months_ahead, inv_scale_func)
      
      # --- Build forecast dataframe ---
      last_date <- max(df$Date)
      future_dates <- seq.Date(from = last_date + months(1), by = "month", length.out = months_ahead)
      forecast_df <- tibble(Forecast_Month = future_dates, Predicted_Sales = preds, Type = "Forecast")
      
      actual_df <- df %>% mutate(Type = "Actual", Forecast_Month = Date, Predicted_Sales = Total_Sales)
      combined <- bind_rows(actual_df, forecast_df)
      
      list(combined = combined, forecast_df = forecast_df, df = df)
    })
  })
  
  # ============================================================
  # 📈 PLOT OUTPUT
  # ============================================================
  
  output$sales_plot <- renderPlotly({
    res <- forecast_result()
    req(res)
    
    plot_ly(res$combined, x = ~Forecast_Month, y = ~Predicted_Sales, color = ~Type,
            colors = c("#FF0000", "#008080"),  # red + teal (safe)
            type = 'scatter', mode = 'lines', line = list(width = 3)) %>%
      layout(
        title = "📊 Forecasted Monthly Sales",
        xaxis = list(title = "Year"),
        yaxis = list(title = "Sales (Units)"),
        shapes = list(list(
          type = "line", x0 = max(res$df$Date), x1 = max(res$df$Date),
          y0 = min(res$combined$Predicted_Sales), y1 = max(res$combined$Predicted_Sales),
          line = list(dash = "dot", color = "gray")
        )),
        annotations = list(list(
          x = max(res$df$Date), y = max(res$df$Total_Sales),
          text = "Forecast Start", showarrow = TRUE, arrowhead = 2, ax = 40, ay = -40
        ))
      )
  })
  
  # ============================================================
  # 📋 FORECAST TABLE
  # ============================================================
  
  output$forecast_table <- renderDT({
    res <- forecast_result()
    req(res)
    datatable(res$forecast_df, options = list(pageLength = 10))
  })
}

# ============================================================
# 🚀 RUN APP
# ============================================================

shinyApp(ui, server)
