# ============================================================
# modules/prediction_module.R
# ------------------------------------------------------------
# Handles: LSTM-based Monthly Sales Forecast Visualization
# ============================================================

library(shiny)
library(plotly)
library(DT)
library(tidyverse)
library(lubridate)
library(keras3)
library(here)

# ---- UI ----
predictionUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidPage(
      titlePanel(div("📈 Sales Forecast Prediction", 
                     style = "font-weight:bold; text-align:center; font-size:22px;")),
      
      sidebarLayout(
        sidebarPanel(
          numericInput(ns("years_ahead"), "Years Ahead:", 
                       value = 1, min = 0, max = 5, step = 1),
          
          numericInput(ns("months_ahead"), "Months Ahead:", 
                       value = 0, min = 0, max = 11, step = 1),
          
          actionButton(ns("predict_btn"), "Run Forecast", 
                       class = "btn btn-primary", style = "width:100%;"),
          
          br(), br(),
          helpText("🔍 Predict future sales based on past monthly performance using an LSTM model.")
        ),
        
        mainPanel(
          plotlyOutput(ns("sales_plot"), height = "500px"),
          br(),
          DTOutput(ns("forecast_table"))
        )
      )
    )
  )
}

# ---- SERVER ----
predictionServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Import helper functions
    source("3_forecast_helper.R", local = TRUE)
    
    # ---- Reactive Forecasting ----
    forecast_result <- eventReactive(input$predict_btn, {
      isolate({
        months_ahead <- input$months_ahead + (input$years_ahead * 12)
        
        # --- Load model/scaler paths ---
        model_path <- here("models", "lstm_model_total_sales.keras")
        scaler_path <- here("models", "scaler_total_sales.rds")
        data_path   <- here("data", "total_sales_per_month.csv")
        
        # --- Validation checks ---
        if (!file.exists(model_path) || !file.exists(scaler_path)) {
          showModal(modalDialog(
            title = "❌ Missing Model Files",
            "Please ensure both 'lstm_model_total_sales.keras' and 'scaler_total_sales.rds' exist inside the 'models' folder.",
            easyClose = TRUE, footer = NULL
          ))
          return(NULL)
        }
        
        if (!file.exists(data_path)) {
          showModal(modalDialog(
            title = "❌ Missing Data File",
            "The file 'total_sales_per_month.csv' is missing. Please run '1_prep_data.R' first.",
            easyClose = TRUE, footer = NULL
          ))
          return(NULL)
        }
        
        # --- Load model/scaler ---
        model <- load_model(model_path)
        scaler <- readRDS(scaler_path)
        scale_func <- function(x) (x - scaler$mean) / scaler$sd
        inv_scale_func <- function(x) x * scaler$sd + scaler$mean
        
        # --- Load and prepare data ---
        df <- read_csv(data_path, show_col_types = FALSE)
        colnames(df) <- c("Date", "Total_Sales")
        df <- df %>% arrange(Date)
        
        scaled <- scale_func(df$Total_Sales)
        lookback <- 12
        last_seq <- tail(scaled, lookback)
        
        # --- Run LSTM Forecast ---
        preds <- iterative_forecast(model, last_seq, months_ahead, inv_scale_func)
        
        # --- Prepare forecast output ---
        last_date <- max(df$Date)
        future_dates <- seq.Date(from = last_date + months(1), by = "month", length.out = months_ahead)
        
        forecast_df <- tibble(
          Forecast_Month = future_dates,
          Predicted_Sales = preds,
          Type = "Forecast"
        )
        
        actual_df <- df %>%
          mutate(Type = "Actual", Forecast_Month = Date, Predicted_Sales = Total_Sales)
        
        combined <- bind_rows(actual_df, forecast_df)
        
        list(combined = combined, forecast_df = forecast_df, df = df)
      })
    })
    
    # ---- Plotly Line Chart ----
    output$sales_plot <- renderPlotly({
      res <- forecast_result()
      req(res)
      
      # Guard clause for missing columns
      if (is.null(res$combined) || !"Predicted_Sales" %in% names(res$combined)) return(NULL)
      
      plot_ly(
        res$combined,
        x = ~Forecast_Month,
        y = ~Predicted_Sales,
        color = ~Type,
        colors = c("firebrick", "#009688"),  # ✅ color names fixed
        type = 'scatter',
        mode = 'lines',
        line = list(width = 3)
      ) %>%
        layout(
          title = "📊 Forecasted Monthly Sales",
          xaxis = list(title = "Year"),
          yaxis = list(title = "Sales (₹)"),
          shapes = list(list(
            type = "line",
            x0 = max(res$df$Date),
            x1 = max(res$df$Date),
            y0 = min(res$combined$Predicted_Sales, na.rm = TRUE),
            y1 = max(res$combined$Predicted_Sales, na.rm = TRUE),
            line = list(dash = "dot", color = "gray")
          )),
          annotations = list(list(
            x = max(res$df$Date),
            y = max(res$df$Total_Sales, na.rm = TRUE),
            text = "Forecast Start",
            showarrow = TRUE,
            arrowhead = 2,
            ax = 40,
            ay = -40
          ))
        )
    })
    
    # ---- Forecast Table ----
    output$forecast_table <- renderDT({
      res <- forecast_result()
      req(res)
      datatable(
        res$forecast_df,
        options = list(pageLength = 12, autoWidth = TRUE),
        rownames = FALSE
      )
    })
  })
}
