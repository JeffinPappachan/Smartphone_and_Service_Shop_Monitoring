# ============================================================
# modules/prediction_module.R — FINAL VERSION (2-Feature LSTM)
# ============================================================

library(shiny)
library(plotly)
library(DT)
library(tidyverse)
library(lubridate)
library(keras3)
library(here)

# UI -------------------------------------------------------------------------
predictionUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidPage(
      titlePanel(div("🔮 Sales Forecast Prediction (LSTM + Month Feature)", 
                     style = "font-weight:bold; text-align:center; font-size:22px;")),
      
      sidebarLayout(
        sidebarPanel(
          numericInput(ns("years_ahead"), "Years Ahead:", value = 1, min = 0, max = 5),
          numericInput(ns("months_ahead"), "Months Ahead:", value = 0, min = 0, max = 11),
          
          actionButton(ns("predict_btn"), "Run Forecast", 
                       class = "btn btn-primary", style = "width:100%;"),
          
          br(), br(),
          helpText("💡 Predict future sales using a trained 2-feature LSTM model.")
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

# SERVER ---------------------------------------------------------------------
predictionServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    source("3_forecast_helper.R", local = TRUE)
    
    # =====================================================================
    # RUN FORECAST
    # =====================================================================
    forecast_result <- eventReactive(input$predict_btn, {
      isolate({
        
        steps <- input$years_ahead * 12 + input$months_ahead
        
        data_path <- here("data", "total_sales_per_month.csv")
        
        if (!file.exists(data_path)) {
          showModal(modalDialog(
            title = "❌ Missing File",
            "The file total_sales_per_month.csv is missing.",
            easyClose = TRUE
          ))
          return(NULL)
        }
        
        # ---------------------------------------------------------
        # Load Actual Monthly Data (YearMonth, Month, Total_Sales)
        # ---------------------------------------------------------
        df <- read_csv(data_path, show_col_types = FALSE)
        
        names(df)[1:3] <- c("YearMonth", "Month", "Total_Sales")
        df$Date <- as.Date(df$YearMonth, format="%d-%m-%Y")
        df <- df |> arrange(Date)
        
        # ---------------------------------------------------------
        # Call helper to get LSTM forecast
        # ---------------------------------------------------------
        future <- forecast_future_sales(steps)
        future$Type <- "Forecast"
        
        # ---------------------------------------------------------
        # Add Connection Point between Actual → Forecast
        # ---------------------------------------------------------
        connector <- tibble(
          Forecast_Month = max(df$Date),
          Predicted_Sales = tail(df$Total_Sales, 1),
          Type = "Forecast"
        )
        
        future <- bind_rows(connector, future)
        
        actual <- df %>%
          mutate(
            Forecast_Month = Date,
            Predicted_Sales = Total_Sales,
            Type = "Actual"
          )
        
        combined <- bind_rows(actual, future)
        
        list(
          df = df,
          future = future,
          combined = combined,
          last_actual = max(df$Date)
        )
      })
    })
    
    # =====================================================================
    # PLOT
    # =====================================================================
    output$sales_plot <- renderPlotly({
      res <- forecast_result()
      req(res)
      
      plot_ly() %>%
        
        # Actual Line
        add_lines(
          data = res$combined %>% filter(Type == "Actual"),
          x = ~Forecast_Month, y = ~Predicted_Sales,
          name = "Actual",
          line = list(color = "teal", width = 3)
        ) %>%
        
        # Forecast Line (Connected)
        add_lines(
          data = res$combined %>% filter(Type == "Forecast"),
          x = ~Forecast_Month, y = ~Predicted_Sales,
          name = "Forecast",
          line = list(color = "firebrick", width = 3)
        ) %>%
        
        layout(
          title = "📈 Monthly Sales Forecast (Connected LSTM)",
          xaxis = list(title = "Year"),
          yaxis = list(title = "Sales (₹)"),
          
          # Vertical line at forecast start
          shapes = list(list(
            type = "line",
            x0 = res$last_actual, 
            x1 = res$last_actual,
            y0 = min(res$combined$Predicted_Sales),
            y1 = max(res$combined$Predicted_Sales),
            line = list(dash = "dash", color = "gray")
          ))
        )
    })
    
    # =====================================================================
    # FORECAST TABLE
    # =====================================================================
    output$forecast_table <- renderDT({
      res <- forecast_result()
      req(res)
      
      datatable(
        res$future,
        options = list(pageLength = 12, autoWidth = TRUE),
        rownames = FALSE
      )
    })
  })
}
