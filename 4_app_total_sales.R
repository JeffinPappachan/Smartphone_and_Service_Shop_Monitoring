# ============================================================
# 4_app_total_sales.R — Monthly Sales Forecast Dashboard
#      (LSTM + Month Feature + Connected Forecast Line)
# ============================================================

library(shiny)
library(plotly)
library(tidyverse)
library(lubridate)
library(keras3)
library(DT)

source("3_forecast_helper.R")

ui <- fluidPage(
  titlePanel("📱 Monthly Sales Forecast (LSTM + Month Feature)"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("years_ahead", "Years Ahead:", value = 1, min = 0, max = 5),
      numericInput("months_ahead", "Months Ahead:", value = 0, min = 0, max = 11),
      actionButton("predict_btn", "Run Forecast", class = "btn-primary")
    ),
    
    mainPanel(
      plotlyOutput("sales_plot", height = "500px"),
      br(),
      DTOutput("forecast_table")
    )
  )
)

server <- function(input, output, session) {
  
  forecast_result <- eventReactive(input$predict_btn, {
    isolate({
      
      steps <- input$years_ahead * 12 + input$months_ahead
      
      # === Load actual data ===
      df <- read_csv("data/total_sales_per_month.csv", show_col_types = FALSE)
      colnames(df) <- c("Date", "Month", "Total_Sales")
      df$Date <- as.Date(df$Date)
      df <- df |> arrange(Date)
      
      # === Generate forecast ===
      future <- forecast_future_sales(steps)
      future$Type <- "Forecast"
      
      # === CONNECTION POINT (Important!) ===
      connector <- tibble(
        Forecast_Month = max(df$Date),
        Predicted_Sales = tail(df$Total_Sales, 1),
        Type = "Forecast"
      )
      
      future <- bind_rows(connector, future)
      
      # === Actual data ===
      actual <- df %>% 
        mutate(Type = "Actual",
               Forecast_Month = Date,
               Predicted_Sales = Total_Sales)
      
      # === Combined dataset ===
      combined <- bind_rows(actual, future)
      
      list(
        actual = actual, 
        future = future, 
        combined = combined,
        last_actual_date = max(df$Date)
      )
    })
  })
  
  output$sales_plot <- renderPlotly({
    res <- forecast_result(); req(res)
    
    # === Vertical line marking forecast start ===
    vline_date <- res$last_actual_date
    
    plot_ly() %>%
      
      # --- Actual Line (Teal) ---
      add_lines(
        data = res$combined %>% filter(Type == "Actual"),
        x = ~Forecast_Month, y = ~Predicted_Sales,
        name = "Actual", line = list(color = "teal", width = 3)
      ) %>%
      
      # --- Forecast Line (Red) with Connector ---
      add_lines(
        data = res$combined %>% filter(Type == "Forecast"),
        x = ~Forecast_Month, y = ~Predicted_Sales,
        name = "Forecast", line = list(color = "red", width = 3)
      ) %>%
      
      # --- Vertical Forecast Boundary ---
      layout(
        title = "📊 Monthly Sales Forecast (Actual + Forecast Connected)",
        xaxis = list(title = "Month"),
        yaxis = list(title = "Sales"),
        shapes = list(list(
          type = "line",
          x0 = vline_date, x1 = vline_date,
          y0 = min(res$combined$Predicted_Sales),
          y1 = max(res$combined$Predicted_Sales),
          line = list(dash = "dash", width = 1, color = "gray")
        ))
      )
  })
  
  output$forecast_table <- renderDT({
    res <- forecast_result(); req(res)
    datatable(res$future, options = list(pageLength = 12))
  })
}

shinyApp(ui, server)
