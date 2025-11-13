# modules/dashboard_module.R
# ============================================================
# Shop Performance Dashboard Module (UI + Server)
# ============================================================
library(shiny)
library(plotly)
library(tidyverse)
library(lubridate)
library(here)
library(DT)
library(shinydashboard) # valueBox (app already loads this)

dashboardUI <- function(id) {
  ns <- NS(id)
  tagList(
    tags$div(class = "dashboard-container",
             # Top title
             fluidRow(
               column(12, h2(icon("chart-line"), " Shop Performance Dashboard"))
             ),
             br(),
             
             # --- Top KPI cards row ---
             fluidRow(
               id = ns("kpi_row"),
               column(3, div(class = "kpi-card", style = "padding:14px;",
                             h5("Total Revenue (YTD)"),
                             h3(textOutput(ns("kpi_total_revenue"))),
                             tags$small(textOutput(ns("kpi_year_label")))
               )),
               column(3, div(class = "kpi-card", style = "padding:14px;",
                             h5("Current Month Revenue"),
                             h3(textOutput(ns("kpi_current_month"))),
                             tags$small(textOutput(ns("kpi_current_month_label")))
               )),
               column(3, div(class = "kpi-card", style = "padding:14px;",
                             h5("Total Units Sold"),
                             h3(textOutput(ns("kpi_units_sold"))),
                             tags$small("(all time)")
               )),
               column(3, div(class = "kpi-card", style = "padding:14px;",
                             h5("Avg Revenue / Sale"),
                             h3(textOutput(ns("kpi_avg_rev"))),
                             tags$small("(mean)")
               ))
             ),
             br(),
             
             # Filters + main plots
             fluidRow(
               column(3,
                      wellPanel(
                        h4("Filters"),
                        dateRangeInput(ns("date_range"), "Date range:",
                                       start = Sys.Date() - years(3), end = Sys.Date()),
                        selectInput(ns("brand_filter"), "Brand:", choices = c("All"), selected = "All"),
                        actionButton(ns("reset_filters"), "Reset filters", class = "btn-block")
                      ),
                      br(),
                      wellPanel(
                        h4("Notes"),
                        tags$p("Interactive dashboard: hover charts, click bars to drill in."),
                        tags$p("Forecasting moved to Prediction tab.")
                      )
               ),
               
               column(9,
                      # Big monthly sales plot
                      plotlyOutput(ns("monthly_sales"), height = "440px")
               )
             ),
             
             br(),
             
             # Second-row charts: Sales by Brand and Inventory donut
             fluidRow(
               column(6,
                      box(title = "Sales by Brand (Top)", width = NULL, solidHeader = TRUE, status = "primary",
                          plotlyOutput(ns("brand_bar"), height = "360px")
                      )
               ),
               column(6,
                      box(title = "Inventory Turnover (Sold vs Remaining)", width = NULL, solidHeader = TRUE, status = "primary",
                          plotlyOutput(ns("inventory_donut"), height = "360px"),
                          tags$div(style = "text-align:center; margin-top:8px;", textOutput(ns("inv_turnover")))
                      )
               )
             ),
             
             br(),
             
             # Top products table within a rounded card
             fluidRow(
               column(8,
                      tags$div(class = "card-rounded",
                               h4("Top Products (by Revenue)"),
                               DTOutput(ns("top_products"))
                      )
               ),
               column(4,
                      box(title = "Sales Seasonality (Monthly)", width = NULL, solidHeader = TRUE, status = "primary",
                          plotlyOutput(ns("seasonality_plot"), height = "420px")
                      )
               )
             ),
             
             br()
    )
  )
}


dashboardServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Paths
    sales_monthly_path <- here::here("data", "total_sales_per_month.csv")
    sales_daily_path   <- here::here("data", "total_sales_per_day.csv")
    sales_full_path    <- here::here("data", "Mobile_Phone_Shop_Sales.csv")
    product_yearly_path<- here::here("data", "product_yearly_sales.csv")
    
    # reactive dataset loader with checks
    data_loaded <- reactive({
      # require at least the full sales file
      missing <- c()
      if (!file.exists(sales_full_path)) missing <- c(missing, basename(sales_full_path))
      if (!file.exists(sales_monthly_path)) missing <- c(missing, basename(sales_monthly_path))
      if (length(missing) > 0) {
        showModal(modalDialog(
          title = "Missing data files",
          paste("Please run 1_prep_data.R or place missing files in data/:", paste(missing, collapse = ", ")),
          easyClose = TRUE, footer = NULL
        ))
        return(NULL)
      }
      
      # load full sales (row-level) to compute many KPIs
      sales_full <- read_csv(sales_full_path, show_col_types = FALSE) %>%
        mutate(
          Buying_Date = as.Date(Buying_Date),
          Selling_Date = as.Date(Selling_Date),
          Year = year(Selling_Date),
          Month = month(Selling_Date),
          MonthLabel = format(Selling_Date, "%b %Y"),
          Total_Sale_Value = as.numeric(Quantity_Sold) * as.numeric(Selling_Price),
          Profit_Value = (as.numeric(Selling_Price) - as.numeric(Purchase_Price)) * as.numeric(Quantity_Sold)
        )
      
      # monthly aggregated (if exists)
      monthly <- read_csv(sales_monthly_path, show_col_types = FALSE) %>%
        setNames(c("Date", "Total_Sales")) %>%
        mutate(Date = as.Date(Date))
      
      # product yearly if exists (fallback)
      product_yearly <- if (file.exists(product_yearly_path)) {
        read_csv(product_yearly_path, show_col_types = FALSE)
      } else {
        NULL
      }
      
      list(full = sales_full, monthly = monthly, product_yearly = product_yearly)
    })
    
    # populate brand choices once data available
    observeEvent(data_loaded(), {
      dat <- data_loaded()
      req(dat)
      brands <- unique(na.omit(dat$full$Brand))
      updateSelectInput(session, "brand_filter", choices = c("All", sort(brands)), selected = "All")
      # default date range from earliest to latest monthly
      rng <- range(dat$monthly$Date, na.rm = TRUE)
      updateDateRangeInput(session, "date_range", start = rng[1], end = rng[2])
    }, ignoreNULL = TRUE)
    
    observeEvent(input$reset_filters, {
      dat <- data_loaded()
      req(dat)
      rng <- range(dat$monthly$Date, na.rm = TRUE)
      updateSelectInput(session, "brand_filter", selected = "All")
      updateDateRangeInput(session, "date_range", start = rng[1], end = rng[2])
    }, ignoreInit = TRUE)
    
    # reactive filtered data (row-level)
    filtered_full <- reactive({
      dat <- data_loaded()
      req(dat)
      df <- dat$full
      # apply date filter
      dr <- input$date_range
      if (!is.null(dr) && length(dr) == 2) {
        df <- df %>% filter(Selling_Date >= as.Date(dr[1]) & Selling_Date <= as.Date(dr[2]))
      }
      # brand filter
      if (!is.null(input$brand_filter) && input$brand_filter != "All") {
        df <- df %>% filter(Brand == input$brand_filter)
      }
      df
    })
    
    filtered_monthly <- reactive({
      dat <- data_loaded()
      req(dat)
      dfm <- dat$monthly
      dr <- input$date_range
      if (!is.null(dr) && length(dr) == 2) {
        dfm <- dfm %>% filter(Date >= as.Date(dr[1]) & Date <= as.Date(dr[2]))
      }
      # If brand filter is set, try to recompute monthly totals from full data
      if (!is.null(input$brand_filter) && input$brand_filter != "All") {
        dfm2 <- filtered_full() %>%
          group_by(Year = year(Selling_Date), Month = month(Selling_Date)) %>%
          summarise(Total_Sales = sum(Total_Sale_Value, na.rm = TRUE)) %>%
          mutate(Date = as.Date(sprintf("%d-%02d-01", Year, Month))) %>%
          arrange(Date) %>%
          select(Date, Total_Sales)
        return(dfm2)
      }
      dfm
    })
    
    # KPI outputs
    output$kpi_total_revenue <- renderText({
      df <- filtered_full()
      req(df)
      # YTD - use current year from date range end
      yr <- year(input$date_range[2])
      ytd <- df %>% filter(year(Selling_Date) == yr) %>% summarise(sum = sum(Total_Sale_Value, na.rm = TRUE)) %>% pull(sum)
      if (is.na(ytd)) ytd <- 0
      scales::dollar(round(ytd, 0), prefix = "\u20B9")
    })
    output$kpi_year_label <- renderText({
      paste0("Year: ", year(input$date_range[2]))
    })
    
    output$kpi_current_month <- renderText({
      df <- filtered_full()
      req(df)
      last_month <- floor_date(as.Date(input$date_range[2]), "month")
      cur <- df %>% filter(floor_date(Selling_Date, "month") == last_month) %>%
        summarise(sum = sum(Total_Sale_Value, na.rm = TRUE)) %>% pull(sum)
      if (is.na(cur)) cur <- 0
      scales::dollar(round(cur, 0), prefix = "\u20B9")
    })
    output$kpi_current_month_label <- renderText({
      paste0(format(floor_date(as.Date(input$date_range[2]), "month"), "%B %Y"))
    })
    
    output$kpi_units_sold <- renderText({
      df <- filtered_full()
      req(df)
      units <- sum(as.numeric(df$Quantity_Sold), na.rm = TRUE)
      formatC(units, big.mark = ",")
    })
    
    output$kpi_avg_rev <- renderText({
      df <- filtered_full()
      req(df)
      total_rev <- sum(df$Total_Sale_Value, na.rm = TRUE)
      count_sales <- nrow(df)
      avg <- ifelse(count_sales > 0, total_rev / count_sales, 0)
      scales::dollar(round(avg, 0), prefix = "\u20B9")
    })
    
    # Monthly sales plot (main)
    output$monthly_sales <- renderPlotly({
      dfm <- filtered_monthly()
      req(dfm)
      # ensure Date and Total_Sales columns
      dfm <- dfm %>% arrange(Date) %>% mutate(Total_Sales = as.numeric(Total_Sales))
      # safe colors (hex)
      actual_col <- "#d9534f"
      p <- plot_ly(dfm, x = ~Date, y = ~Total_Sales, type = 'scatter', mode = 'lines+markers',
                   line = list(color = actual_col, width = 2),
                   marker = list(size = 6)) %>%
        layout(title = "Monthly Sales (Actual)", xaxis = list(title = "Date"),
               yaxis = list(title = "Sales (\u20B9)"))
      p
    })
    
    # Sales by brand (bar)
    output$brand_bar <- renderPlotly({
      df <- filtered_full()
      req(df)
      brand_agg <- df %>% group_by(Brand) %>% summarise(Revenue = sum(Total_Sale_Value, na.rm = TRUE),
                                                        Units = sum(as.numeric(Quantity_Sold), na.rm = TRUE)) %>%
        arrange(desc(Revenue)) %>% slice_head(n = 12)
      # horizontal bar
      bar_col <- "#2c7fb8"
      plot_ly(brand_agg, x = ~Revenue, y = ~reorder(Brand, Revenue), type = 'bar',
              orientation = 'h', marker = list(color = bar_col)) %>%
        layout(title = "Sales by Brand", xaxis = list(title = "Revenue (\u20B9)"), yaxis = list(title = "Brand"))
    })
    
    # Inventory donut (Sold vs Remaining)
    output$inventory_donut <- renderPlotly({
      df <- filtered_full()
      req(df)
      total_bought <- sum(as.numeric(df$Quantity_Bought), na.rm = TRUE)
      total_sold <- sum(as.numeric(df$Quantity_Sold), na.rm = TRUE)
      remaining <- pmax(total_bought - total_sold, 0)
      labels <- c("Remaining", "Sold")
      values <- c(remaining, total_sold)
      colors <- c("#f39c12", "#2ecc71") # orange, green
      plot_ly(labels = labels, values = values, type = 'pie', hole = 0.55,
              marker = list(colors = colors, line = list(color = '#ffffff', width = 1))) %>%
        layout(showlegend = TRUE, legend = list(orientation = "v"))
    })
    
    output$inv_turnover <- renderText({
      df <- filtered_full()
      req(df)
      total_bought <- sum(as.numeric(df$Quantity_Bought), na.rm = TRUE)
      total_sold <- sum(as.numeric(df$Quantity_Sold), na.rm = TRUE)
      inv_turn <- ifelse(total_bought > 0, round(total_sold / total_bought, 2), NA)
      paste0("Inventory Turnover: ", ifelse(is.na(inv_turn), "N/A", inv_turn))
    })
    
    # Top products table
    output$top_products <- renderDT({
      df <- filtered_full()
      req(df)
      top <- df %>% group_by(Product_Name, Brand, Category) %>%
        summarise(Units_Sold = sum(as.numeric(Quantity_Sold), na.rm = TRUE),
                  Revenue = sum(Total_Sale_Value, na.rm = TRUE)) %>%
        arrange(desc(Revenue)) %>% ungroup()
      datatable(top, options = list(pageLength = 10, autoWidth = TRUE), rownames = FALSE)
    })
    
    # Seasonality plot (monthly average + boxplot by month index)
    output$seasonality_plot <- renderPlotly({
      df <- filtered_full()
      req(df)
      df <- df %>% mutate(Month = month(Selling_Date, label = TRUE, abbr = TRUE),
                          Year = year(Selling_Date))
      # aggregate per month-year
      mby <- df %>% group_by(Year, Month) %>%
        summarise(MonthlyRevenue = sum(Total_Sale_Value, na.rm = TRUE)) %>%
        ungroup() %>%
        mutate(MonthNum = as.integer(factor(Month, levels = month.abb)))
      # boxplot + mean line
      p <- plot_ly()
      p <- p %>% add_trace(data = mby, x = ~Month, y = ~MonthlyRevenue, type = "box",
                           boxpoints = "outliers", marker = list(color = "#9e9ac8"),
                           name = "Distribution by Month")
      # add mean line across months
      month_avg <- mby %>% group_by(Month) %>% summarise(Mean = mean(MonthlyRevenue, na.rm = TRUE))
      p <- p %>% add_trace(data = month_avg, x = ~Month, y = ~Mean, type = 'scatter', mode = 'lines+markers',
                           line = list(color = "#2c7fb8", width = 3), name = "Mean")
      p %>% layout(title = "Monthly Revenue Distribution (seasonality)", yaxis = list(title = "Revenue (\u20B9)"))
    })
    
    
  })
}
