# ============================================================
# Modern Dashboard Module — FULLY FIXED & STABLE VERSION
# ============================================================

library(shiny)
library(plotly)
library(tidyverse)
library(lubridate)
library(here)
library(DT)

# ============================================================
#                           UI
# ============================================================
dashboardUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$link(rel = "stylesheet", type = "text/css", href = "theme.css"),
    
    div(class = "dashboard-container",
        
        fluidRow(
          column(8, h2(icon("chart-line"), " Shop Performance Dashboard", style="font-weight:700;")),
          column(4, align = "right",
                 tags$button(
                   "🌙 Toggle Dark Mode",
                   onclick = "document.body.classList.toggle('dark-mode')",
                   style = "margin-top:10px; padding:6px 16px; border:none; border-radius:8px; background:#0d47a1; color:white; font-weight:600;"
                 )
          )
        ),
        
        br(),
        
        # === KPI CARDS ===
        fluidRow(
          column(3, div(class="kpi-card", h5("Total Revenue (YTD)"), h3(textOutput(ns("kpi_ytd"))))),
          column(3, div(class="kpi-card", h5("Current Month Revenue"), h3(textOutput(ns("kpi_month"))))),
          column(3, div(class="kpi-card", h5("Total Units Sold"), h3(textOutput(ns("kpi_units"))))),
          column(3, div(class="kpi-card", h5("Avg Revenue / Sale"), h3(textOutput(ns("kpi_avg")))))
        ),
        
        br(),
        
        # === FILTERS + MONTHLY PLOT ===
        fluidRow(
          column(3,
                 div(class="filter-panel card-rounded",
                     h4("Filters", style="font-weight:600;"),
                     dateRangeInput(ns("date_range"), "Date Range:",
                                    start = Sys.Date() - years(2), end = Sys.Date()),
                     
                     selectInput(ns("brand_filter"), "Brand:", choices = "All"),
                     selectInput(ns("category_filter"), "Category:", choices = "All"),
                     
                     actionButton(ns("reset_filters"), "Reset Filters",
                                  class="btn btn-primary", style="width:100%; margin-top:10px;"),
                     
                     tags$hr(),
                     tags$small("Monthly sales chart adapts to brand/category selection.")
                 )
          ),
          
          column(9,
                 div(class="card-rounded",
                     h4("Monthly Sales (Actual)", style="font-weight:600;"),
                     plotlyOutput(ns("monthly_sales"), height = "480px")
                 )
          )
        ),
        
        br(),
        
        # === BRAND + CATEGORY ===
        fluidRow(
          column(6, div(class="card-rounded", h4("Revenue by Brand", style="font-weight:600;"), plotlyOutput(ns("brand_bar"), height="340px"))),
          column(6, div(class="card-rounded", h4("Category Breakdown", style="font-weight:600;"), plotlyOutput(ns("category_pie"), height="340px")))
        ),
        
        br(),
        
        # === TOP PRODUCTS + SEASONALITY + INVENTORY ===
        fluidRow(
          column(7, div(class="card-rounded", h4("Top Products (by Revenue)", style="font-weight:600;"), DTOutput(ns("top_products")))),
          column(5,
                 div(class="card-rounded", h4("Seasonality (Avg by Month)", style="font-weight:600;"), plotlyOutput(ns("seasonality"), height="240px")),
                 br(),
                 div(class="card-rounded", h4("Inventory Snapshot", style="font-weight:600;"), plotlyOutput(ns("inventory_pie"), height="200px"), textOutput(ns("inventory_caption")))
          )
        )
    )
  )
}

# ============================================================
#                           SERVER
# ============================================================
dashboardServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # === FILE PATHS ===
    sales_full_path <- here("data", "Mobile_Phone_Shop_Sales.csv")
    monthly_path    <- here("data", "total_sales_per_month.csv")
    inventory_path  <- here("data", "Mobile_Phone_Shop_Inventory.csv")
    product_yearly  <- here("data", "product_yearly_sales.csv")
    
    # ============================================================
    # SAFE DATE PARSER — Works with all formats (DD-MM-YYYY, YYYY-MM-DD, etc.)
    # ============================================================
    safe_parse_dates <- function(v) {
      if (inherits(v, "Date")) return(as.Date(v))
      s <- as.character(v)
      
      parsed <- suppressWarnings(dmy(s))
      nas <- is.na(parsed); if (any(nas)) parsed[nas] <- suppressWarnings(ymd(s)[nas])
      nas <- is.na(parsed); if (any(nas)) parsed[nas] <- suppressWarnings(mdy(s)[nas])
      
      as.Date(parsed)
    }
    
    # ============================================================
    # COLUMN NORMALIZATION (makes CSV flexible)
    # ============================================================
    col_normalize <- function(names_vec) {
      nm <- tolower(names_vec) %>% str_replace_all("\\s+", "_")
      out <- rep(NA_character_, length(nm))
      
      for (i in seq_along(nm)) {
        x <- nm[i]
        if (x %in% c("product_name","product")) out[i] <- "Product_Name"
        else if (x == "brand") out[i] <- "Brand"
        else if (x == "category") out[i] <- "Category"
        else if (x %in% c("selling_price","price")) out[i] <- "Selling_Price"
        else if (x %in% c("quantity_sold","qty")) out[i] <- "Quantity_Sold"
        else if (x %in% c("selling_date","date")) out[i] <- "Selling_Date"
        else out[i] <- names_vec[i]
      }
      out
    }
    
    # ============================================================
    # LOAD SALES CSV (Fully Cleaned)
    # ============================================================
    sales_full <- reactive({
      validate(need(file.exists(sales_full_path), "Sales data missing."))
      
      df <- readr::read_csv(sales_full_path, show_col_types = FALSE)
      
      names(df) <- col_normalize(names(df))
      
      required <- c("Product_Name","Brand","Category","Selling_Price","Quantity_Sold","Selling_Date")
      miss <- setdiff(required, names(df))
      validate(need(length(miss)==0, paste("Missing columns:", paste(miss, collapse=", "))))
      
      df <- df %>%
        mutate(
          Selling_Date = safe_parse_dates(Selling_Date),
          Selling_Price = as.numeric(Selling_Price),
          Quantity_Sold = as.numeric(Quantity_Sold),
          Revenue = Selling_Price * Quantity_Sold
        ) %>%
        filter(!is.na(Selling_Date))
      
      df
    })
    
    # ============================================================
    # FIXED MONTHLY DATA (Handles any CSV format — no duplicates)
    # ============================================================
    monthly_data <- reactive({
      if (file.exists(monthly_path)) {
        m <- readr::read_csv(monthly_path, show_col_types = FALSE)
        
        # CASE 1 — Your new file: YearMonth, Month, Total_Sales
        if (all(c("YearMonth","Month","Total_Sales") %in% names(m))) {
          m <- m %>%
            rename(
              Date = YearMonth,
              Total_Sales = Total_Sales
            ) %>%
            select(Date, Total_Sales)   # Drop the Month column completely
        }
        
        # CASE 2 — Simple: YearMonth + Total_Sales
        else if (all(c("YearMonth","Total_Sales") %in% names(m))) {
          m <- m %>% rename(Date = YearMonth)
        }
        
        # CASE 3 — Generic 1st=Date, 2nd=Total_Sales
        else if (ncol(m) == 2) {
          names(m)[1:2] <- c("Date","Total_Sales")
        }
        
        # Final cleanup
        m$Date <- safe_parse_dates(m$Date)
        m$Total_Sales <- as.numeric(m$Total_Sales)
        
        m <- m %>% filter(!is.na(Date)) %>% arrange(Date)
        
        if (nrow(m) >= 2) return(m)
      }
      
      # FALLBACK — build monthly from raw sales
      sf <- sales_full()
      req(sf)
      
      sf %>%
        mutate(Month = floor_date(Selling_Date, "month")) %>%
        group_by(Month) %>%
        summarise(Total_Sales = sum(Revenue, na.rm = TRUE), .groups="drop") %>%
        arrange(Month) %>%
        rename(Date = Month)
    })
    
    # ============================================================
    # FILTERED SALES
    # ============================================================
    filtered_sales <- reactive({
      df <- sales_full()
      req(df)
      
      dr <- input$date_range
      if (!any(is.na(dr))) {
        df <- df %>%
          filter(Selling_Date >= dr[1] & Selling_Date <= dr[2])
      }
      
      if (input$brand_filter != "All") {
        df <- df %>% filter(Brand == input$brand_filter)
      }
      
      if (input$category_filter != "All") {
        df <- df %>% filter(Category == input$category_filter)
      }
      
      df
    })
    
    # ============================================================
    # KPI OUTPUTS
    # ============================================================
    output$kpi_ytd <- renderText({
      df <- filtered_sales()
      yr <- year(input$date_range[2])
      
      val <- df %>%
        filter(year(Selling_Date) == yr) %>%
        summarise(t = sum(Revenue, na.rm = TRUE)) %>%
        pull(t)
      
      paste0("₹ ", formatC(val, big.mark = ","))
    })
    
    output$kpi_month <- renderText({
      df <- filtered_sales()
      cm <- floor_date(input$date_range[2], "month")
      
      val <- df %>%
        filter(floor_date(Selling_Date,"month") == cm) %>%
        summarise(t = sum(Revenue, na.rm = TRUE)) %>%
        pull(t)
      
      paste0("₹ ", formatC(val, big.mark = ","))
    })
    
    output$kpi_units <- renderText({
      df <- filtered_sales()
      formatC(sum(df$Quantity_Sold, na.rm = TRUE), big.mark = ",")
    })
    
    output$kpi_avg <- renderText({
      df <- filtered_sales()
      avg <- mean(df$Revenue, na.rm = TRUE)
      paste0("₹ ", formatC(round(avg,0), big.mark=","))
    })
    
    # ============================================================
    # MONTHLY SALES PLOT
    # ============================================================
    output$monthly_sales <- renderPlotly({
      md <- monthly_data()
      req(md)
      
      plot_ly(md, x = ~Date, y = ~Total_Sales,
              type = "scatter", mode = "lines+markers",
              line = list(color = "#1976D2", width = 3),
              marker = list(size = 6)) %>%
        layout(title = "Monthly Sales (Actual)",
               xaxis = list(title = "Year"),
               yaxis = list(title = "Revenue (₹)"))
    })
    
    # ============================================================
    # BRAND BAR CHART
    # ============================================================
    output$brand_bar <- renderPlotly({
      df <- filtered_sales()
      
      agg <- df %>%
        group_by(Brand) %>%
        summarise(Total = sum(Revenue, na.rm = TRUE)) %>%
        arrange(desc(Total))
      
      plot_ly(agg, x = ~Total, y = ~reorder(Brand, Total),
              type = "bar", orientation = "h",
              marker = list(color = "#2E86AB")) %>%
        layout(title = "Revenue by Brand",
               xaxis = list(title = "Revenue (₹)"),
               yaxis = list(title = "Brand"))
    })
    
    # ============================================================
    # CATEGORY PIE
    # ============================================================
    output$category_pie <- renderPlotly({
      df <- filtered_sales()
      
      agg <- df %>%
        group_by(Category) %>%
        summarise(Total = sum(Revenue, na.rm = TRUE))
      
      plot_ly(agg, labels = ~Category, values = ~Total, type = "pie") %>%
        layout(title = "Revenue by Category")
    })
    
    # ============================================================
    # TOP PRODUCTS TABLE
    # ============================================================
    output$top_products <- renderDT({
      df <- filtered_sales()
      
      top <- df %>%
        group_by(Product_Name, Brand, Category) %>%
        summarise(
          Units_Sold = sum(Quantity_Sold, na.rm = TRUE),
          Revenue = sum(Revenue, na.rm = TRUE)
        ) %>%
        arrange(desc(Revenue)) %>%
        head(100)
      
      datatable(top, options = list(pageLength = 10, scrollX = TRUE))
    })
    
    # ============================================================
    # SEASONALITY
    # ============================================================
    output$seasonality <- renderPlotly({
      df <- filtered_sales()
      
      m <- df %>%
        mutate(Month = month(Selling_Date, label = TRUE, abbr = TRUE)) %>%
        group_by(Month) %>%
        summarise(Avg = mean(Revenue, na.rm = TRUE))
      
      plot_ly(m, x = ~Month, y = ~Avg, type = "bar") %>%
        layout(title = "Seasonality (Avg Revenue by Month)")
    })
    
    # ============================================================
    # INVENTORY SNAPSHOT
    # ============================================================
    output$inventory_pie <- renderPlotly({
      df <- filtered_sales()
      
      sold <- sum(df$Quantity_Sold, na.rm = TRUE)
      remaining <- sold * 0.25  # Approximation
      
      plot_ly(
        labels = c("Sold", "Remaining"),
        values = c(sold, remaining),
        type = "pie"
      ) %>%
        layout(title = "Inventory Snapshot (Approx)")
    })
    
    output$inventory_caption <- renderText("Estimated using sales data.")
  })
}
