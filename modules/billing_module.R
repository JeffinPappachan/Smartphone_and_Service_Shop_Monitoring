# ============================================================
# Billing Module — Clean Final Version (Matches Your Dataset)
# ============================================================

library(shiny)
library(tidyverse)
library(lubridate)
library(DT)
library(here)

billingUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$style("
      .bill-card { 
        background:white; padding:20px; border-radius:12px; 
        box-shadow:0 8px 22px rgba(0,0,0,0.08);
      }
    "),
    
    fluidPage(
      h2("💳 Billing - ABC Phone Shop", style="font-weight:700;"),
      h5("GSTIN: 32ABCDE1234F1Z5", style="color:#555; margin-top:-8px;"),
      br(),
      
      fluidRow(
        column(
          5,
          div(class="bill-card",
              h4("🛒 Add Item"),
              selectInput(ns("product_select"), "Select Product:", choices = c()),
              numericInput(ns("qty"), "Quantity", value = 1, min = 1),
              actionButton(ns("add_btn"), "Add Item", class="btn btn-primary btn-block")
          )
        ),
        
        column(
          7,
          div(class="bill-card",
              h4("🧾 Bill Summary"),
              DTOutput(ns("bill_table")),
              br(),
              h3(textOutput(ns("total_amount")))
          )
        )
      )
    )
  )
}

billingServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # -----------------------------------------------------
    # Load Inventory
    # -----------------------------------------------------
    inventory_path <- here("data", "Mobile_Phone_Shop_Inventory.csv")
    
    inventory <- reactive({
      if (!file.exists(inventory_path)) {
        showModal(modalDialog("Inventory file missing!", easyClose=TRUE))
        return(NULL)
      }
      
      read_csv(inventory_path, show_col_types = FALSE) %>%
        mutate(
          Product_Name = as.character(Product_Name),
          Brand = as.character(Brand),
          Category = as.character(Category),
          Purchase_Price = as.numeric(Purchase_Price),
          Quantity_Bought = as.integer(Quantity_Bought),
          Buying_Date = suppressWarnings(dmy(Buying_Date))
        )
    })
    
    # Populate dropdown
    observe({
      df <- inventory()
      req(df)
      updateSelectInput(session, "product_select",
                        choices = sort(unique(df$Product_Name)))
    })
    
    # -----------------------------------------------------
    # Bill Items Storage
    # -----------------------------------------------------
    bill_items <- reactiveVal(tibble(
      Product = character(),
      Qty = numeric(),
      Unit_Price = numeric(),
      Subtotal = numeric()
    ))
    
    # -----------------------------------------------------
    # Add Item Button
    # -----------------------------------------------------
    observeEvent(input$add_btn, {
      df <- inventory(); req(df)
      
      prod <- input$product_select
      qty  <- input$qty
      
      item <- df %>% filter(Product_Name == prod)
      req(nrow(item) == 1)
      
      base_price <- item$Purchase_Price
      
      margin <- 0.25
      gst <- 0.18
      
      selling_price <- base_price * (1 + margin) * (1 + gst)
      
      new_row <- tibble(
        Product = prod,
        Qty = qty,
        Unit_Price = round(selling_price, 2),
        Subtotal = round(selling_price * qty, 2)
      )
      
      bill_items(bind_rows(bill_items(), new_row))
    })
    
    # -----------------------------------------------------
    # Table Output
    # -----------------------------------------------------
    output$bill_table <- renderDT({
      datatable(bill_items(), options=list(pageLength=5, scrollX=TRUE))
    })
    
    # -----------------------------------------------------
    # Total Output
    # -----------------------------------------------------
    output$total_amount <- renderText({
      df <- bill_items()
      if (nrow(df) == 0) return("Grand Total: ₹ 0")
      total <- sum(df$Subtotal)
      paste0("Grand Total: ₹ ", formatC(total, big.mark=","))
    })
  })
}
