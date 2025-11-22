# modules/inventory_module.R
# ============================================================
# Inventory Module — Dynamic Category-Based Icons Version
# ============================================================

library(shiny)
library(tidyverse)
library(lubridate)
library(DT)
library(here)

# -----------------------------------------------------------
# CATEGORY → ICON MAPPING FUNCTION
# -----------------------------------------------------------
getCategoryIcon <- function(category) {
  
  category <- tolower(trimws(category))
  
  # Smartphones
  if (category %in% c("smartphone", "mobile", "phone"))
    return("https://img.icons8.com/color/96/smartphone-tablet.png")
  
  # Accessories
  if (category %in% c("accessory", "charger", "charger cable", 
                      "earphones", "headset", "bluetooth earphones"))
    return("https://img.icons8.com/color/96/electronics.png")
  
  # Tablets
  if (category %in% c("tablet"))
    return("https://img.icons8.com/color/96/tablet.png")
  
  # Smartwatch / Wearable
  if (category %in% c("smartwatch", "wearable"))
    return("https://img.icons8.com/color/96/smart-watch.png")
  
  # Laptops
  if (category %in% c("laptop", "notebook"))
    return("https://img.icons8.com/color/96/laptop.png")
  
  # Default shop icon (Fallback)
  return("https://img.icons8.com/color/96/shop.png")
}

# -----------------------------------------------------------
#                           UI
# -----------------------------------------------------------
inventoryUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(12, h2(icon("warehouse"), " Inventory Management"))
    ),
    br(),
    
    fluidRow(
      column(
        3,
        selectInput(ns("category_filter"), "Filter by Category:",
                    choices = c("All")),
        checkboxInput(ns("show_table"), "Show Full Inventory Table", FALSE)
      ),
      column(
        9,
        uiOutput(ns("cards_ui"))
      )
    ),
    
    br(),
    
    fluidRow(
      column(
        12,
        conditionalPanel(
          sprintf("input['%s']==true", ns("show_table")),
          DTOutput(ns("inventory_table"))
        )
      )
    )
  )
}

# -----------------------------------------------------------
#                           SERVER
# -----------------------------------------------------------
inventoryServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # -----------------------------------------------------------
    # LOAD INVENTORY CSV
    # -----------------------------------------------------------
    inv_path <- here("data", "Mobile_Phone_Shop_Inventory.csv")
    
    inventory_df <- reactive({
      if (!file.exists(inv_path)) {
        showModal(modalDialog(
          title = "❌ Inventory File Missing",
          paste("Place 'Mobile_Phone_Shop_Inventory.csv' inside:", dirname(inv_path)),
          easyClose = TRUE
        ))
        return(NULL)
      }
      
      df <- read_csv(inv_path, show_col_types = FALSE) %>%
        mutate(
          Product_Name = as.character(Product_Name),
          Brand = as.character(Brand),
          Category = as.character(Category),
          Purchase_Price = as.numeric(Purchase_Price),
          Quantity_Bought = as.integer(Quantity_Bought),
          Buying_Date = suppressWarnings(dmy(Buying_Date))
        )
      
      return(df)
    })
    
    # -----------------------------------------------------------
    # UPDATE CATEGORY FILTER
    # -----------------------------------------------------------
    observeEvent(inventory_df(), {
      df <- inventory_df()
      req(df)
      cats <- c("All", sort(unique(df$Category)))
      updateSelectInput(session, "category_filter", choices = cats)
    })
    
    # -----------------------------------------------------------
    # FILTER INVENTORY BY CATEGORY
    # -----------------------------------------------------------
    filtered_data <- reactive({
      df <- inventory_df()
      req(df)
      
      if (input$category_filter == "All") return(df)
      
      df %>% filter(Category == input$category_filter)
    })
    
    # -----------------------------------------------------------
    # INVENTORY CARDS WITH DYNAMIC ICONS
    # -----------------------------------------------------------
    output$cards_ui <- renderUI({
      df <- filtered_data()
      req(df)
      
      df <- df %>% filter(Quantity_Bought > 0)
      
      if (nrow(df) == 0) {
        return(div(class = "alert alert-info", 
                   "No items available under this category."))
      }
      
      rows <- split(df, ceiling(seq_len(nrow(df)) / 4))
      
      tagList(
        lapply(rows, function(row_df) {
          fluidRow(
            lapply(1:nrow(row_df), function(i) {
              item <- row_df[i, ]
              
              # Get icon dynamically
              icon_url <- getCategoryIcon(item$Category)
              
              column(
                3,
                div(
                  style = "
                    background:#fff; 
                    border-radius:12px; 
                    padding:18px; 
                    box-shadow:0 6px 18px rgba(0,0,0,0.08); 
                    margin-bottom:12px;
                  ",
                  tags$img(
                    src = icon_url,
                    width = "64", 
                    style = "display:block;margin:auto;"
                  ),
                  h4(item$Product_Name, 
                     style="text-align:center; margin-top:10px; font-weight:600;"),
                  p(paste("Brand:", item$Brand), style="text-align:center;"),
                  p(paste("Category:", item$Category), style="text-align:center;"),
                  p(paste("Qty in Stock:", item$Quantity_Bought), 
                    style="text-align:center;"),
                  p(
                    paste("Purchase Price: ₹", formatC(item$Purchase_Price, 
                                                       big.mark=",")),
                    style="text-align:center;"
                  )
                )
              )
            })
          )
        })
      )
    })
    
    # -----------------------------------------------------------
    # FULL INVENTORY TABLE
    # -----------------------------------------------------------
    output$inventory_table <- renderDT({
      df <- inventory_df()
      req(df)
      
      df <- df %>% mutate(Buying_Date = as.character(Buying_Date))
      
      datatable(df, options = list(pageLength = 10, scrollX = TRUE))
    })
  })
}
