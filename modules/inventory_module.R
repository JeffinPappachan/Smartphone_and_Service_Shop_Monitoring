# ============================================================
# modules/inventory_module.R — Inventory Management Module
# ============================================================

library(shiny)
library(glue)
library(tidyverse)
library(shinycssloaders)

inventoryUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(12, h2(icon("box-open"), " Current Inventory Overview")),
      column(4,
             selectInput(ns("category_filter"), "Filter by Category:",
                         choices = c("All"), selected = "All")
      )
    ),
    br(),
    fluidRow(
      uiOutput(ns("cards_ui")) %>% withSpinner()
    ),
    br()
  )
}

inventoryServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    inventory_path <- here::here("data", "Mobile_Phone_Shop_Sales.csv")
    inventory <- reactiveVal(NULL)
    
    observe({
      if (!file.exists(inventory_path)) {
        showModal(modalDialog(
          title = "⚠️ Missing Inventory File",
          paste("Place 'Mobile_Phone_Shop_Sales.csv' inside", dirname(inventory_path)),
          easyClose = TRUE, footer = NULL
        ))
        return()
      }
      
      df <- read_csv(inventory_path, show_col_types = FALSE) %>%
        mutate(
          Stock_Status = if_else(is.na(Stock_Status) | Stock_Status == "", "Not Sold", Stock_Status),
          Quantity_Bought = as.integer(Quantity_Bought),
          Quantity_Sold = as.integer(Quantity_Sold)
        )
      
      inventory(df)
      categories <- c("All", sort(unique(df$Category)))
      updateSelectInput(session, "category_filter", choices = categories, selected = "All")
    })
    
    filtered <- reactive({
      req(inventory())
      df <- inventory()
      if (input$category_filter != "All") df <- df %>% filter(Category == input$category_filter)
      df
    })
    
    output$cards_ui <- renderUI({
      df <- filtered()
      req(df)
      
      # Show only Not Sold items
      not_sold <- df %>% filter(tolower(Stock_Status) %in% c("not sold","not_sold","not-sold"))
      if (nrow(not_sold) == 0) {
        return(div(class = "alert alert-info", "No 'Not Sold' products to show."))
      }
      
      # Create rows of 4 cards
      rows <- split(not_sold, ceiling(seq_len(nrow(not_sold)) / 4))
      tagList(
        lapply(rows, function(row_df) {
          fluidRow(
            lapply(seq_len(nrow(row_df)), function(i) {
              item <- row_df[i, ]
              column(
                3,
                div(style = "background: #fff; padding:20px; border-radius:12px; box-shadow:0 6px 18px rgba(0,0,0,0.08); margin:10px;",
                    div(style = "text-align:center;",
                        tags$img(src = "https://img.icons8.com/clouds/100/000000/shop.png", width = 64),
                        h4(item$Product_Name),
                        tags$p(sprintf("Brand: %s", item$Brand)),
                        tags$p(sprintf("Category: %s", item$Category)),
                        tags$p(sprintf("Quantity Bought: %s", item$Quantity_Bought)),
                        span(class = "badge badge-danger", "Not Sold")
                    )
                )
              )
            })
          )
        })
      )
    })
  })
}
