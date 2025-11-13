# ============================================================
# modules/operations_module.R — Operations & Services Module
# ============================================================

library(shiny)
library(tidyverse)
library(uuid)
library(here)

operationsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(12, 
             h2(icon("clipboard-list"), " Operations & Services"),
             style = "text-align:center; font-weight:bold; margin-bottom:20px;")
    ),
    
    fluidRow(
      column(
        12,
        div(
          style = "background:#f9f9f9; padding:20px; border-radius:10px; 
                   box-shadow:0 3px 10px rgba(0,0,0,0.05); margin-bottom:20px;",
          h4("➕ Add New Entry", style = "font-weight:bold;"),
          fluidRow(
            column(3, selectInput(ns("item_type"), "Type:", choices = c("Operation", "Service"))),
            column(3, textInput(ns("item_name"), "Name:")),
            column(2, textInput(ns("item_code"), "Code (optional):")),
            column(2, selectInput(ns("assigned_to"), "Assign to:",
                                  choices = c("employee1","employee2","employee3","employee4"))),
            column(2, selectInput(ns("status"), "Status:",
                                  choices = c("Pending","In Progress","Completed")))
          ),
          div(style = "text-align:right;",
              actionButton(ns("add_item"), "Add", class = "btn btn-success"))
        )
      )
    ),
    
    fluidRow(
      column(12,
             h4("📋 Current Operations & Services", style = "font-weight:bold;"),
             uiOutput(ns("items_ui"))
      )
    )
  )
}

operationsServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    store_path <- here::here("data", "operations_services.rds")
    
    # --- Load existing saved data if present ---
    items <- reactiveVal({
      if (file.exists(store_path)) {
        readRDS(store_path)
      } else {
        tibble(
          id = character(),
          type = character(),
          name = character(),
          code = character(),
          assigned_to = character(),
          status = character(),
          created = as.Date(character())
        )
      }
    })
    
    # --- Add new Operation or Service ---
    observeEvent(input$add_item, {
      req(input$item_name)
      id <- UUIDgenerate()
      code <- ifelse(
        input$item_code == "",
        paste0(ifelse(input$item_type == "Service", "SVC", "OP"), "-", substr(id, 1, 6)),
        input$item_code
      )
      
      new <- tibble(
        id = id,
        type = input$item_type,
        name = input$item_name,
        code = code,
        assigned_to = input$assigned_to,
        status = input$status,
        created = Sys.Date()
      )
      
      updated <- bind_rows(items(), new)
      items(updated)
      saveRDS(updated, store_path)
      
      showNotification("✅ Item added successfully!", type = "message")
      
      updateTextInput(session, "item_name", value = "")
      updateTextInput(session, "item_code", value = "")
    })
    
    # --- Display list of Operations & Services ---
    output$items_ui <- renderUI({
      df <- items()
      if (nrow(df) == 0) {
        return(div(class = "alert alert-info", "No Operations or Services added yet."))
      }
      
      # Sort latest first
      df <- df %>% arrange(desc(created))
      
      tagList(
        lapply(1:nrow(df), function(i) {
          it <- df[i, ]
          div(
            style = "background:#fff; padding:16px; border-radius:12px; 
                     margin-bottom:12px; box-shadow:0 4px 14px rgba(0,0,0,0.08);",
            fluidRow(
              column(9,
                     tags$strong(sprintf("[%s] %s", it$code, it$name)),
                     tags$p(sprintf("Type: %s | Assigned to: %s", it$type, it$assigned_to)),
                     tags$p(sprintf("Status: %s | Created: %s", it$status, format(it$created, "%d-%b-%Y")))
              ),
              column(3, style = "text-align:right;",
                     actionButton(ns(paste0("del_", it$id)), "Delete", 
                                  class = "btn btn-sm btn-danger", style = "margin-top:15px;"))
            )
          )
        })
      )
    })
    
    # --- Dynamic delete handlers ---
    observe({
      df <- items()
      lapply(df$id, function(iid) {
        observeEvent(input[[paste0("del_", iid)]], {
          updated <- items() %>% filter(id != iid)
          items(updated)
          saveRDS(updated, store_path)
          showNotification("🗑️ Item deleted successfully.", type = "warning")
        }, ignoreInit = TRUE)
      })
    })
  })
}
