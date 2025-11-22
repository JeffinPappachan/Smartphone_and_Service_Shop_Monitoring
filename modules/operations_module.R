# modules/operations_module.R
library(shiny)
library(tidyverse)
library(uuid)
library(here)

operationsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(12, h2(icon("clipboard-list"), " Operations & Services"), style = "text-align:center;")
    ),
    br(),
    fluidRow(
      column(6,
             h4("Add Item"),
             selectInput(ns("item_type"), "Type:", choices = c("Operation","Service")),
             textInput(ns("item_name"), "Name:"),
             textInput(ns("item_code"), "Code (optional):"),
             selectInput(ns("assigned_to"), "Assign to:", choices = c("employee1","employee2","employee3")),
             selectInput(ns("status"), "Status:", choices = c("Pending","In Progress","Completed")),
             actionButton(ns("add_item"), "Add", class = "btn-success")
      ),
      column(6, h4("Existing Items"), uiOutput(ns("items_ui")))
    )
  )
}

operationsServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    store_path <- here("data","operations_services.rds")
    
    items <- reactiveVal({
      if (file.exists(store_path)) readRDS(store_path) else tibble(id=character(), type=character(), name=character(),
                                                                   code=character(), assigned_to=character(), status=character(), created=as.Date(character()))
    })
    
    observeEvent(input$add_item, {
      req(input$item_name)
      id <- UUIDgenerate()
      code <- ifelse(input$item_code== "", paste0(ifelse(input$item_type=="Service","SVC","OP"), "-", substr(id,1,6)), input$item_code)
      new <- tibble(id=id, type=input$item_type, name=input$item_name, code=code,
                    assigned_to=input$assigned_to, status=input$status, created=Sys.Date())
      updated <- bind_rows(items(), new)
      items(updated)
      saveRDS(updated, store_path)
      showNotification("Added", type="message")
      updateTextInput(session, "item_name", value = "")
      updateTextInput(session, "item_code", value = "")
    })
    
    output$items_ui <- renderUI({
      df <- items()
      if (nrow(df)==0) return(div("No items yet."))
      tagList(lapply(1:nrow(df), function(i){
        it <- df[i,]
        div(style="background:#fff; padding:12px; border-radius:10px; margin-bottom:8px;",
            tags$strong(sprintf("[%s] %s", it$code, it$name)),
            tags$p(sprintf("Type: %s | Assigned: %s | Status: %s", it$type, it$assigned_to, it$status)),
            actionButton(ns(paste0("del_", it$id)), "Delete", class="btn-sm btn-danger")
        )
      }))
    })
    
    observe({
      df <- items()
      lapply(df$id, function(iid) {
        observeEvent(input[[paste0("del_", iid)]], {
          updated <- items() %>% filter(id != iid)
          items(updated)
          saveRDS(updated, store_path)
          showNotification("Deleted", type="message")
        }, ignoreInit = TRUE)
      })
    })
  })
}
