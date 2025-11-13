# ============================================================
# modules/billing_module.R — Billing & Invoice System
# ============================================================

library(shiny)
library(tidyverse)
library(DT)
library(here)

billingUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(
        12,
        h2(icon("file-invoice-dollar"), " Billing / Invoice"),
        style = "text-align:center; font-weight:bold; margin-bottom:20px;"
      )
    ),
    
    # --- Product Selection & Controls ---
    fluidRow(
      column(
        5,
        selectInput(ns("select_product"), "🛍️ Select Product (from Inventory):", choices = NULL),
        numericInput(ns("qty"), "📦 Quantity:", value = 1, min = 1),
        numericInput(ns("gst"), "💰 GST (%)", value = 18, min = 0, max = 100),
        actionButton(ns("add_line"), "➕ Add to Invoice", class = "btn btn-primary", style = "width:100%; margin-top:10px;")
      ),
      column(
        7,
        div(
          style = "background:#fff; padding:20px; border-radius:12px; 
                   box-shadow:0 4px 12px rgba(0,0,0,0.08); margin-top:10px;",
          h4("🧾 Invoice Preview", style = "font-weight:bold; text-align:center;"),
          actionButton(ns("print_invoice"), "🖨️ Print / Save as PDF", class = "btn btn-success", style = "width:100%;")
        )
      )
    ),
    
    br(),
    # --- Invoice Table ---
    fluidRow(
      column(12, DTOutput(ns("invoice_table")))
    ),
    br(),
    # --- Total Summary ---
    fluidRow(
      column(12, h4(textOutput(ns("invoice_total")), style = "text-align:right; font-weight:bold; margin-right:30px;"))
    ),
    
    # --- Print Styling ---
    tags$head(
      tags$style(HTML("
        @media print {
          body * { visibility: hidden; }
          .print-area, .print-area * { visibility: visible; }
          .print-area { position: absolute; left: 0; top: 0; width: 100%; }
        }
      "))
    ),
    
    # --- JavaScript Handler for Filename ---
    tags$script(HTML("
      Shiny.addCustomMessageHandler('printPage', function(message) {
        const title = document.title;
        document.title = message.filename || 'invoice';
        window.print();
        document.title = title;
      });
    "))
  )
}

billingServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    inv_path <- here::here("data", "Mobile_Phone_Shop_Sales.csv")
    
    # --- Reactive Invoice Storage ---
    invoice_store <- reactiveVal(
      tibble(
        Product = character(),
        Unit_Price = numeric(),
        Qty = integer(),
        GST = numeric(),
        Line_Total = numeric()
      )
    )
    
    # --- Load Inventory Products ---
    observe({
      if (!file.exists(inv_path)) {
        updateSelectInput(session, "select_product", choices = c("No inventory file found"))
        return()
      }
      
      inv <- read_csv(inv_path, show_col_types = FALSE)
      inv <- inv %>%
        mutate(Unit_Price = ifelse(!is.na(Selling_Price) & Selling_Price > 0, Selling_Price, Purchase_Price)) %>%
        filter(!is.na(Product_Name))
      
      choices <- set_names(inv$Product_Name, inv$Product_Name)
      updateSelectInput(session, "select_product", choices = choices)
      session$userData$inventory <- inv
    })
    
    # --- Add Selected Item to Invoice ---
    observeEvent(input$add_line, {
      inv <- session$userData$inventory
      req(inv)
      sel <- input$select_product
      row <- inv %>% filter(Product_Name == sel) %>% slice(1)
      
      if (nrow(row) == 0) {
        showNotification("❌ Product not found in inventory!", type = "error")
        return()
      }
      
      unit <- as.numeric(row$Unit_Price)
      qty <- as.integer(input$qty)
      gst <- as.numeric(input$gst)
      
      line_total <- (unit * qty) * (1 + gst / 100)
      
      new_line <- tibble(
        Product = sel,
        Unit_Price = unit,
        Qty = qty,
        GST = gst,
        Line_Total = line_total
      )
      
      invoice_store(bind_rows(invoice_store(), new_line))
      showNotification(paste0("✅ Added ", sel, " to invoice."))
    })
    
    # --- Invoice Table ---
    output$invoice_table <- renderDT({
      dat <- invoice_store()
      if (nrow(dat) == 0) {
        return(datatable(tibble(Message = "No items in invoice yet."),
                         options = list(dom = 't', paging = FALSE)))
      }
      
      datatable(
        dat %>% mutate(Unit_Price = round(Unit_Price, 2), Line_Total = round(Line_Total, 2)),
        options = list(pageLength = 10, autoWidth = TRUE, searching = FALSE),
        rownames = FALSE
      )
    })
    
    # --- Invoice Total ---
    output$invoice_total <- renderText({
      dat <- invoice_store()
      total <- sum(dat$Line_Total, na.rm = TRUE)
      gst_total <- sum(dat$Line_Total - (dat$Unit_Price * dat$Qty), na.rm = TRUE)
      subtotal <- total - gst_total
      
      paste0(
        "Subtotal: ₹ ", formatC(round(subtotal, 2), format = "f", big.mark = ","),
        " | GST: ₹ ", formatC(round(gst_total, 2), format = "f", big.mark = ","),
        " | Grand Total: ₹ ", formatC(round(total, 2), format = "f", big.mark = ",")
      )
    })
    
    # --- Print / Save Invoice ---
    observeEvent(input$print_invoice, {
      invoice_no <- format(Sys.time(), "%Y%m%d%H%M%S")
      filename <- paste0("Invoice_", invoice_no, "_SmartTech")
      session$sendCustomMessage("printPage", list(filename = filename))
    })
  })
}
