# app.R — Final Clean Version (Corrected)

library(shiny)
library(shinythemes)
library(here)

# Load modules
source("modules/inventory_module.R")
source("modules/dashboard_module.R")
source("modules/prediction_module.R")
source("modules/operations_module.R")
source("modules/billing_module.R")
source("3_forecast_helper.R")

ui <- navbarPage(
  title = div("📱 Mobile Phone & Accessories Shop Monitoring System"),
  theme = shinytheme("flatly"),
  
  # -----------------------------------------------
  # GLOBAL HEADER (CSS + JS)
  # -----------------------------------------------
  header = tagList(
    tags$head(
      tags$link(rel="stylesheet", href="style.css"),
      tags$script(HTML("
        function toggleDark() {
          document.body.classList.toggle('dark-mode');
        }
      "))
    ),
    
    # Dark Mode Toggle Button
    tags$button(
      "🌙 Dark Mode", 
      onclick = "toggleDark()", 
      style = "
        margin-right:20px; 
        margin-top:12px; 
        padding:6px 14px; 
        border-radius:8px; 
        background:#1f2d3d; 
        color:white; 
        border:none; 
        float:right;
      "
    )
  ),
  
  # -----------------------------------------------
  # TABS
  # -----------------------------------------------
  tabPanel("🏬 Inventory", inventoryUI("inventory_tab")),
  tabPanel("📊 Dashboard", dashboardUI("dashboard_tab")),
  tabPanel("🔮 Prediction", predictionUI("prediction_tab")),
  tabPanel("🛠️ Operations & Services", operationsUI("operations_tab")),
  tabPanel("💳 Billing", billingUI("billing_tab"))
)

server <- function(input, output, session) {
  inventoryServer("inventory_tab")
  dashboardServer("dashboard_tab")
  predictionServer("prediction_tab")
  operationsServer("operations_tab")
  billingServer("billing_tab")
}

shinyApp(ui, server)
