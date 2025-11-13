# ============================================================
# app.R — Mobile Phone and Accessories Shop Monitoring System
# ============================================================

library(shiny)
library(shinydashboard)
library(shinythemes)
library(tidyverse)
library(plotly)
library(DT)
library(keras3)
library(lubridate)
library(here)

# --- Load Helper and Module Files ---
source("3_forecast_helper.R")
source("modules/inventory_module.R")
source("modules/dashboard_module.R")
source("modules/prediction_module.R")
source("modules/operations_module.R")
source("modules/billing_module.R")

# ============================================================
# UI SECTION
# ============================================================
ui <- navbarPage(
  title = "📱 Mobile Phone & Accessories Shop Monitoring System",
  theme = shinytheme("flatly"),
  tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "style.css")),
  
  # --- Tabs ---
  tabPanel("🏬 Inventory", inventoryUI("inventory_tab")),
  tabPanel("📊 Dashboard", dashboardUI("dashboard_tab")),
  tabPanel("🤖 Prediction", predictionUI("prediction_tab")),
  tabPanel("🧾 Operations & Services", operationsUI("operations_tab")),
  tabPanel("💳 Billing", billingUI("billing_tab"))
)

# ============================================================
# SERVER SECTION
# ============================================================
server <- function(input, output, session) {
  
  # Each module now uses new-style moduleServer()
  inventoryServer("inventory_tab")
  dashboardServer("dashboard_tab")
  predictionServer("prediction_tab")
  operationsServer("operations_tab")
  billingServer("billing_tab")
}

# ============================================================
# LAUNCH APP
# ============================================================
shinyApp(ui, server)
