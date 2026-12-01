library(shiny)
library(DT)

# ----------------------------
# SOURCE HELPER SCRIPTS
# ----------------------------
source("github_helpers.R")
source("data_helpers.R")

# ----------------------------
# UI
# ----------------------------
ui <- fluidPage(titlePanel("Sync Database"),
                uiOutput("page_content"))

# ----------------------------
# SERVER
# ----------------------------
initial_data <- load_github_database()
