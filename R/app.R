library(shiny)
library(DT)
library(dplyr)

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
server <- function(input, output, session) {
  # URL parameters
  entry_id <- reactive({
    search <- session$clientData$url_search
    
    if(is.null(search) || search == "")
      return(NULL)
    
    query <- parseQueryString(search)
    query$entry_id
  })
  
  # Initial data
  initial_data <- load_github_database()
  database_data <- reactiveVal(initial_data)
  entries_data <- reactiveVal(initial_data)
  
  concept_choices <- get_concepts(initial_data)
  center_choices <- get_centers(initial_data)
  uoa_choices <- get_units_of_analysis(initial_data)
  
  # Retrieve filtered entries
  get_filtered_entries <- function() {
    selected_concept <- input$concept
    selected_details <- input$concept_details
    selected_center <- input$center
    selected_unit <- input$unit_of_analysis
    
    selected_concept2 <- NULL
    
    # Convert default selections to NULL
    if(is.null(selected_concept) || selected_concept == "All Concepts") 
      selected_concept <- NULL
    
    if(isTRUE(input$add_concept2) && !is.null(input$concept2) && input$concept2 != "All Concepts")
      selected_concept2 <- input$concept2
    
    if(is.null(selected_details) || selected_details == "All Details") 
      selected_details <- NULL
    
    if(is.null(selected_center) || selected_center == "All Centers") 
      selected_center <- NULL
    
    if(is.null(selected_unit) || selected_unit == "All Units")
      selected_unit <- NULL
    
    # Apply local R filtering
    filter_entries(data = database_data(),
                  concept = selected_concept,
                  concept2 = selected_concept2,
                  concept_details = selected_details,
                  center = selected_center,
                  unit_of_analysis = selected_unit)
  }
  
  # Refresh data from GitHub
  observeEvent(input$refresh, {
    # Download latest CSV
    refreshed_data <- load_github_database()
    database_data(refreshed_data)
    updateSelectInput(session, "concept",
                      choices = get_concepts(refreshed_data),
                      selected = "All Concepts")
    updateSelectInput(session, "concept2",
                      choices = get_concepts(refreshed_data),
                      selected = "All Concepts")
    updateSelectInput(session, "center",
                      choices = get_centers(refreshed_data),
                      selected = "All Centers")
    updateSelectInput(session, "unit_of_analysis",
                      choices = get_units_of_analysis(refreshed_data),
                      selected = "All Units")
    updateSelectInput(session, "concept_details",
                      choices = c("All Details"),
                      selected = "All Details")
    
    entries_data(refreshed_data)
  }, ignoreInit = TRUE)
  
  # Filter database entries
  observeEvent(
    list(input$concept,
         input$add_concept2,
         input$concept2,
         input$concept_details,
         input$center,
         input$unit_of_analysis),
    {
      filtered_data <- get_filtered_entries()
      entries_data(filtered_data)
    }, ignoreInit = TRUE)
  
  # Update concept details
  observeEvent(
    list(input$concept, 
         input$add_concept2,
         input$concept2,
         input$center,
         input$unit_of_analysis),
    {
      selected_concept <- input$concept
      selected_concept2 <- NULL
      selected_center <- input$center
      selected_unit <- input$unit_of_analysis
      
      # Convert default selections to NULL
      if(is.null(selected_concept) || selected_concept == "All Concepts")
        selected_concept <- NULL
      
      if(isTRUE(input$add_concept2) && !is.null(input$concept2) && input$concept2 != "")
        selected_concept2 <- input$concept2
      
      if(is.null(selected_center) || selected_center == "All Centers")
        selected_center <- NULL
      
      if(is.null(selected_unit) || selected_unit == "All Units") 
        selected_unit <- NULL
      
      # Get records matching selcted filters
      data <- filter_entries(data = database_data(),
                             concept = selected_concept,
                             concept2 = selected_concept2,
                             center = selected_center,
                             unit_of_analysis = selected_unit)
      
      detail_choices <- get_concept_details(data)
      
      # Preserve current selection if still available
      selected_detail <- isolate(input$concept_details)
      
      if(is.null(selected_detail) || !selected_detail %in% detail_choices)
        selected_detail <- "All Details"
      
      updateSelectInput(session,
                        inputId = "concept_details",
                        choices = detail_choices,
                        selected = selected_detail)
    }, ignoreInit = TRUE)
  
  # Main Page
  output$page_content <- renderUI({
    if(!is.null(entry_id())) {
      # Individual entry detail page
      tagList(h3("Entry Details"),
              tags$a(href = "#",
                     onclick = "window.close(); return false;",
                     "Back to Database Entries"),
              br(), br(),
              DTOutput("entry_details"))
    } else {
      # Main database page
      sidebarLayout(
        sidebarPanel(width = 3,
                     selectInput(inputId = "concept",
                                 label = "Filter by Concept:",
                                 choices = concept_choices,
                                 selected = "All Concepts"),
                     checkboxInput(inputId = "add_concept2",
                                   label = "Query by an additional concept",
                                   value = FALSE),
                     conditionalPanel(condition = "input.add_concept2 == true",
                                      selectInput(inputId = "concept2",
                                                  label = "Additional Concept:",
                                                  choices = concept_choices,
                                                  selected = "All Concepts")),
                     conditionalPanel(condition = "input.concept != 'All Concepts'",
                                      selectInput(inputId = "concept_details",
                                                  label = "Filter by Concept Details:",
                                                  choices = c("All Details"),
                                                  selected = "All Details")),
                     selectInput(inputId = "center",
                                 label = "Filter by Center:",
                                 choices = center_choices,
                                 selected = "All Centers"),
                     selectInput(inputId = "unit_of_analysis",
                                 label = "Unit of Analysis:",
                                 choices = uoa_choices,
                                 selected = "All Units"),
                     checkboxGroupInput(inputId = "display_columns",
                                        label = "Additional Columns to Display:",
                                        choices = c(
                                          "Short.Description" = "Short.Description",
                                          "Variable.Name" = "Variable.Name",
                                          "Question.Name" = "Question.Name",
                                          "Question.Phrasing" = "Question.Phrasing",
                                          "Survey" = "Survey"
                                        ),
                                        selected = c("Short.Description", "Question.Phrasing")),
                     actionButton(inputId = "refresh",
                                  label = "Refresh Data"),
                     downloadButton(outputId = "download_csv",
                                    label = "Download CSV")),
        mainPanel(width = 9,
                  h3("Database Entries"),
                  DTOutput("entries_table"))
      )
    }
  })
  
  # Main database table
  output$entries_table <- renderDT({
    data <- entries_data()
    req(!is.null(data))
    
    if(nrow(data) == 0)
      return(datatable(data, rownames = FALSE))
  
  # Columns displayed in main table
  fixed_columns <- c("id",
                     "Concept", 
                     "Concept.Details",
                     "Unit.of.Analysis",
                     "Center")
  
  selected_columns <- input$display_columns
  display_columns <- c(fixed_columns, selected_columns)
  
  # Verify requested columns exist
  #missing_columns <- setdiff(display_columns, names(data))
  
  #validate(need(length(missing_columns) == 0,
  #              paste("Missing columns:",
  #                    paste(missing_columns, collapse = ", "))))
  
  # Select columns for display
  display_data <- data[, display_columns, drop = FALSE]
  
  datatable(display_data,
            rownames = TRUE,
            colnames = c("#", names(display_data)),
            selection = "none",
            filter = "none",
            
            options = list(pageLength = 10,
                           scrollX = FALSE,
                           autoWidth = TRUE,
                           columnDefs = list(
                             list(targets = 0,
                                  searchable = FALSE,
                                  orderable = FALSE))),
                           
                           callback = JS("// Open individual entry when a row is clicked
                            table.on('click', 'tbody tr', function() {
                              var rowData = table.row(this).data();
                            
                              if(!rowData) return;
                              
                              var entryId = rowData[1];
                              var url = window.location.pathname +
                                        '?entry_id=' +
                                        encodeURIComponent(entryId);
                            
                              window.open(url, '_blank');
                            });"))
            })
  
  # Retrieve individual entry 
  detail_entry <- reactive({
    req(entry_id())
    
    data <- database_data()
    
    data <- data[as.character(data$id) == as.character(entry_id()),
                 ,
                 drop = FALSE]

    data
  })
  
  # Display individual entry
  output$entry_details <- renderDT({
    data <- detail_entry()
    
    if(nrow(data) == 0) {
      return(datatable(data.frame(Message = "No entry found for the selected ID"),
                       rownames = FALSE,
                       option = list(paging = FALSE,
                                     searching = FALSE,
                                     ordering = FALSE,
                                     info = FALSE)))
    }
    
    # Format the entry
    detail_data <- format_entry_details(data)
    
    datatable(detail_data, 
              rownames = FALSE,
              colnames = c("Column", "Value"),
              options = list(paging = FALSE,
                             searching = FALSE,
                             ordering = FALSE,
                             info = FALSE,
                             scrollX = TRUE,
                             autoWidth = TRUE))
  })
  
  # Download current table as CSV
  output$download_csv <- downloadHandler(
    filename = function() {
      selected_concept <- input$concept
      selected_details <- input$concept_details
      
      selected_concept <- gsub("[^[:alnum:]]+",
                               "_",
                               selected_concept)
      selected_details <- gsub("[^[:alnum:]]+",
                               "_",
                               selected_details)
      
      paste0(selected_concept,
             "_",
             selected_details,
             "_",
             Sys.Date(),
             ".csv")
    },
    
    # Generate CSV file
    content = function(file) {
      data <- entries_data()
      write.csv(data,
                file,
                row.names = FALSE,
                na = "")
    }
  )
  
}
  
# ----------------------------
# RUN APP
# ----------------------------
shinyApp(ui = ui, server = server)
