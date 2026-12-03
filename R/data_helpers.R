library(dplyr)

matches_filter <- function(column, selected_value = NULL) {
  if(is.null(selected_value) || length(selected_value) == 0 ||
     is.na(selected_value) || selected_value == "")
    return(rep(TRUE, length(column)))
  
  vapply(as.character(column), function(x) {
    if(is.na(x) || x == "")
      return(FALSE)
    values <- trimws(unlist(strsplit(x, ";")))
    selected_value %in% values
  }, logical(1))
}

filter_entries <- function(data,
                           concept = NULL,
                           concept2 = NULL,
                           concept_details = NULL,
                           center = NULL,
                           unit_of_analysis = NULL) {
  
  data <- data[matches_filter(data$Concept, concept), , drop = FALSE]
  data <- data[matches_filter(data$Concept, concept2), , drop = FALSE]
  data <- data[matches_filter(data$Concept.Details, concept_details), , drop = FALSE]
  data <- data[matches_filter(data$Center, center), , drop = FALSE]
  data <- data[matches_filter(data$Unit.of.Analysis, unit_of_analysis), , drop = FALSE]
  
  data
}

get_columns <- function(data, column, default_label) {
  values <- data[[column]] %>%
    na.omit() %>%
    (\(x) x[x != ""])() %>%
    paste(collapse = ";") %>%
    strsplit(";") %>%
    unlist() %>%
    trimws() %>%
    unique() %>%
    sort()
  
  c(default_label, values)
}

get_concepts <- function(data) 
  get_columns(data, "Concept", "All Concepts")

get_concept_details <- function(data)
  get_columns(data, "Concept.Details", "All Details")

get_centers <- function(data)
  get_columns(data, "Center", "All Centers")

get_units_of_analysis <- function(data)
  get_columns(data, "Unit.of.Analysis", "All Units")

format_entry_details <- function(data) {
  data.frame(Column = names(data),
             Value = vapply(data, function(x) {
               if(is.na(x[1])) "" else as.character(x[1])
             }, character(1)),
             stringsAsFactors = FALSE)
}
