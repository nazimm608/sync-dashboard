library(dplyr)

matches_filter <- function(column, selected_value) {
  if(is.null(selected_value) || selected_value == "")
    return(rep(TRUE, length(column)))
  
  vapply(column, function(x) {
    if(is.na(x) || x == "")
      return(FALSE)
    selected_value %in% trimws(unlist(strsplit(x, ";")))
  }, logical(1))
}

filter_entries <- function(data,
                           concept = NULL,
                           concept2 = NULL,
                           concept_details = NULL,
                           center = NULL,
                           unit_of_analysis = NULL) {
  
  data <- data %>% 
    subset(matches_filter(data$concept, concept)) %>%
    subset(matches_filter(data$concept, concept2)) %>%
    subset(matches_filter(data$concept_details, concept_details)) %>%
    subset(matches_filter(data$center, center)) %>%
    subset(matches_filter(data$unit_of_analysis, unit_of_analysis))
  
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
  get_columns(data, "concept", "All Concepts")

get_concept_details <- function(data)
  get_columns(data, "concept_details", "All Details")

get_centers <- function(data)
  get_columns(data, "center", "All Centers")

get_units_of_analysis <- function(data)
  get_columns(data, "unit_of_analysis", "All Units")
