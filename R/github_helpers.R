library(httr)

load_github_database <- function() {
  url <- paste0("https://raw.githubusercontent.com/nazimm608/sync-dashboard/main/",
                "data/combined_data_adj.csv")
  
  response <- httr::GET(url)
  
  if(status_code(response) != 200) 
    stop("GitHub request failed: ", status_code(response))
  
  csv_text <- content(response, 
                      as = "text",
                      encoding = "UTF-8")
  
  data <- read.csv(text = csv_text,
                   stringsAsFactors = FALSE,
                   check.names = FALSE)
  
  # Add a unique ID to each row
  data$id <- seq_len(nrow(data))
  
  data
}
