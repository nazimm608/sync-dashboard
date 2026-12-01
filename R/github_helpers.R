library(httr)

load_github_database <- function() {
  github_token <- Sys.getenv("GITHUB_PAT")
  
  if(github_token == "")
    stop("GitHub token is not configured.")
  
  url <- paste0("https://api.github.com/repos/nazimm608/sync-dashboard/contents/",
                "data/combined_data_adj.csv")
  
  response <- httr::GET(url,
                  add_headers(Authorization = paste("Bearer", github_token),
                              Accept = "application/vnd.github.raw+json")
                  )
  
  if(status_code(response) != 200) 
    stop("GitHub request failed: ", status_code(response))
  
  csv_text <- content(response, 
                      as = "text",
                      encoding = "UTF-8")
  
  read.csv(text = csv_text,
           stringsAsFactors = FALSE,
           check.names = FALSE)
}
