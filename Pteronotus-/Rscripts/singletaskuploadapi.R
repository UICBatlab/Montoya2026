#testing single run
library(httr)

bc_create_task_batch <- function(api_key, run_id, name,
                                 description = NULL,
                                 confidence_threshold = NULL,
                                 base_url = "https://battycoda.com/simple-api/classification-runs/") {
  
  url <- paste0(base_url, run_id, "/create-task-batch/?api_key=", api_key)
  
  # Only include what the API expects
  body_list <- list(name = name)
  if (!is.null(description)) body_list$description <- description
  if (!is.null(confidence_threshold)) body_list$confidence_threshold <- confidence_threshold
  
  response <- POST(url, body = body_list, encode = "form")
  
  cat("Status code:", status_code(response), "\n")
  cat("Response:\n")
  cat(content(response, "text", encoding = "UTF-8"), "\n")
  
  list(
    status = status_code(response),
    content = tryCatch(content(response, "parsed"), error = function(e) content(response, "text"))
  )
}


test <- bc_create_task_batch(
  api_key = "jlHfMcxWh_Q7f4hVXR56Gp76hZfyOR8jh6xr1uSw",
  run_id = 1776,  # replace with an actual run ID from your list
  name = "Review Batch Test",
  confidence_threshold = 0.8
)

