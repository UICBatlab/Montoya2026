library(httr)

# ================================
# Function 1: List classification runs for a project
# ================================
bc_list_classification_runs <- function(api_key, project_id,
                                        base_url = "https://battycoda.com/simple-api/classification-runs/") {
  # Build base URL with api_key
  url <- paste0(base_url, "?api_key=", api_key)
  
  # Add project_id filter
  query <- list(project_id = project_id)
  
  # Make GET request
  response <- GET(url, query = query)
  
  # Return structured result
  list(
    status = status_code(response),
    content = tryCatch(content(response, "parsed"), error = function(e) content(response, "text"))
  )
}

# ================================
# Function 2: Create a task batch from a classification run
# ================================
bc_create_task_batch <- function(api_key, run_id, name,
                                 description = NULL,
                                 confidence_threshold = NULL,
                                 base_url = "https://battycoda.com/simple-api/classification-runs/") {
  
  # Build URL with run_id + api_key
  url <- paste0(base_url, run_id, "/create-task-batch/?api_key=", api_key)
  
  # Build body
  body_list <- list(name = name)
  if (!is.null(description)) body_list$description <- description
  if (!is.null(confidence_threshold)) body_list$confidence_threshold <- confidence_threshold
  
  # POST request
  response <- POST(url, body = body_list, encode = "multipart")
  
  # Return structured result
  list(
    status = status_code(response),
    content = tryCatch(content(response, "parsed"), error = function(e) content(response, "text"))
  )
}

# ================================
# Example workflow
# ================================

# Replace with your values
api_key <- "jlHfMcxWh_Q7f4hVXR56Gp76hZfyOR8jh6xr1uSw"
project_id <- 273

# Step 1: Get classification runs for a project
runs <- bc_list_classification_runs(api_key, project_id)

# Step 2: Filter completed runs
completed_runs <- Filter(function(r) r$status == "completed",
                         runs$content$classification_runs)

# Step 3: Create a task batch for each completed run
results <- lapply(completed_runs, function(run) {
  bc_create_task_batch(
    api_key = api_key,
    run_id = run$id,
    name = paste0("Review Batch for Run ", run$id),
    confidence_threshold = 0.8
  )
})

# Inspect results
print(results)



