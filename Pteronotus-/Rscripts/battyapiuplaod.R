library(httr)
library(jsonlite)

#uploading wav and pickle files to batty

# Upload a recording
bc_upload <- function(wav_path, pickle_path, species_id, api_key, name=NULL, project_id=NULL,
                      location=NULL, recorded_date=NULL, url="https://your-domain.com") {
  
  # Check file exists
  if (!file.exists(wav_path)) {
    cat("Error: File not found:", wav_path, "\n")
    return(NULL)
  }
  
  if (!file.exists(pickle_path)) {
    cat("Error: File not found:", pickle_path, "\n")
    return(NULL)
  }
  
  # Auto-generate name if not provided
  if (is.null(name)) {
    name <- tools::file_path_sans_ext(basename(wav_path))
  }
  
  cat("Uploading:", basename(wav_path), "->", name, "\n")
  
  # Prepare form data
  body_data <- list(
    name = name,
    species_id = species_id,
    api_key = api_key,
    wav_file = upload_file(wav_path),
    pickle_file = upload_file(pickle_path)
  )
  
  # Add optional fields
  if (!is.null(project_id)) body_data$project_id <- project_id
  if (!is.null(location)) body_data$location <- location
  if (!is.null(recorded_date)) body_data$recorded_date <- recorded_date
  
  # Upload
  response <- POST(paste0(url, "/simple-api/upload/"),
                   body = body_data,
                   encode = "multipart")
  
  data <- content(response, "parsed")
  
  if (status_code(response) == 200 && data$success) {
    cat("✅ Upload successful! Recording ID:", data$recording$id, "\n")
    return(data$recording)
  } else {
    cat("❌ Upload failed:", data$error, "\n")
    return(NULL)
  }
}

# Define your folder path
wav_path <- "C:/Users/sloth/Documents/GitHub/Pteronotus-/labelled_files/wav"

# List all .wav files in the folder
wav_files <- list.files(wav_path, pattern = "\\.wav$", full.names = TRUE, recursive = TRUE)

#define folder path

pickle_path <- "C:/Users/sloth/Documents/GitHub/Pteronotus-/labelled_files/pickle"
pickle_files <- list.files(pickle_path, pattern = "\\.pickle$", full.names = TRUE, recursive = TRUE)


# Set your common parameters
species_id <- 17
api_key <- "vsZcPh5vq8R8UycCzJGKxp56YJyJsbfEo4KOvAhy"
project_id <- 159
url <- "https://battycoda.com"

# Loop through and upload each wav + matching pickle
for (wav in wav_files) {
  base <- tools::file_path_sans_ext(basename(wav))  # e.g. "ANGIE2_20230423_154744"
  
  # Find the pickle file from the list of full paths
  expected_pattern <- paste0("^", base, "_labelled\\.wav\\.wav\\.pickle$")
  match <- grep(expected_pattern, basename(pickle_files), value = TRUE)
  
  if (length(match) == 1) {
    pickle <- file.path(pickle_path, match)
    
    bc_upload(
      wav_path = wav,
      pickle_path = pickle,
      species_id = species_id,
      api_key = api_key,
      project_id = project_id,
      url = url
    )
  } else {
    cat("⚠️ No matching pickle for:", wav, "\n")
  }
}
