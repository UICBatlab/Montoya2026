library(httr)

# Replace with your values
api_key <- "jlHfMcxWh_Q7f4hVXR56Gp76hZfyOR8jh6xr1uSw"
url <- paste0("https://battycoda.com/simple-api/upload/?api_key=", api_key)

response <- POST(
  url,
  body = list(
    name = "Test Recording",
    species_id = "17",
    wav_file = upload_file("C:/Users/sloth/Documents/GitHub/Pteronotus-/labelled_files/wav/ANGIE2_20230425_213812.wav"),
    project_id = "6",
    pickle_file = upload_file("C:/Users/sloth/Documents/GitHub/Pteronotus-/labelled_files/pickle/ANGIE2_20230425_213812_labelled.wav.wav.pickle")
  ),
  encode = "multipart"
)

# Check response
print(status_code(response))
print(content(response, "text"))
