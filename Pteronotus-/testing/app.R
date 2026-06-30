library(shiny)
library(plotly)

# Sample mock data
df <- data.frame(
  X1 = rnorm(100),
  X2 = rnorm(100),
  call_id = paste0("call_", 1:100)
)

ui <- fluidPage(
  titlePanel("UMAP + Spectrogram Viewer"),
  sidebarLayout(
    sidebarPanel(
      textOutput("selected_call"),
      imageOutput("spectrogram")
    ),
    mainPanel(
      plotlyOutput("umap_plot")
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive value to store selected call
  selected_call <- reactiveVal(NULL)
  
  # Function to generate spectrogram (calls Python backend)
  generate_spectrogram <- function(call_id) {
    # Adjust path & args to match your actual backend!
    cmd <- sprintf("python3 generate_spectrogram.py --call-id %s", call_id)
    system(cmd, intern = TRUE)
  }
  
  output$umap_plot <- renderPlotly({
    plot_ly(
      df, x = ~X1, y = ~X2,
      type = 'scatter', mode = 'markers',
      text = ~call_id,
      key = ~call_id,
      marker = list(size = 10)
    )
  })
  
  # Listen for clicks on UMAP plot
  observeEvent(event_data("plotly_click"), {
    click <- event_data("plotly_click")
    if (!is.null(click)) {
      call_id <- click$key
      selected_call(call_id)
      
      # Call Python to generate the image
      generate_spectrogram(call_id)
    }
  })
  
  # Show selected call ID
  output$selected_call <- renderText({
    req(selected_call())
    paste("Selected call:", selected_call())
  })
  
  # Show the spectrogram image
  output$spectrogram <- renderImage({
    req(selected_call())
    call_id <- selected_call()
    
    img_path <- paste0("spectrograms/", call_id, ".png")
    
    # Wait (up to 3 seconds) for image to exist
    for (i in 1:30) {
      if (file.exists(img_path)) break
      Sys.sleep(0.1)
    }
    
    if (!file.exists(img_path)) {
      showNotification("Spectrogram not found", type = "error")
      return(NULL)
    }
    
    list(src = img_path, contentType = "image/png", alt = "Spectrogram")
  }, deleteFile = FALSE)
}

shinyApp(ui, server)
