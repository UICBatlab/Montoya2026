# PCA 

#update packages
update.packages(ask = FALSE)

#Install Libraries 
install.packages('tidyverse')
install.packages('ggplot2')
install.packages('ggcorrplot')
install.packages('gridExtra')
install.packages('grid')
install.packages('corrr')
install.packages('plyr')
install.packages('dplyr')
install.packages('FactoMineR')
install.packages('readxl')
install.packages('factoextra')
install.packages('devtools')
install.packages('ggbiplot')
install.packages('vegan')
#install.packages('ape')
install.packages('remotes')


#Load Libraries
library('tidyverse')
library('ggplot2')
library('ggcorrplot')
library('gridExtra')
library('grid')
library('corrr')
library('plyr')
library('dplyr')
library('FactoMineR')
library('readxl')
library('factoextra')
library('devtools')
library('ggbiplot')
library('vegan')
#library('ape')




#ggbiplot doesn't work, so install:
#install_github('vgv/ggbiplot')
#install_github('tidyverse/readxl')

#Set working directory 
#setwd('Z:\\undergrad\\Salma\\labelledfiles')
setwd('C:\\Users\\Batlab\\Documents\\salma\\salma')

#specify the folder path 
#folder_path <- 'Z:\\undergrad\\Salma\\labelledfiles'  #edits: make a new copy of folder and bath process them to show all the same parameters in SASLab and run code again to get many plot points. note: wont need to edit columns 
folder_path <- 'C:\\Users\\Batlab\\Documents\\salma\\salma' 

#list all excel files in the folder 
excel_files <- list.files(folder_path, pattern = "\\.xlsx$", full.names = TRUE)

#Initialize empty list to store data frames 
dfs <- list()





#read each excel file and store in the list     
for (file in excel_files) { 
  df <- read_excel(file)
  dfs[[length(dfs) + 1]] <- df
}


#column fixing 
columns_to_keep <- c("#", "duration", "interval", "start time", "end time","peak freq(max)","min freq(max)","max freq(max)","bandw(max)", "peak freq(start)", "peak freq(end)", "min freq(start)", "min freq(end)", "max freq(start)", "max freq(end)", "bandw(start)", "bandw(end)")

ensure_consistent_columns <- function(dfs) {
  # Iterate over each dataframe in the list
  for (i in seq_along(dfs)) {
    df <- dfs[[i]]
    
    # Create a dataframe with the same columns as columns_to_keep
    new_df <- data.frame(matrix(0, ncol = length(columns_to_keep), nrow = nrow(df)))
    colnames(new_df) <- columns_to_keep
    
    # Update the values of existing columns in new_df with corresponding values from df
    for (col in intersect(colnames(df), columns_to_keep)) {
      if (is.character(df[[col]])) {
        # Convert character column to numeric
        new_df[[col]] <- as.numeric(df[[col]])
        # Replace NA with 0
        new_df[[col]][is.na(new_df[[col]])] <- 0
      } else {
        # For numeric columns, directly copy values
        new_df[[col]] <- df[[col]]
      }
    }
    
    # Assign new_df back to the original dataframe in the dfs list
    dfs[[i]] <- new_df
  }
  
  # Return the updated dfs list
  return(dfs)
}

# Apply the function to the dfs list
dfs <- ensure_consistent_columns(dfs)

#Result: each df in the dfs list has the same amount of columns and the same column names. In the ones that are missing certain columns, the code puts a 0 under the column. Some columns were removed since many df did not have those columns at all. 
#Works! But there's a warning message... im gonna ignore it 


# Combine all data frames into a single data frame
pca_data <- bind_rows(dfs)

pca_soc <- pca_data[ which(pca_data$duration > 0.0028),]

#clean column names - remove spaces
#install.packages('janitor')
library('janitor') 
pca_data <- clean_names(pca_data)
pca_data <- clean_names(pca_soc)




#PCA Code 

# Step 2: Standardization
standardized_data <- scale(pca_data)

# Check for NA values, number of NA values = 24656
na_count <- sum(is.na(standardized_data))
if (na_count > 0) {
  cat("Number of NA values:", na_count, "\n")
} else {
  cat("No NA values present.\n")
}
# replace NA with 0
standardized_data[is.na(standardized_data)] <- 0


# Step 3: Perform PCA 
pca_result <- prcomp(standardized_data, center = TRUE, scale. = TRUE)

# Step 4: Explained Variance
summary(pca_result)

# PCA Biplot
fviz_pca_var(pca_result, col.var = 'black')




#pca graph without the vectors 

fviz_pca_var(pca_result, 
             geom.var = "point",   # Only plot points for variables
             col.var = 'black')    # Color of the points
           

#umap code 


#install umap package
if (!requireNamespace("uwot", quietly = TRUE)) {
  install.packages("uwot")
}

#load library
library(uwot)

#create vector filenames in data set 
filenames <- rep(basename(excel_files), times = sapply(dfs, nrow))



#Perform UMAP with uwot (for larger data sets)
umap_result <- uwot::umap(
  standardized_data,
  n_neighbors = 10,
  min_dist = 0.05,
  verbose = TRUE, 
  n_threads = 4
)


#convert results to df
umap_df <- as.data.frame(umap_result)
colnames(umap_df) <- c("UMAP1", "UMAP2")

#add filenames to umap_df for hover text
umap_df$Filename <- filenames



#using plot_ly for interactive hovertext
install.packages("plotly")
library(plotly)


umap_plot <- plotly::plot_ly(
  umap_df, x = ~UMAP1, y = ~UMAP2,
  text = ~paste("UMAP1:", round(UMAP1, 2),
                "<br>UMAP2:", round(UMAP2, 2),
                "<br>Filename:", Filename, "<br>Label:", pca_data$number, #add Filename as hover text
  hoverinfo = 'text', #specifies that i want to display 'text' on hover
  type = 'scatter', mode = 'markers') #create a scatter plot with markers
)
umap_plot

#Plot UMAP using ggplot2 without hovertext
library(ggplot2)

ggplot(umap_plot, aes(x = UMAP1, y = UMAP2)) +
  geom_point(alpha = 0.7, size = 2, color = "blue") +
  theme_minimal() +
  labs(title = "UMAP Plot", x = "UMAP1", y = "UMAP2")




#PCA Code for Social Call subset

# Step 2: Standardization
standardized_soc <- scale(pca_soc)

# Check for NA values, number of NA values = 24656
na_count <- sum(is.na(standardized_soc))
if (na_count > 0) {
  cat("Number of NA values:", na_count, "\n")
} else {
  cat("No NA values present.\n")
}
# replace NA with 0
standardized_soc[is.na(standardized_soc)] <- 0


# Step 3: Perform PCA 
pca_soc <- prcomp(standardized_soc, center = TRUE, scale. = TRUE)

# Step 4: Explained Variance
summary(pca_soc)

# PCA Biplot
fviz_pca_var(pca_soc, col.var = 'black')




#pca graph without the vectors 

fviz_pca_var(pca_soc, 
             geom.var = "point",   # Only plot points for variables
             col.var = 'black')    # Color of the points


#umap code 


#install umap package
if (!requireNamespace("uwot", quietly = TRUE)) {
  install.packages("uwot")
}

#load library
library(uwot)

#create vector filenames in data set 
filenames <- rep(basename(excel_files), times = sapply(dfs, nrow))



#Perform UMAP with uwot (for larger data sets)
umap_soc <- uwot::umap(
  standardized_soc,
  n_neighbors = 10,
  min_dist = 0.05,
  verbose = TRUE, 
  n_threads = 4
)


#convert results to df
umapsoc_df <- as.data.frame(umap_soc)
colnames(umapsoc_df) <- c("UMAP1", "UMAP2")

#add filenames to umap_df for hover text
umapsoc_df$Filename <- filenames



#using plot_ly for interactive hovertext
#install.packages("plotly")
library(plotly)


umapsoc_plot <- plotly::plot_ly(
  umapsoc_df, x = ~UMAP1, y = ~UMAP2,
  text = ~paste("UMAP1:", round(UMAP1, 2),
                "<br>UMAP2:", round(UMAP2, 2),
                "<br>Filename:", Filename, "<br>Label:", pca_soc$number, #add Filename as hover text
                hoverinfo = 'text', #specifies that i want to display 'text' on hover
                type = 'scatter', mode = 'markers') #create a scatter plot with markers
)
umasocp_plot

#Plot UMAP using ggplot2 without hovertext
library(ggplot2)

ggplot(umap_plot, aes(x = UMAP1, y = UMAP2)) +
  geom_point(alpha = 0.7, size = 2, color = "blue") +
  theme_minimal() +
  labs(title = "UMAP Plot", x = "UMAP1", y = "UMAP2")
























