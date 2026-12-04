#bioaccoustics for pter, filtering out shorter calls for echos to upload only social calls on batty

#Load Libraries
library(tidyverse)
library(ggplot2)
library(gridExtra)
library(grid)
library(corrr)
library(ggcorrplot)
library(plyr)
library(dplyr)
library(FactoMineR)
library(readxl)
library(factoextra)
library(devtools)
library(ggbiplot)
library(vegan)
library(warbleR)
library(PCAtools)
library(ggfortify)
library(PerformanceAnalytics)
library(corrplot)
library(stringr)
library(reshape2)
library(RColorBrewer)
library(umap)
library(plotly)
library(MASS)
library(stats)
library(readr)
library(janitor)
library(vegan)
library(ggsci)
library(pals)
library(viridis)


#sas excels directory
folder_path <- 'Z:/Belize/Belize2023/pterpairs/allcutexcel'

#list all excel files in the folder
excel_files <- list.files(folder_path, pattern = "\\.xlsx$", full.names = TRUE)

#Initialize empty list to store data frames
dfs <- list()

# Read each excel file, store in the list, and tag with source filename
for (file in excel_files) {
  df <- read_excel(file)
  df$source_file <- basename(file)  # adds filename as a column
  dfs[[length(dfs) + 1]] <- df
}

# Combine into one data frame
combined_data <- bind_rows(dfs)

# Remove the '#' bioacoustics column
#combined_data <- combined_data %>%
 # select(-any_of(c("#", "# ")))

# Filter out short echolocation calls — keep only social calls
social_calls <- combined_data %>%
  filter(duration >= 0.00318)

#all the echos can live in here
echo_calls <- combined_data %>%
  filter(duration >= 0.00193 & duration <= 0.00317)

#exporting the csv
write_csv(social_calls, "C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\labelled_files\\durationsocialcall\\socialcallspter.csv")


#time to put it all together :3c

# Function to process a pair of files
process_files <- function(excel_file, csv_file) {
  sas <- read_excel(excel_file)
  names(sas) <- make.names(names(sas), unique = TRUE)  # clean names immediately
  
  batty_test <- read_csv(csv_file, n_max = 1, show_col_types = FALSE)
  expected_cols <- c("Onset (s)", "Offset (s)", "Label")
  
  if (all(expected_cols %in% names(batty_test))) {
    batty <- read_csv(csv_file, show_col_types = FALSE)
    batty <- batty[, expected_cols]
    colnames(batty) <- c("onset", "offset", "call.type")
  } else {
    batty <- read_csv(csv_file, col_names = FALSE, show_col_types = FALSE)
    colnames(batty) <- c("onset", "offset", "call.type")
  }
  
  batty$call.type <- gsub("\r\n", "", batty$call.type)
  batty$onset    <- as.numeric(batty$onset)
  batty$offset   <- as.numeric(batty$offset)
  sas$start.time <- as.numeric(sas$start.time)
  sas$end.time   <- as.numeric(sas$end.time)
  
  sas$call.type <- sapply(seq_len(nrow(sas)), function(i) {
    match_idx <- which(
      near(batty$onset, sas$start.time[i]) & 
        near(batty$offset, sas$end.time[i])
    )
    if (length(match_idx) >= 1) {
      batty$call.type[match_idx[1]]
    } else {
      "echo"
    }
  })
  
  cols_to_remove <- c("label")
  cols_to_remove <- cols_to_remove[cols_to_remove %in% names(sas)]
  if (length(cols_to_remove) > 0) {
    sas <- sas[, !names(sas) %in% cols_to_remove]
  }
  
  sas$interval <- as.numeric(sas$interval)
  sas <- na.omit(sas)
  
  message(basename(excel_file), ": ", nrow(sas), " rows processed")
  
  return(sas)
}

# Function to process all file pairs in directories
process_all_files_in_directories <- function(excel_directory, csv_directory) {
  excel_files <- list.files(excel_directory, pattern = "\\.xlsx$", full.names = TRUE)
  csv_files <- list.files(csv_directory, pattern = "\\.csv$", full.names = TRUE)
  
  processed_data_list <- list()
  
  for (excel_file in excel_files) {
    base_name <- str_replace(basename(excel_file), "\\.xlsx$", "")
    
    corresponding_csv_file <- csv_files[str_detect(basename(csv_files), fixed(base_name))]
    
    if (length(corresponding_csv_file) == 0) {
      warning("No CSV match for ", basename(excel_file))
      next
    }
    
    corresponding_csv_file <- corresponding_csv_file[1]
    
    message("Processing: ", basename(excel_file), " ↔ ", basename(corresponding_csv_file))
    
    processed_data <- tryCatch({
      process_files(excel_file, corresponding_csv_file)
    }, error = function(e) {
      warning("Error processing ", basename(excel_file), ": ", e$message)
      return(NULL)
    })
    
    if (!is.null(processed_data)) {
      processed_data_list[[base_name]] <- processed_data
    }
  }
  
  return(processed_data_list)
}

# Combine all data frames into a single data frame
combine_data_frames <- function(data_list) {
  combined_data <- bind_rows(data_list, .id = "source")
  return(combined_data)
}

# Specify the directories containing the files
excel_directory <- "Z:/Belize/Belize2023/pterpairs/allcutexcel/snr_results"
csv_directory <- "C:/Users/sloth/Box/UIC BatLab/Analysis Pipeline Protocols/Pteronotus Behavior/AudioBattyExports"

# Process all file pairs in the directories
all_processed_data <- process_all_files_in_directories(excel_directory, csv_directory)

# Combine all processed data frames into one
combined_data <- combine_data_frames(all_processed_data)

# Print or save the combined data frame as needed
print(combined_data)


#na omit on combined data

combined_data <- na.omit(combined_data)

combined_data$call.type[combined_data$call.type=="Echo"]<-"echo"

combined_data$call.type[combined_data$call.type=="A"]<-"CC"

combined_data$call.type[combined_data$call.type=="feedign buzz"]<-"B"

combined_data$call.type[combined_data$call.type=="Search Call"]<-"B"


#adding trials


write_csv(combined_data, "C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\bioaccoustics.csv")

combined_data <- read_csv("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\bioaccoustics.csv")


#adding the right names
combined_data$call.type[combined_data$call.type=="squackB"]<-"DC"

combined_data$call.type[combined_data$call.type=="QCFHC"]<-"VC"

combined_data$call.type[combined_data$call.type=="UVC"]<-"VC"

combined_data$call.type[combined_data$call.type=="HQCFC"]<-"VC"

combined_data$call.type[combined_data$call.type=="TC"]<-"T"

combined_data$call.type[combined_data$call.type=="CPC"]<-"CC"

combined_data$call.type[combined_data$call.type=="LHQCFC"]<-"LQCFC"

combined_data$call.type[combined_data$call.type=="LHQCFC"]<-"LQCFC"


combined_data$call.type[combined_data$call.type=="Search Call"]<-"B"



write_csv(combined_data, "C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\bioaccoustics.csv")

combined_data <- read_csv("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\bioaccoustics.csv")



#filtering by signal to noise ratio
#first checking what snr rate looks like
ggplot(combined_data, aes(x = snr_db)) + geom_bar()

#okay I think i will consider acceptable SNR over 5 
combined_data <- combined_data[combined_data$snr_db > 5, ]



#remove start and end time 
combined_data[ , c('start.time', 'end.time', 'X.', 'snr_db', 'interval')] <- list(NULL)

onlycalls <- subset(combined_data, call.type != 'Noise' & call.type != 'Unknown')

onlysoc <- subset(combined_data, call.type != 'echo' & call.type != 'Noise' & call.type != 'Unknown')

#summary data all calls
call_percentages <- onlycalls %>%
  group_by(call.type) %>%
  summarise(
    n = n(),
    percentage = n() / nrow(combined_data) * 100
  )

#summary data social calls
call_percentagessoc <- onlysoc %>%
  group_by(call.type) %>%
  summarise(
    n = n(),
    percentage = n() / nrow(combined_data) * 100
  )


#messign with colors
pal <- cols25(13)

#looking at call distribution
ggplot(onlysoc, aes(x = factor(Trial), fill = call.type)) +
  geom_bar(color = "black") + 
  theme_minimal() + 
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + 
  labs(title = " ", x = "Trial", y = "Count", fill = "Call Type") + 
  theme(text = element_text(size = 25, family = "serif")) + 
  scale_fill_viridis_d(option = "turbo")

#adding trial type
onlysoc <- onlysoc %>% mutate(trial.type =
                     case_when(Trial == 4 ~ "MF",
                               Trial == 5 ~ "MF", 
                               Trial == 6 ~ "MM",
                               Trial == 7 ~ "MF",
                               Trial == 9 ~ "MM")
)

#facet wrap by trial type
ggplot(onlysoc, aes(x = factor(Trial), fill = call.type)) +
  geom_bar(color = "black") + 
  theme_minimal() + 
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + 
  labs(title = " ", x = "Trial", y = "Count", fill = "Call Type") + 
  theme(text = element_text(size = 25, family = "serif")) + 
  scale_fill_viridis_d(option = "turbo") + facet_wrap( ~ trial.type, scales = "free_x")


#pca

traits_soc<- onlysoc[2:98]
pca_soc <- prcomp(traits_soc, scale= TRUE)
summary(pca_soc)

socpca <- autoplot(pca_soc, data = onlysoc, color = 'call.type', colors = pal)
socpca <- socpca + theme_bw()
socpca



# umap soc--------------------------------------------------------------------


#2d umap
soc_umap <- umap(traits_soc, n_components = 2)
labels_soc <- onlysoc[, "call.type"]
layout <- soc_umap[["layout"]]
layout <- data.frame(layout)
socumap <- cbind(layout, onlysoc$call.type)

umapsoc_fig <- plot_ly(socumap, x = ~X1, y= ~X2, color = ~onlysoc$call.type, type = 'scatter', mode = 'markers', colors = pal)
umapsoc_fig

#based on this grouping a couple calls together

onlysoccombo <- onlysoc

onlysoccombo$call.type[onlysoc$call.type=="squackB"]<-"DC"

onlysoccombo$call.type[onlysoc$call.type=="QCFHC"]<-"VC"

onlysoccombo$call.type[onlysoc$call.type=="UVC"]<-"VC"

onlysoccombo$call.type[onlysoc$call.type=="HQCFC"]<-"VC"

onlysoccombo$call.type[onlysoc$call.type=="TC"]<-"T"

onlysoccombo$call.type[onlysoc$call.type=="CPC"]<-"CC"



write_csv(onlysoccombo, "C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\onlysocbioaccoustics.csv")

#why does it still say search call
onlysoccombo$call.type[onlysoccombo$call.type=="Search Call"]<-"B"


#pca and umap of the combined calls

traits_socc<- onlysoccombo[2:98]
pca_socc <- prcomp(traits_socc, scale= TRUE)
summary(pca_socc)

socpcac <- autoplot(pca_socc, data = onlysoccombo, color = 'call.type')
socpcac <- socpcac + theme_bw()
socpcac

pal <- tableau20(13)[c(1,2,10,4,7,6,5,8,9,3,11,12,13)] 



#2d umap
socc_umap <- umap(traits_socc, n_components = 2)
labels_socc <- onlysoccombo[, "call.type"]
layout <- socc_umap[["layout"]]
layout <- data.frame(layout)
soccumap <- cbind(layout, onlysoccombo$call.type)

umapsocc_fig <- plot_ly(soccumap, x = ~X1, y= ~X2, color = ~onlysoccombo$call.type, type = 'scatter', mode = 'markers', colors = pal, marker = list(size = 10, line = list(color = "black", width = 1)))
umapsocc_fig

save_image(umapsocc_fig, "umap_plot.pdf", width = 1200, height = 800)

#testing out adding ellipses
plot_df <- data.frame(X1 = soccumap$X1, X2 = soccumap$X2,
                      call.type = onlysoccombo$call.type)

# One color per call type, in the order plotly uses (factor levels)
lv   <- levels(factor(plot_df$call.type))
cols <- setNames(unname(pal)[seq_along(lv)], lv)

# Points on an ellipse that encloses `level` of a group's points
ell_pts <- function(x, y, level = 0.8, n = 100) {
  m  <- c(mean(x), mean(y))
  e  <- eigen(cov(cbind(x, y)))
  r  <- sqrt(qchisq(level, 2))
  th <- seq(0, 2 * pi, length.out = n)
  p  <- t(m + r * e$vectors %*% diag(sqrt(e$values)) %*% rbind(cos(th), sin(th)))
  data.frame(X1 = p[, 1], X2 = p[, 2])
}

umapsocc_fig <- plot_ly(plot_df, x = ~X1, y = ~X2, color = ~call.type, colors = cols,
                        type = "scatter", mode = "markers",
                        marker = list(size = 10, line = list(color = "black", width = 1)))

# Add an ellipse for every group with at least 5 points
for (g in lv) {
  d <- plot_df[plot_df$call.type == g, ]
  if (nrow(d) < 5) next
  e <- ell_pts(d$X1, d$X2, level = 0.8)
  umapsocc_fig <- add_trace(umapsocc_fig, data = e, x = ~X1, y = ~X2,
                            type = "scatter", mode = "lines",
                            line = list(color = cols[[g]], width = 2),
                            legendgroup = g, showlegend = FALSE,
                            hoverinfo = "none", inherit = FALSE)
}
umapsocc_fig


#this ellipses shit suuuucks let me try smth diff

keep <- c("B", "BQCFC", "CC", "DC", "FOC", "LQCFC", "QCFC", "VC")   # types used in the forest
df <- plot_df[plot_df$call.type %in% keep, ]

ggplot(df, aes(X1, X2)) +
  geom_point(data = df[, c("X1", "X2")], colour = "grey85", size = 0.6) +   # all calls in the background
  geom_point(aes(colour = call.type), size = 1.2) +
  facet_wrap(~call.type) +
  guides(colour = "none") +
  theme_classic()

#okay this is substantially better, let me actually do this with the full one too

keep <- c("B", "BQCFC", "CC", "DC", "FOC", "LQCFC", "QCFC", "VC")
df <- plot_df[plot_df$call.type %in% keep, ]

# Figure 3 ----------------------------------------------------------------


# Copy of all calls to form the "All" panel
df$panel     <- df$call.type
all_df       <- df
all_df$panel <- "All Call Types"
both         <- rbind(all_df, df)
both$panel   <- factor(both$panel, levels = c("All Call Types", keep))

# Draw CC first so the rarer types sit on top of it
both <- both[order(both$call.type != "CC"), ]

ggplot(both, aes(X1, X2)) +
  geom_point(data = df[, c("X1", "X2")], colour = "grey85", size = 0.6) +  # gray background in every panel
  geom_point(aes(colour = call.type), size = 1.2) +
  facet_wrap(~panel) +
  labs(colour = "Call type") +
  theme_classic(base_size = 15) +
  theme(legend.position = "none")


# nonsense i did not use --------------------------------------------------



#okay they want me to do the umap but with color being trial to make sure they dont group

#pca and umap of the combined calls

traits_socc<- onlysoccombo[2:98]
pca_socc <- prcomp(traits_socc, scale= TRUE)
summary(pca_socc)

socpcac <- autoplot(pca_socc, data = onlysoccombo, color = 'Trial')
socpcac <- socpcac + theme_bw()
socpcac

pal <- tableau20(5)[c("#142459", "#19AADE", "#10E4BD", "#DB4CB2", "#C7F9EE")] 



#2d umap
socc_umap <- umap(traits_socc, n_components = 2)
labels_socc <- onlysoccombo[, "Trial"]
layout <- socc_umap[["layout"]]
layout <- data.frame(layout)
soccumap <- cbind(layout, onlysoccombo$Trial)

umapsocc_trial_fig <- plot_ly(soccumap, x = ~X1, y= ~X2, color = ~factor(onlysoccombo$Trial), type = 'scatter', mode = 'markers', marker = list(size = 10, line = list(color = "black", width = 1)))
umapsocc_trial_fig 


#taking out cc cause why are there so damn many of those
onlysoccombo1 <- subset(onlysoccombo, call.type != 'CC')

#pca and umap of the combined calls


traits_socc1<- onlysoccombo1[3:99]
traits_socc1 <- traits_socc1[, apply(traits_socc1, 2, var, na.rm = TRUE) > 0]
pca_socc1 <- prcomp(traits_socc1, scale= TRUE)
summary(pca_socc1)

socpcac1 <- autoplot(pca_socc1, data = onlysoccombo1, color = 'call.type')
socpcac1 <- socpcac1 + theme_bw()
socpcac1

#permanova

trait_matrix <- as.matrix(traits_socc1)
adonis2(trait_matrix ~ call.type, data = onlysoccombo1, permutations = 999)

# Df SumOfSqs      R2      F Pr(>F)    
# call.type  11   25.280 0.50764 54.083  0.001 ***
#   Residual  577   24.519 0.49236                  
# Total     588   49.799 1.00000  

dist_matrix <- dist(as.matrix(traits_socc1))
dispersion <- betadisper(dist_matrix, onlysoccombo1$call.type)
permutest(dispersion)

boxplot(dispersion)

# Df     Sum Sq    Mean Sq      F N.Perm Pr(>F)    
# Groups     11 2.7476e+12 2.4978e+11 44.315    999  0.001 ***
#   Residuals 577 3.2523e+12 5.6366e+09                         
data.frame(call.type = names(dispersion$group.distances),
           dispersion = dispersion$group.distances) %>%
  arrange(desc(dispersion))



#playing around with combo umap
onlysoccombo <- onlysoccombo |>
  mutate(call_category = case_when(
    call.type %in% c("BQCFC", "QCFC", "T", "VC") ~ "Affiliative",
    call.type %in% c("DC", "B", "LHQCFC", "FOC", "LQCFC", "SC", "SWC") ~ "Agonistic",
    call.type %in% c("UC", "CC") ~ "Neutral",
    TRUE ~ NA_character_
  ))

onlysoccombo <- onlysoccombo|>
  filter(!(is.na(call_category)))

umapsocc_fig <- plot_ly(soccumap, x = ~X1, y = ~X2, color = ~onlysoccombo$call_category, 
                        type = 'scatter', mode = 'markers', 
                        colors = pal,
                        marker = list(size = 10, line = list(color = "black", width = 1)))


#2d umap
socc_umap1 <- umap(traits_socc1, n_components = 2)
labels_socc1 <- onlysoccombo1[, "call.type"]
layout <- socc_umap1[["layout"]]
layout <- data.frame(layout)
soccumap1 <- cbind(layout, onlysoccombo1$call.type)

umapsocc_fig <- plot_ly(soccumap, x = ~X1, y= ~X2, color = ~onlysoccombo$call_category, type = 'scatter', mode = 'markers', colors = pal , marker = list(size = 10, line = list(color = "black", width = 1)))
umapsocc_fig 

save_image(umapsocc_fig, "umapcpmbo_plot.pdf", width = 1200, height = 800)

#testing a couple different grouping stats

# Make the coordinate matrix
umap_coords <- as.matrix(layout[, c("X1", "X2")])


#checking colinearity
pca_input <- combined_data[, sapply(combined_data, is.numeric)]

cor_matrix <- cor(pca_input, use = "complete.obs")

png("correlation_plot.png", width = 2000, height = 2000, res = 150)
corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", number.cex = 0.7,
         tl.cex = 0.8)
dev.off()



# toooo many, playing around

pca_input <- combined_data %>%
  dplyr::select(duration, interval, 
                peak.freq.start., min.freq.start., max.freq.start., bandw.start.,
                peak.freq.end., min.freq.end., max.freq.end., bandw.end.,
                peak.freq.max., min.freq.max., max.freq.max., bandw.max.)


cor_matrix <- cor(pca_input, use = "complete.obs")

png("correlation_plot.png", width = 2000, height = 2000, res = 150)
corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", number.cex = 0.7,
         tl.cex = 0.8)
dev.off()

#double checking the big one for things to keep
# Find all pairs with correlation above 0.7 or below -0.7
cor_melted <- as.data.frame(as.table(cor_matrix))
high_cor <- cor_melted %>%
  filter(Var1 != Var2) %>%                    # remove self-correlations
  filter(abs(Freq) > 0.7) %>%                 # threshold
  arrange(desc(abs(Freq))) %>%
  distinct(Freq, .keep_all = TRUE)            # remove duplicates

print(high_cor)

#yea these are mad colinear, just going to leave summary stats
pca_input <- onlysoc %>%
  dplyr::select(duration, interval, 
                peak.freq.start., min.freq.start., max.freq.start.,
                peak.freq.end., min.freq.end., max.freq.end.,
                peak.freq.max., min.freq.max., max.freq.max., bandw.max.)

pca_result <- prcomp(pca_input, scale. = TRUE)

#okay even less summary stats
pca_input1 <- onlysoc %>%
  dplyr::select(duration, bandw.max., peak.freq.end., min.freq.end., max.freq.end., peak.freq.start., min.freq.start., max.freq.start.)

pca_result1 <- prcomp(pca_input1, scale. = TRUE)

# Quick summary to see how much variance each PC explains
summary(pca_result)

pca_scores <- as.data.frame(pca_result$x)
pca_scores$call.type <- onlysoc$call.type

ggplot(pca_scores, aes(x = PC1, y = PC2, color = call.type)) +
  geom_point(alpha = 0.5) +
  theme_minimal()

soc_umap <- umap(pca_input, n_components = 2)
labels_soc <- onlysoc[, "call.type"]
layout <- soc_umap[["layout"]]
layout <- data.frame(layout)
socumap <- cbind(layout, onlysoc$call.type)

umapsoc_fig <- plot_ly(socumap, x = ~X1, y= ~X2, color = ~onlysoc$call.type, type = 'scatter', mode = 'markers', colors = "Dark2")
umapsoc_fig

#trying with less summary stats
summary(pca_result1)

pca_scores1 <- as.data.frame(pca_result1$x)
pca_scores1$call.type <- onlysoc$call.type

ggplot(pca_scores1, aes(x = PC1, y = PC2, color = call.type)) +
  geom_point(alpha = 0.5) +
  theme_minimal()

soc_umap1 <- umap(pca_input1, n_components = 2)
labels_soc <- onlysoc[, "call.type"]
layout <- soc_umap1[["layout"]]
layout <- data.frame(layout)
socumap1 <- cbind(layout, onlysoc$call.type)

umapsoc_fig <- plot_ly(socumap1, x = ~X1, y= ~X2, color = ~onlysoc$call.type, type = 'scatter', mode = 'markers', colors = "Dark2")
umapsoc_fig


#its not blobbinggg im going insane
#trying to graph just 2 against each other
ggplot(onlysoc, aes(x=duration, y=peak.freq.max.)) + 
  geom_point(aes(colour = call.type))

ggplot(combined_data, aes(x=duration, y=peak.freq.max.)) + 
  geom_point(aes(colour = call.type))





#messign around with melign the data
melt_and_modify <- function(combined_df) {
  # Melt the data with specific measure variables
  measure_vars <- c("duration", "interval", "peak.freq.start.", "min.freq.start.", "max.freq.start.", "bandw.start.", 
                    "peak.freq.end.", "min.freq.end.", "max.freq.end.", "bandw.end.", "peak.freq.max.", "min.freq.max.", 
                    "max.freq.max.", "bandw.max.", "call.type")
  
  data_melted <- melt(combined_df, id.vars = c("call.type"), measure.vars = measure_vars, na.rm = TRUE)
  
  # Modify call.type factor levels to include all unique values
  data_melted$call.type <- factor(data_melted$call.type, levels = unique(data_melted$call.type))
  
  return(data_melted)
}



#messign around with sex dyad stuff over here

#adding sex dyad type

combined_data[ , c('start.time', 'end.time', 'X.', 'snr_db')] <- list(NULL)

onlycalls <- subset(combined_data, call.type != 'Noise' & call.type != 'Unknown')

onlysoc <- subset(combined_data, call.type != 'echo' & call.type != 'Noise' & call.type != 'Unknown')

onlysoccombo <- onlysoc


combodata <- onlysoccombo %>%
  mutate(sex.dyad = case_when(
     Trial %in% c("6", "9", "10") ~ "MM",
    Trial %in% c("3", "4", "5", "7", "8") ~ "MF",
    Trial %in% c("1", "2") ~ "FF",
    TRUE                                                          ~ "Other"  
  ))

combodata <- subset(combodata, call.type != 'echo' & call.type != 'Noise' & call.type != 'Unknown'& call.type != 'CC')

combodata$call.type[combodata$call.type=="squackB"]<-"DC"

combodata$call.type[combodata$call.type=="QCFHC"]<-"VC"

combodata$call.type[combodata$call.type=="UVC"]<-"VC"

combodata$call.type[combodata$call.type=="HQCFC"]<-"VC"

combodata$call.type[combodata$call.type=="CPC"]<-"CC"

combodata$call.type[combodata$call.type=="TC"]<-"T"

combodata$call.type[combodata$call.type=="Search Call"]<-"B"

combodata$call.type[combodata$call.type=="LHQCFC"]<-"LQCFC"



pal_pretty <- c("#C77CFF", "#FF69B4", "#4169E1", "#DA70D6", "#1E90FF",
                "#FF1493", "#6495ED", "#BA55D3", "#87CEEB", "#FF82AB",
                "#9932CC", "#00BFFF", "#BF5FFF")

pal_pretty <- c("#87CEEB", "#8DD7BF", "#FF96C5", "#FF5768", "#C77CFF",
                "#FC6238", "#FFD872", "#9932CC", "#F2D4CC", "#C05780",
                "#00B0BA", "#FF60A8", "#00CDAC")

pal_pretty <- c("#142459", "#19AADE", "#10E4BD", "#DB4CB2", "#C7F9EE",
                "#AF4BCE", "#EE9A3A", "#EB548C", "#F0A58F", "#820401",
                "#EF7E32", "#00B0BA", "#FFD872")

ggplot(combodata, aes(x = sex.dyad, fill = call.type)) + #C7F9EE
  geom_bar(colour = "black", position = "fill") + 
  scale_fill_viridis_d(option = "turbo") +
  labs(title = " ", x = "Sex Dyad", y = "Proportion", fill = "Call Type") + 
  theme_minimal() + 
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        text = element_text(size = 25))
