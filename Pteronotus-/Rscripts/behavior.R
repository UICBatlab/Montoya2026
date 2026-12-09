#behavior moment

library(dplyr)
library(tidyr)
library(tidyverse)
library(ggplot2)
library(gridExtra)
library(glmmTMB) 
library(readr)

select <- dplyr::select
filter <- dplyr::filter


# Point to the folder containing all your CSVs
file_list <- list.files(
  path    = "C:/Users/sloth/Box/UIC BatLab/Analysis Pipeline Protocols/Pteronotus Behavior/Boris Exports",
  pattern = "\\.csv$",      
  full.names = TRUE,
  recursive  = TRUE 
)

#bind all of the boris exports together
raw_data <- bind_rows(lapply(file_list, function(f) {
  read.csv(f, colClasses = "character")
}))

# After binding, convert the columns that should be numeric
raw_data <- raw_data %>%
  mutate(
    Time                = as.numeric(Time),
    Observation.duration = as.numeric(Observation.duration),
    Media.duration..s.  = as.numeric(Media.duration..s.),
    FPS                 = as.numeric(FPS)
  )

raw_data[ , c('Image.file.path')] <- list(NULL)


# Then reshape 
behaviors <- raw_data %>%
  group_by(Observation.id, Subject, Behavior, Behavioral.category, Media.file.name) %>%
  arrange(Time, .by_group = TRUE) %>%
  mutate(cumulative_starts = cumsum(Behavior.type == "START")) %>%
  filter(!(Behavior.type == "STOP" & cumulative_starts == 0)) %>%
  select(-cumulative_starts) %>%  # remove it here, before pivot
  mutate(event_num = cumsum(Behavior.type == "START")) %>%
  pivot_wider(
    id_cols = c(Observation.id, Observation.date, Subject, Behavior,
                Behavioral.category, Media.file.name, event_num),
    names_from  = Behavior.type,
    values_from = Time
  ) %>%
  filter(!is.na(START) & !is.na(STOP)) %>%
  mutate(Duration = STOP - START) %>%
  rename(Start.time = START, End.time = STOP) %>%
  ungroup() %>%
  select(-event_num) %>%
  arrange(Subject, Behavior, Start.time)

#cleaning up
behaviors[ , c('Observation.date', 'Media.file.name')] <- list(NULL)




#adding behavior type
behaviors <- behaviors %>%
  mutate(Behavioral.category = case_when(
    Behavior %in% c("Moving", "Echolocating", "Roosting", "Grooming") ~ "Neutral",
    Behavior %in% c("Contact")                       ~ "Affiliative",
    Behavior %in% c("Squabble", "Wing Flapping")                    ~ "Agonistic",
    TRUE                                                          ~ "Other"  # catchall
  ))

#adding sex dyad column
behaviors[ , 'sex.dyad'] <- NA

#adding sex dyad type
behaviors <- behaviors %>%
  mutate(sex.dyad = case_when(
    Observation.id %in% c("IMG_6104", "20230427_125624", "113832", "20230427_125624 second bat", "20230428_113832 second bat", "IMG_6104 second bat") ~ "MM",
    Observation.id %in% c("GOPR0726", "IMG_6102", "IMG_1603", "20230427_114622", "20230427_122216", "IMG_6102 second bat", "IMG_6103 second bat", "20230427_114622 second bat", "20230427_122216 second bat", "GOPR0726 bat f") ~ "MF",
    Observation.id %in% c("GOPR0722", "GOPR0724", "GOPR0722 bat b", "GOPR0724 bat d") ~ "FF",
    TRUE                                                          ~ "Other"  
  ))

#addign year column
behaviors[ , 'year'] <- NA

#adding year
behaviors <- behaviors %>%
  mutate(year = case_when(
    Observation.id %in% c("IMG_6104", "20230427_125624", "113832", "20230427_125624 second bat", "20230428_113832 second bat", "IMG_6104 second bat", "IMG_6102", "IMG_1603", "20230427_114622", "20230427_122216", "IMG_6102 second bat", "IMG_6103 second bat", "20230427_114622 second bat", "20230427_122216 second bat") ~ "2023",
    Observation.id %in% c("GOPR0726",  "GOPR0726 bat f", "GOPR0722", "GOPR0724", "GOPR0722 bat b", "GOPR0724 bat d") ~ "2022",
    TRUE                                                          ~ "Other"  
  ))
#adding trial
behaviors <- behaviors %>%
  mutate(trial = case_when(
    Observation.id %in% c("IMG_6102", "IMG_6102 second bat") ~ "T4",
    Observation.id %in% c("IMG_1603", "IMG_6103 second bat") ~ "T5",
    Observation.id %in% c("IMG_6104", "IMG_6104 second bat") ~ "T6",
    Observation.id %in% c("20230427_114622", "20230427_114622 second bat") ~ "T7",
    Observation.id %in% c("20230427_122216", "20230427_122216 second bat") ~ "T8",
    Observation.id %in% c("20230427_125624", "20230427_125624 second bat") ~ "T9",
    Observation.id %in% c("113832", "20230428_113832 second bat") ~ "T10",
    Observation.id %in% c("GOPR0726",  "GOPR0726 bat f") ~ "T3",
    Observation.id %in% c("GOPR0722", "GOPR0722 bat b") ~ "T1",
    Observation.id %in% c("GOPR0724", "GOPR0724 bat d") ~ "T2",
    TRUE                                                          ~ "Other"  
  ))


#adding sex  column
behaviors[ , 'sex'] <- NA

#adding subject sex
behaviors <- behaviors %>%
  mutate(sex = case_when(
    Subject %in% c("F", "BZ2182", "BZ2187", "BZ2241", "BZ2240", "BZ2314", "BZ2311") ~ "Male",
    Subject %in% c("A", "B", "C", "D", "E", "BZ2179", "BZ2238") ~ "Female",
    TRUE                                                          ~ "Other"  
  ))

#changing behavior name 
behaviors$Behavior[behaviors$Behavior=="Echolocating"]<-"Scanning"


write_csv(behaviors, "C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\behavior.csv")


#okay going to try to summarize
#adding media duration and year back in
media_duration_lookup <- raw_data %>%
  distinct(Observation.id, Media.duration..s.) %>%
  mutate(Media.duration..s. = as.numeric(Media.duration..s.))



#summarize
summary_df <- behaviors %>%
  group_by(Observation.id, Subject, sex, sex.dyad, Behavior, Behavioral.category, year) %>%
  summarise(
    total_duration     = sum(Duration, na.rm = TRUE),
    mean_bout_duration = mean(Duration, na.rm = TRUE),
    n_bouts            = n(),
    .groups            = "drop"
  ) %>%
  left_join(media_duration_lookup, by = "Observation.id") %>%
  mutate(proportion_time = total_duration / Media.duration..s.)
    
write_csv(summary_df, "C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\summarybehavior.csv")

#graphsssssss
#behaaviors for all bats, colored by behavioral category
ggplot(summary_df, aes(x = Behavior, y = total_duration, fill = Behavioral.category)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavior", y = "Mean Time (s)") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + scale_fill_manual(values = c("green","red", "lightblue"))

#okay lets facet wrap that by ummmm sex dyad
ggplot(summary_df, aes(x = Behavior, y = total_duration, fill = Behavioral.category)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavior", y = "Mean Time (s)") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +facet_wrap(vars(sex.dyad)) + scale_fill_manual(values = c("green","red", "lightblue"))

#lets simplify and do behavioral categories
#behavioral categories all bats
ggplot(summary_df, aes(x = Behavioral.category, y = total_duration, fill = Behavioral.category)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavioral Category", y = "Mean Time (s)") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + scale_fill_manual(values = c("green","red", "lightblue"))



#behavioral categories facet wrapped by sex dyad
ggplot(summary_df, aes(x = Behavioral.category, y = total_duration)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavioral Category", y = "Mean Time (s)") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +facet_wrap(vars(sex.dyad))

#ah shit dumb fuckass year differences, lets do proportion
#behavioral categories time proportion all bats
ggplot(summary_df, aes(x = Behavioral.category, y = proportion_time, fill = Behavioral.category)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavioral Category", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+ scale_fill_manual(values = c("green","red", "lightblue"))


#behavioral categories time proportions facet wrapped sex dyad
ggplot(summary_df, aes(x = Behavioral.category, y = proportion_time, fill = Behavioral.category)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavioral Category", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + scale_fill_manual(values = c("green","red", "lightblue")) + facet_wrap(vars(sex.dyad)) 

#why did i do bar plots for proportion, stacked bars
ggplot(summary_df, aes(x = sex.dyad, y = proportion_time, fill = Behavioral.category)) + geom_col(position = "fill") + labs(title = " ", x = "Behavioral Category", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+ scale_fill_manual(values = c("green","red", "lightblue")) 

#stacked bar for behaviors by sex dyad
#gotta add a thing so it looks ddecent hold on
plot_data <- summary_df %>%
  group_by(sex.dyad, Behavior) %>%
  summarise(proportion_time = sum(proportion_time), .groups = "drop")

ggplot(plot_data, aes(x = sex.dyad, y = proportion_time, fill = Behavior)) + geom_col(colour = "black", position = "fill") + labs(title = " ", x = "Sex Dyad", y = "Proportion of Time Spent") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())

plot_data2 <- summary_df %>%
  group_by(year, Behavior) %>%
  summarise(proportion_time = sum(proportion_time), .groups = "drop")

labels <- c("Night", "Day")
ggplot(plot_data2, aes(x = year, y = proportion_time, fill = Behavior)) + geom_col(colour = "black", position = "fill") + labs(title = " ", x = "Time of Recording", y = "Proportion of Time Spent") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + scale_x_discrete(label = labels) + theme(text=element_text(size=25))

plot_data1 <- summary_category %>%
  group_by(sex.dyad, Behavioral.category, year) %>%
  summarise(proportion_time = sum(proportion_time), .groups = "drop")

ggplot(plot_data1, aes(x = sex.dyad, y = proportion_time, fill = Behavioral.category)) + geom_col(colour = "black", position = "fill") + labs(title = " ", x = "Sex Dyad", y = "Proportion of Time Spent") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + scale_fill_manual(values = c("#A1EAFC","#8045F6", "#FAB7F2")) 


#that but facet wrapped by year
ggplot(summary_df, aes(x = sex.dyad, y = proportion_time, fill = Behavioral.category)) + geom_col(position = "fill") + labs(title = " ", x = "Behavioral Category", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+ scale_fill_manual(values = c("green","red", "lightblue")) + facet_wrap(vars(year)) 

#just by year no sex dyad
ggplot(plot_data1, aes(x = year, y = proportion_time, fill = Behavioral.category)) + geom_col(colour = "black", position = "fill") + labs(title = " ", x = "Sex Dyad", y = "Proportion of Time Spent") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + scale_fill_manual(values = c("#A1EAFC","#8045F6", "#FAB7F2")) 

#inchesting.. lets compare by subject
ggplot(summary_df, aes(x = Behavior, y = total_duration, fill = Behavioral.category)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavior", y = "Mean Time (s)") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +facet_wrap(vars(Subject))
#now proportion and category
ggplot(summary_df, aes(x = Behavioral.category, y = proportion_time)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavioral Category", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +facet_wrap(vars(Subject))

#thats just too much, lets do sex
ggplot(summary_df, aes(x = Behavioral.category, y = proportion_time, fill = Behavioral.category)) + geom_boxplot(show.legend = TRUE) + labs(title = " ", x = "Behavioral Category", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + scale_fill_manual(values = c("green","red", "lightblue")) + facet_wrap(vars(sex)) 

#why did i do bar plots for proportion, stacked bars
ggplot(summary_df, aes(x = sex, y = proportion_time, fill = Behavioral.category)) + geom_col(position = "fill") + labs(title = " ", x = "Sex", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+ scale_fill_manual(values = c("green","red", "lightblue"))

#now by year, proportion 
ggplot(summary_df, aes(x = year, y = proportion_time, fill = Behavioral.category)) + geom_col(position = "fill") + labs(title = " ", x = "Year", y = "Proportion of time spent") + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())+ scale_fill_manual(values = c("green","red", "lightblue"))





#testing for normality so i can see what test i can do
# Visual - histogram
hist(summary_df$proportion_time)

#pfffffffft i knew there was no way
#okay so beta glmm for proportions
summary_category <- behaviors %>%
  group_by(Observation.id, Subject, sex, sex.dyad, year, Behavioral.category) %>%
  summarise(total_duration = sum(Duration, na.rm = TRUE), .groups = "drop") %>%
  left_join(media_duration_lookup, by = "Observation.id") %>%
  mutate(proportion_time = total_duration / Media.duration..s.)

model <- glmmTMB(proportion_time ~ sex.dyad * Behavioral.category +
                   (1 | Subject) + (1 | year),
                 family = beta_family(),
                 data = summary_category)


summary(model)

#behavior instead of behavioral categories
model <- glmmTMB(proportion_time ~ sex.dyad * Behavior + 
                   (1 | Subject) +
                   (1 | year),
                 family = beta_family(),
                 data = summary_df)

summary(model)


#fucking around
# Compare proportion time by year for each behavior
ggplot(summary_df, aes(x = Behavior, y = proportion_time, fill = factor(year))) +
  geom_boxplot() +
  facet_wrap(vars(sex.dyad)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#do the models serperatly
model_with_year <- glmmTMB(proportion_time ~ sex.dyad * Behavior +
                             (1 | Subject) + (1 | year),
                           family = beta_family(), data = summary_df)

model_without_year <- glmmTMB(proportion_time ~ sex.dyad * Behavior +
                                (1 | Subject),
                              family = beta_family(), data = summary_df)

# Compare AIC - lower is better
AIC(model_with_year, model_without_year)

#run the models ine year at a time
model_year1 <- glmmTMB(proportion_time ~ sex.dyad * Behavior + (1 | Subject),
                       family = beta_family(),
                       data = filter(summary_df, year == "2023"))

model_year2 <- glmmTMB(proportion_time ~ sex.dyad * Behavior + (1 | Subject),
                       family = beta_family(),
                       data = filter(summary_df, year == "2022"))

summary(model_year1)
summary(model_year2)

# Trials per year
summary_df %>%
  distinct(Observation.id, year) %>%
  count(year)

# How often does each behavior appear by dyad and year
summary_df %>%
  count(year, sex.dyad, Behavior) %>%
  arrange(year, sex.dyad, Behavior) %>%
  print(n = Inf)
