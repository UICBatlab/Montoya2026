#bioacocustics and behavior combined in love etc etc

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
library(lubridate)[]
library(rstatix)
library(patchwork)
library(ggsci)
library(scales)
library(rmarkdown)

select <- dplyr::select
filter <- dplyr::filter


#bring in the bioaccoustics and behavior and sync data

audio <- read_csv("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\bioaccoustics.csv", show_col_types = FALSE)
video <- read_csv("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\behavior.csv", show_col_types = FALSE)
sync <- read_excel("C:\\Users\\sloth\\Documents\\GitHub\\Pteronotus-\\PteronotusR\\sync_info.xlsx")



# ── PREP: standardise trial IDs ───────────────────────────────────────────────

audio <- audio |> mutate(trial_id = paste0("T", Trial))
video <- video |> rename(trial_id = trial)

# ── PREP: absolute times for audio clips ──────────────────────────────────────

audio <- audio |>
  mutate(
    # Extract normal timestamp (e.g. ANGIE2_20230427_115709)
    clip_start_abs = case_when(
      # Normal case: filename contains a full datetime stamp
      str_detect(source, "\\d{8}_\\d{6}") ~
        ymd_hms(str_extract(source, "\\d{8}_\\d{6}")),
      
      # T10 case: chunked files with no time in filename
      # Format: 20230428_pfulvus_trial1_social_rep_001
      # Base time 10:40:00, chunks are 0-indexed 1-minute intervals
      str_detect(source, "\\d{8}_.*_(\\d{3})$") ~
        ymd_hms(paste(str_extract(source, "^\\d{8}"), "10:40:00")) +
        minutes(as.integer(str_extract(source, "\\d{3}$"))),
      
      TRUE ~ NA_POSIXct_
    ),
    call_start_abs = clip_start_abs + seconds(start.time),
    call_end_abs   = clip_start_abs + seconds(end.time),
    call_mid_abs   = call_start_abs + (call_end_abs - call_start_abs) / 2
  )

# ── PREP: compute offset and absolute times for video ─────────────────────────

sync <- sync |>
  mutate(
    clip_dt = case_when(
      # Normal case: full datetime in filename
      str_detect(audio_click_file, "\\d{8}_\\d{6}") ~
        ymd_hms(str_extract(audio_click_file, "\\d{8}_\\d{6}")),
      
      # T10 case: chunked filename, reconstruct from date + chunk number + base time
      str_detect(audio_click_file, "\\d{8}_.*_\\d{3}$") ~
        ymd_hms(paste(str_extract(audio_click_file, "^\\d{8}"), "10:40:00")) +
        minutes(as.integer(str_extract(audio_click_file, "\\d{3}$"))),
      
      TRUE ~ NA_POSIXct_
    ),
    video_start     = ymd_hms(paste(as_date(clip_dt), format(vid_start, "%H:%M:%S"))),
    audio_click_abs = clip_dt + seconds(audio_click_sec),
    video_click_abs = video_start + seconds(video_click_sec),
    offset_sec      = as.numeric(difftime(audio_click_abs, video_click_abs, units = "secs"))
  )
video <- video |>
  left_join(sync |> select(trial_id, video_start, offset_sec), by = "trial_id") |>
  mutate(
    behavior_start_abs = video_start + seconds(Start.time + offset_sec),
    behavior_end_abs   = video_start + seconds(End.time   + offset_sec)
  ) |>
  # Label subjects A/B alphabetically within each trial
  group_by(trial_id) |>
  mutate(subject_label = ifelse(Subject == first(sort(unique(Subject))), "A", "B")) |>
  ungroup()

# ── LOOKUP: what was each individual doing during each call ───────────────────

add_behavior <- function(calls, beh_df, suffix) {
  calls |>
    left_join(
      beh_df |> select(trial_id, behavior_start_abs, behavior_end_abs, Behavior, Behavioral.category),
      by = join_by(trial_id, call_mid_abs >= behavior_start_abs, call_mid_abs < behavior_end_abs)
    ) |>
    rename(
      "behavior_at_call_{suffix}"  := Behavior,
      "behav_cat_at_call_{suffix}" := Behavioral.category
    ) |>
    select(-behavior_start_abs, -behavior_end_abs)
}

video_A <- video |> filter(subject_label == "A")
video_B <- video |> filter(subject_label == "B")

results <- audio |>
  add_behavior(video_A, "A") |>
  add_behavior(video_B, "B")

# ── SAVE ──────────────────────────────────────────────────────────────────────

cat(sprintf("Calls labeled: %d\n", nrow(results)))
cat(sprintf("Unmatched A: %d  |  B: %d\n",
            sum(is.na(results$behavior_at_call_A)),
            sum(is.na(results$behavior_at_call_B))))



#onlysoc
socresults <- subset(results, call.type != 'echo' & call.type != 'Noise' & call.type != 'Unknown')

#lol i need one with echos

socresults1 <- subset(audio, call.type != 'Noise' & call.type != 'Unknown')


#i should have done this first whatever

socresults$call.type[socresults$call.type=="squackB"]<-"DC"

socresults$call.type[socresults$call.type=="TC"]<-"T"

socresults$call.type[socresults$call.type=="QCFHC"]<-"VC"

socresults$call.type[socresults$call.type=="UVC"]<-"VC"

socresults$call.type[socresults$call.type=="HQCFC"]<-"VC"

socresults$call.type[socresults$call.type=="CPC"]<-"CC"

socresults$call.type[socresults$call.type=="Search Call"]<-"B"

socresults$call.type[socresults$call.type=="LHQCFC"]<-"LQCFC"


#echo dataframe

socresults1$call.type[socresults1$call.type=="squackB"]<-"DC"

socresults1$call.type[socresults1$call.type=="TC"]<-"T"

socresults1$call.type[socresults1$call.type=="QCFHC"]<-"VC"

socresults1$call.type[socresults1$call.type=="UVC"]<-"VC"

socresults1$call.type[socresults1$call.type=="HQCFC"]<-"VC"

socresults1$call.type[socresults1$call.type=="CPC"]<-"CC"

socresults1$call.type[socresults1$call.type=="Search Call"]<-"B"

socresults1$call.type[socresults1$call.type=="echo"]<-"Echo"

socresults1$call.type[socresults1$call.type=="LHQCFC"]<-"LQCFC"


#summary graph
ggplot(socresults1, aes(x = fct_rev(fct_infreq(call.type)))) +
  geom_bar(fill = "darkgreen") +
  coord_flip() +
  geom_text(
    aes(label = percent(after_stat(count / sum(count)), accuracy = 0.1)),
    stat = "count",
    hjust = -0.5
  ) +
  labs(x = "Call type", y = "Count") +
  theme_minimal()

socresults2 <- subset(socresults1, call.type != 'Echo')

#onlysoc percentage graph

ggplot(socresults2, aes(x = fct_rev(fct_infreq(call.type)))) +
  geom_bar(fill = "darkgreen") +
  coord_flip() +
  geom_text(
    aes(label = percent(after_stat(count / sum(count)), accuracy = 0.1)),
    stat = "count",
    hjust = -0.5
  ) +
  labs(x = "Call type", y = "Count") +
  theme_minimal()




socresults <- socresults |>
  filter(!(is.na(behavior_at_call_A) & is.na(behavior_at_call_B)))



summary_df <- socresults |>
  pivot_longer(
    cols = c(behav_cat_at_call_A, behav_cat_at_call_B),
    values_to = "behav_cat"
  ) |>
  filter(!is.na(behav_cat)) |>
  group_by(call.type, behav_cat) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(call.type) |>
  mutate(prop = n / sum(n)) |>
  ungroup()


ggplot(summary_df, aes(y = call.type, x = prop, fill = behav_cat)) +
  geom_col(color = "black") + scale_fill_manual(values = c("#A1EAFC","#8045F6", "#FAB7F2")) + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Call Type", fill = "Behavioral Category") + theme(text=element_text(size=25))

#heat map, within calls, percentage of behavior
ggplot(summary_df,
       aes(x = behav_cat,
           y = reorder(call.type, prop, max),
           fill = prop)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") +
  theme_classic() + theme(text=element_text(size=25, family ="serif")) + labs(title = " ", x = "Behavioral Category", y = "Call Type", fill = "") + 
  geom_text(aes(label = n, color = prop > 0.5), size = 5) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") 


#heat map woops fix the df so within behavior, percentage of calls

socresultscommon <- subset(socresults, call.type != 'UC' & call.type != 'SC' & call.type != 'SWC'& call.type != 'T')


summary_dfc <- socresultscommon |>
  pivot_longer(
    cols = c(behav_cat_at_call_A, behav_cat_at_call_B),
    values_to = "behav_cat"
  ) |>
  filter(!is.na(behav_cat)) |>
  group_by(call.type, behav_cat) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(behav_cat) |>       
  mutate(prop = n / sum(n)) |>
  ungroup()

ggplot(summary_dfc,
       aes(x = behav_cat,
           y = reorder(call.type, prop, max),
           fill = prop)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") +
  theme_classic() + theme(text=element_text(size=25)) + labs(title = " ", x = "Behavioral Category", y = "Call Type", fill = "", family = "serif") + 
  geom_text(aes(label = n, color = prop > 0.5), size = 5) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") 


summary_df.5 <- socresults |>
  pivot_longer(
    cols = c(behav_cat_at_call_A, behav_cat_at_call_B),
    values_to = "behav_cat"
  ) |>
  filter(!is.na(call.type)) |>
  group_by(call.type, behav_cat) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(behav_cat) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

summary_df.5 <- summary_df.5 |>
  filter(!(is.na(behav_cat)))


ggplot(summary_df.5, aes(y = behav_cat, x = prop, fill = call.type)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Behavioral Category", fill = "Call Type") + theme(text=element_text(size=25))

#wait this onemight be better

ggplot(summary_df.5,
       aes(x = behav_cat,
           y = reorder(call.type, prop, max),
           fill = prop)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") + 
  geom_text(aes(label = n, color = prop > 0.5), size = 3) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") +
  theme_classic() + theme(text=element_text(size=25)) + labs(title = " ", x = "Behavioral Category", y = "Call Type", fill = "")



summary_df1 <- socresults |>
  pivot_longer(
    cols = c(behavior_at_call_A, behavior_at_call_B),
    values_to = "behavior"
  ) |>
  filter(!is.na(behavior)) |>
  group_by(call.type, behavior) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(call.type) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

ggplot(summary_df1, aes(y = call.type, x = prop, fill = behavior)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Call Type", fill = "Behavior") + theme(text=element_text(size=25))

summary_df2 <- socresults |>
  pivot_longer(
    cols = c(behavior_at_call_A, behavior_at_call_B),
    values_to = "behavior"
  ) |>
  filter(!is.na(call.type)) |>
  group_by(call.type, behavior) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(behavior) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

summary_df2 <- summary_df2 |>
  filter(!(is.na(behavior)))


ggplot(summary_df2, aes(y = behavior, x = prop, fill = call.type)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Behavior", fill = "Call Type") + theme(text=element_text(size=25)) + scale_fill_viridis_d(option = "turbo")

#testing with pivoting the data
socresults_long <- socresults |>
  pivot_longer(
    cols = c(behav_cat_at_call_A, behav_cat_at_call_B),
    names_to = "subject",
    values_to = "behav_cat",
    names_pattern = "behav_cat_at_call_(A|B)"
  )

summary_long <- socresults_long |>
  group_by(behav_cat, call.type) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(behav_cat) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

summary_long <- summary_long |>
  filter(!(is.na(behav_cat)))


ggplot(summary_long,
       aes(x = behav_cat,
           y = reorder(call.type, prop, max),
           fill = prop)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") +
  theme_classic() + theme(text=element_text(size=25)) + labs(title = " ", x = "Behavioral Category", y = "Call Type", fill = "")





#now with the combined behav

#i should have done this first whatever

socresults$call.type[socresults$call.type=="squackB"]<-"DC"

socresults$call.type[socresults$call.type=="TC"]<-"T"

socresults$call.type[socresults$call.type=="QCFHC"]<-"VC"

socresults$call.type[socresults$call.type=="UVC"]<-"VC"

socresults$call.type[socresults$call.type=="HQCFC"]<-"VC"

socresults$call.type[socresults$call.type=="CPC"]<-"CC"


socresults$behav_cat_at_call_A_B <- with(socresults, case_when(
  is.na(behav_cat_at_call_A) ~ behav_cat_at_call_B,
  is.na(behav_cat_at_call_B) ~ behav_cat_at_call_A,
  behav_cat_at_call_A == "Affiliative" & behav_cat_at_call_B == "Affiliative" ~ "Affiliative",
  behav_cat_at_call_A == "Agonistic"   & behav_cat_at_call_B == "Agonistic"   ~ "Agonistic",
  behav_cat_at_call_A == "Neutral"     & behav_cat_at_call_B == "Neutral"     ~ "Neutral",
  behav_cat_at_call_A == "Affiliative" & behav_cat_at_call_B == "Agonistic"   ~ "Unclear",
  behav_cat_at_call_A == "Agonistic"   & behav_cat_at_call_B == "Affiliative" ~ "Unclear",
  behav_cat_at_call_A == "Neutral" | behav_cat_at_call_B == "Neutral"         ~ case_when(
    behav_cat_at_call_A == "Affiliative" | behav_cat_at_call_B == "Affiliative" ~ "Affiliative",
    behav_cat_at_call_A == "Agonistic"   | behav_cat_at_call_B == "Agonistic"   ~ "Agonistic"
  )
))

summary_df3 <- socresults %>%
  group_by(call.type, behav_cat_at_call_A_B) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(call.type) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup()

ggplot(summary_df3, aes(y = call.type, x = proportion, fill = behav_cat_at_call_A_B)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Call Type", fill = "Behavioral Category") + theme(text=element_text(size=25))

summary_df4 <- socresults %>%
  group_by(behav_cat_at_call_A_B, call.type) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(behav_cat_at_call_A_B) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup()

ggplot(summary_df4, aes(y = behav_cat_at_call_A_B, x = proportion, fill = call.type)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Behavioral Catefory", fill = "Call Type") + theme(text=element_text(size=25)) + scale_fill_viridis_d(option = "turbo")

#withouth rare calls
summary_df4.5 <- socresultscommon %>%
  group_by(behav_cat_at_call_A_B, call.type) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(behav_cat_at_call_A_B) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup()

ggplot(summary_df4.5,
       aes(x = behav_cat_at_call_A_B,
           y = reorder(call.type, proportion, max),
           fill = proportion)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") +
  theme_classic() + theme(text=element_text(size=25)) + labs(title = " ", x = "Behavioral Category", y = "Call Type", fill = "") + 
  geom_text(aes(label = n, color = proportion > 0.5), size = 5) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") 


#now without cc
socresultsnocc <- subset(socresults, call.type != 'CC')

summary_df5 <- socresultsnocc %>%
  group_by(behav_cat_at_call_A_B, call.type) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(behav_cat_at_call_A_B) %>%
  mutate(proportion = n / sum(n)) %>%
  ungroup()

ggplot(summary_df5, aes(y = behav_cat_at_call_A_B, x = proportion, fill = call.type)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Behavioral Category", fill = "Call Type") + theme(text=element_text(size=25))+ scale_fill_viridis_d(option = "turbo")


#fishers time
cont_table <- table(socresultsnocc$behav_cat_at_call_A_B, socresultsnocc$call.type)

fisher.test(cont_table, simulate.p.value = TRUE, B = 10000)


#p-value = 9.999e-05
#alternative hypothesis: two.sided

chisq.test(cont_table)$stdres

# BQCFC           DC          FOC       LHQCFC        LQCFC
# Affiliative  1.151406293 -5.807472279 -1.420571105  1.466060189  2.917988839
# Agonistic   -1.085431594  0.676840116  1.499296731  2.527517960 -0.358846907
# Both        -0.183386178 -5.692631665 -0.902655561  6.219019618  1.533002248
# Neutral     -0.257696262 11.020327422  1.151255883 -9.158278798 -4.382944213
# 
# QCFC           SC  Search Call          SWC            T
# Affiliative  0.625433694 -0.174194753 -1.815630339  0.557738527  2.021229960
# Agonistic   -0.809608342  0.276920282  0.016012444  1.179191236 -1.176629923
# Both         0.220765707  0.230921117 -2.517922755 -0.146994718 -1.253021961
# Neutral     -0.229312483 -0.230292280  4.243410616 -1.512184088 -0.268090533
# 
# UC           VC
# Affiliative -0.367794504 -0.008531987
# Agonistic   -0.743332121 -3.507662854
# Both        -0.762463279 -2.787084792
# Neutral      1.705429855  5.357274329

#must acknoedge the limitation of independence...


#let me put the cc back in wait

cont_table1 <- table(socresults$behav_cat_at_call_A_B, socresults$call.type)

fisher.test(cont_table1, simulate.p.value = TRUE, B = 10000)

#p-value = 9.999e-05

chisq.test(cont_table1)$stdres

# BQCFC          CC          DC         FOC      LHQCFC
# Affiliative   2.3107435  -7.2433563  -3.8004506  -0.5914343   4.8747945
# Agonistic     0.2426658  -9.7819397   3.4189467   2.9646713   7.4828797
# Both          1.8040346 -12.9088208  -3.5760418   0.3769102  13.3061443
# Neutral      -3.4372771  20.3903499   3.7096518  -1.4246544 -16.9325881
# 
# LQCFC        QCFC          SC Search Call         SWC
# Affiliative   5.0475190   1.6556397   0.1345450  -1.0570070   1.1991896
# Agonistic     2.5430431   0.4042412   0.7588460   1.0952829   2.2742056
# Both          5.7807594   2.0978140   0.8547364  -1.7949378   0.9318426
# Neutral      -9.7818959  -3.0666358  -1.0811211   1.4074576  -3.0728793
# 
# T          UC          VC
# Affiliative   2.7968005  -0.1349956   1.8307704
# Agonistic    -0.4331362  -0.5738908  -1.6331339
# Both         -0.2983673  -0.5465445  -0.1850613
# Neutral      -2.2890508   0.7922592  -0.6929061

#tried this heat map...i think it looks bad
ggplot(summary_df4,
       aes(x = behav_cat_at_call_A_B,
           y = reorder(call.type, proportion, max),
           fill = proportion)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") +
  theme_classic() + theme(text=element_text(size=25)) + labs(title = " ", x = "Behavioral Category for Both Bats", y = "Call Type", fill = "")


#try this one with behavior
summary_df6 <- socresults %>%
  group_by(behavior_at_call_A, behavior_at_call_B, call.type) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(behavior_at_call_A, behavior_at_call_B) %>%
  mutate(proportion_A = n / sum(n)) %>%
  group_by(behavior_at_call_B, behavior_at_call_A) %>%
  mutate(proportion_B = n / sum(n)) %>%
  ungroup()

summary_df6 <- summary_df6 |>
  filter(!is.na(behavior_at_call_A) & !is.na(behavior_at_call_B))

# Behavior A plot
plot_A <- ggplot(summary_df6,
                 aes(x = behavior_at_call_A,
                     y = reorder(call.type, proportion_A, max),
                     fill = proportion_A)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") +
  theme_classic() + 
  theme(text = element_text(size = 25)) + 
  labs(title = "Bat A", x = "Behavior at Call", y = "Call Type", fill = "")

# Behavior B plot
plot_B <- ggplot(summary_df6,
                 aes(x = behavior_at_call_B,
                     y = reorder(call.type, proportion_B, max),
                     fill = proportion_B)) +
  geom_tile() +
  scale_fill_viridis_c(labels = scales::percent, direction = -1, option = "magma") +
  theme_classic() + 
  geom_text(aes(label = n, color = proportion_B > 0.5), size = 3) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black"), guide = "none") +
  theme(text = element_text(size = 25)) + 
  labs(title = "Bat B", x = "Behavior at Call", y = "Call Type", fill = "")

# Combine side by side
plot_A + plot_B

plot_B

#that was...nothing
#try the stacked bar but without cc
summary_df7 <- socresultsnocc |>
  pivot_longer(
    cols = c(behavior_at_call_A, behavior_at_call_B),
    values_to = "behavior"
  ) |>
  filter(!is.na(call.type)) |>
  group_by(call.type, behavior) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(behavior) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

summary_df7 <- summary_df7 |>
  filter(!(is.na(behavior)))


ggplot(summary_df7, aes(y = behavior, x = prop, fill = call.type)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Behavior", fill = "Call Type") + theme(text=element_text(size=25)) + scale_fill_viridis_d(option = "turbo")


#fishers test
cont_table <- table(socresultsnocc$behavior, socresultsnocc$call.type)

fisher.test(cont_table, simulate.p.value = TRUE, B = 10000)




#chi squared timeeeeeee

chisq <- chisq.test(table(summary_df[["call.type"]], summary_df[["behav_cat"]]))
chisq$residuals

chisq1 <- chisq.test(table(summary_df1[["call.type"]], summary_df1[["behavior"]]))
chisq1$residuals

#these are all kind of close to 0







# filtered SNR combined social calls --------------------------------------

socresultsfilter <- socresults[socresults$snr_db > 5, ]

socresultsfilter$call.type[socresultsfilter$call.type=="squackB"]<-"DC"

socresultsfilter$call.type[socresultsfilter$call.type=="QCFHC"]<-"VC"

socresultsfilter$call.type[socresultsfilter$call.type=="UVC"]<-"VC"

socresultsfilter$call.type[socresultsfilter$call.type=="HQCFC"]<-"VC"

socresultsfilter$behav_cat_at_call_A_B <- with(socresultsfilter, case_when(
  is.na(behav_cat_at_call_A) ~ behav_cat_at_call_B,
  is.na(behav_cat_at_call_B) ~ behav_cat_at_call_A,
  behav_cat_at_call_A == "Affiliative" & behav_cat_at_call_B == "Affiliative" ~ "Affiliative",
  behav_cat_at_call_A == "Agonistic"   & behav_cat_at_call_B == "Agonistic"   ~ "Agonistic",
  behav_cat_at_call_A == "Neutral"     & behav_cat_at_call_B == "Neutral"     ~ "Neutral",
  behav_cat_at_call_A == "Affiliative" & behav_cat_at_call_B == "Agonistic"   ~ "Both",
  behav_cat_at_call_A == "Agonistic"   & behav_cat_at_call_B == "Affiliative" ~ "Both",
  behav_cat_at_call_A == "Neutral" | behav_cat_at_call_B == "Neutral"         ~ case_when(
    behav_cat_at_call_A == "Affiliative" | behav_cat_at_call_B == "Affiliative" ~ "Affiliative",
    behav_cat_at_call_A == "Agonistic"   | behav_cat_at_call_B == "Agonistic"   ~ "Agonistic"
  )
))


#pca and umap of the social calls

traits_socc<- socresultsfilter[3:99]
pca_socc <- prcomp(traits_socc, scale= TRUE)
summary(pca_socc)

socpcac <- autoplot(pca_socc, data = socresultsfilter, color = 'behav_cat_at_call_A_B', shape = 'call.type')
socpcac <- socpcac + theme_bw()
socpcac


# UMAP
socc_umap <- umap(traits_socc, n_components = 2)
layout <- socc_umap$layout

# one clean data frame
soccumap <- data.frame(
  X1 = layout[,1],
  X2 = layout[,2],
  behav = socresultsfilter$behav_cat_at_call_A_B,
  call.type = socresultsfilter$call.type
)


soccumap$behav <- as.factor(soccumap$behav)
soccumap$call.type <- as.factor(soccumap$call.type)


symbols_used <- c("circle", "square", "diamond", "triangle-up")

plot_ly(
  soccumap, x = ~X1, y = ~X2, color = ~call.type, symbol = ~behav, type = "scatter", mode = "markers",
  symbols = symbols_used, marker = list(
    size = 13.5,
    line = list(color = "black", width = 1)
  )
)

#its ugnlyyyyyyyyyy lets subset away cc
socresultsfilter1 <- subset(socresultsfilter, call.type != 'CC')

traits_socc1<- socresultsfilter1[3:99]
traits_socc1 <- traits_socc1[, apply(traits_socc1, 2, var, na.rm = TRUE) > 0]
pca_socc1 <- prcomp(traits_socc1, scale= TRUE)
summary(pca_socc1)

socpcac1 <- autoplot(pca_socc1, data = socresultsfilter1, color = 'call.type', shape = 'behav_cat_at_call_A_B')
socpcac1 <- socpcac1 + theme_bw()
socpcac1

# UMAP
socc_umap1 <- umap(traits_socc1, n_components = 2)
layout <- socc_umap1$layout

# one clean data frame
soccumap1 <- data.frame(
  X1 = layout[,1],
  X2 = layout[,2],
  behav = socresultsfilter1$behav_cat_at_call_A_B,
  call.type = socresultsfilter1$call.type
)


soccumap1$behav <- as.factor(soccumap1$behav)
soccumap1$call.type <- as.factor(soccumap1$call.type)


symbols_used <- c("circle", "square", "diamond", "triangle-up")

plot_ly(
  soccumap1, x = ~X1, y = ~X2, color = ~call.type, symbol = ~behav, type = "scatter", mode = "markers",
  symbols = symbols_used, marker = list(
    size = 13.5,
    line = list(color = "black", width = 1)
  )
)

#only color for behavior so when angie asks i can show her it looks bad
plot_ly(
  soccumap1, x = ~X1, y = ~X2, color = ~behav, type = "scatter", mode = "markers",
  symbols = symbols_used, marker = list(
    size = 13.5,
    line = list(color = "black", width = 1)
  )
)


#filtering out neutral
socresultsfilter2 <- subset(socresultsfilter, behav_cat_at_call_A_B != 'Neutral')

traits_socc2<- socresultsfilter2[3:99]
traits_socc2 <- traits_socc2[, apply(traits_socc2, 2, var, na.rm = TRUE) > 0]
pca_socc2 <- prcomp(traits_socc2, scale= TRUE)
summary(pca_socc2)

socpcac2 <- autoplot(pca_socc2, data = socresultsfilter2, color = 'call.type', shape = 'behav_cat_at_call_A_B')
socpcac2 <- socpcac2 + theme_bw()
socpcac2

# UMAP
socc_umap2 <- umap(traits_socc2, n_components = 2)
layout <- socc_umap2$layout

# one clean data frame
soccumap2 <- data.frame(
  X1 = layout[,1],
  X2 = layout[,2],
  behav = socresultsfilter2$behav_cat_at_call_A_B,
  call.type = socresultsfilter2$call.type
)


soccumap2$behav <- as.factor(soccumap2$behav)
soccumap2$call.type <- as.factor(soccumap2$call.type)


symbols_used <- c("circle", "square", "diamond", "triangle-up")

plot_ly(
  soccumap2, x = ~X1, y = ~X2, color = ~call.type, symbol = ~behav, type = "scatter", mode = "markers",
  symbols = symbols_used, marker = list(
    size = 13.5,
    line = list(color = "black", width = 1)
  )
)

#like why tf does it look like that
traits_soccf<- socresultsfilter2[3:99]
traits_soccf <- traits_soccf[, apply(traits_soccf, 2, var, na.rm = TRUE) > 0]
pca_soccf <- prcomp(traits_soccf, scale= TRUE)
summary(pca_soccf)

socpcacf <- autoplot(pca_soccf, data = socresultsfilter2, color = 'call.type')
socpcacf <- socpcacf + theme_bw()
socpcacf

#2d umap
socc_umapf <- umap(traits_soccf, n_components = 2)
labels_soccf <- socresultsfilter2[, "call.type"]
layout <- socc_umapf[["layout"]]
layout <- data.frame(layout)
soccumapf <- cbind(layout, socresultsfilter2$call.type)

umapsoccf_fig <- plot_ly(soccumapf, x = ~X1, y= ~X2, color = ~socresultsfilter2$call.type, symbol = ~socresultsfilter2$behav_cat_at_call_A_B, type = 'scatter', mode = 'markers', colors = "Accent", marker = list(size = 10, line = list(color = "black", width = 1)))
umapsoccf_fig







#i am looking at when the social calls happened within the call

socresults |>
  ggplot(aes(x = call_start_abs, y = 0, color = call.type)) +
  geom_point(shape = "|", size = 5) +
  facet_wrap(~ trial_id, ncol = 1, scales = "free_x") +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  theme_minimal() +
  theme(
    axis.text.y  = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid   = element_blank()
  ) +
  labs(x = "Time", y = NULL, title = "Call Timing by Trial", color = "Call Type") + scale_color_d3(palette = "category20")

#with behavior

# get behavior bouts for whichever subject you want (A or B)
behavior_rects <- video |>
  filter(subject_label == "A" & trial_id %in% c("T4", "T5", "T6", "T7")) |>
  select(trial_id, behavior_start_abs, behavior_end_abs, Behavioral.category)

socresults |>
  ggplot(aes(x = call_start_abs, y = 0)) +
  geom_rect(
    data = behavior_rects,
    aes(xmin = behavior_start_abs, xmax = behavior_end_abs,
        ymin = -0.5, ymax = 0.5, fill = Behavioral.category),
    inherit.aes = FALSE, alpha = 0.3
  ) +
  geom_point(aes(color = call.type), shape = "|", size = 5) +
  facet_wrap(~ trial_id, ncol = 1, scales = "free_x") +
  scale_x_datetime(date_labels = "%H:%M:%S") +
  scale_color_d3(palette = "category20") +
  theme_minimal() +
  labs(x = "Time", y = NULL, title = "Call Timing by Trial",
       color = "Call Type", fill = "Behavior")



#testing

squabble_calls <- socresults |>
  filter(behavior_at_call_A == "Squabble" | behavior_at_call_B == "Squabble") |>
  distinct(source, start.time)

socresults <- socresults |>
  anti_join(squabble_calls, by = c("source", "start.time")) |>
  bind_rows(
    socresults |>
      semi_join(squabble_calls, by = c("source", "start.time")) |>
      mutate(
        behavior_at_call_A  = ifelse(behavior_at_call_A == "Contact", NA, behavior_at_call_A),
        behavior_at_call_B  = ifelse(behavior_at_call_B == "Contact", NA, behavior_at_call_B),
        behav_cat_at_call_A = ifelse(behavior_at_call_A == "Contact", NA, behav_cat_at_call_A),
        behav_cat_at_call_B = ifelse(behavior_at_call_B == "Contact", NA, behav_cat_at_call_B)
      )
  )


socresultsnocc_fil <- subset(socresultsfilter, call.type != 'CC')

summary_df7f <- socresultsnocc_fil |>
  pivot_longer(
    cols = c(behavior_at_call_A, behavior_at_call_B),
    values_to = "behavior"
  ) |>
  filter(!is.na(call.type)) |>
  group_by(call.type, behavior) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(behavior) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

summary_df7f <- summary_df7f |>
  filter(!(is.na(behavior)))

#this ones actually good, proportion of call type by behavior

ggplot(summary_df7f, aes(y = behavior, x = prop, fill = call.type)) +
  geom_col(color = "black") + theme_minimal() + theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) + labs(title = " ", x = "Proportion", y = "Behavior", fill = "Call Type") + theme(text=element_text(size=25)) + scale_fill_viridis_d(option = "turbo")

#testing a new and improved heat map
# Add rows for call type x behavior pairs with no calls, so they show as 0 instead of blank
heat_df <- complete(summary_df7f, behavior, call.type, fill = list(prop = 0))

ggplot(heat_df, aes(x = call.type, y = behavior, fill = prop)) +
  geom_tile(color = "white", linewidth = 0.8) +
  scale_fill_viridis_c(option = "magma", direction = -1) +
  labs(x = "Call Type", y = "Behavior", fill = "Proportion") +
  theme_minimal() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        text = element_text(size = 25))
#adding labels

heat_df <- complete(summary_df7f, behavior, call.type, fill = list(prop = 0, n = 0))

# Totals for the axis labels
tot_b <- tapply(heat_df$n, heat_df$behavior, sum)
tot_c <- tapply(heat_df$n, heat_df$call.type, sum)

ggplot(heat_df, aes(x = call.type, y = behavior, fill = prop)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = ifelse(n > 0, n, ""), colour = prop > 0.35), size = 6) +   # calls per tile
  scale_colour_manual(values = c("black", "white"), guide = "none") +              # white text on dark tiles
  scale_fill_viridis_c(option = "magma", direction = -1) +
  scale_y_discrete(labels = function(b) paste0(b, " (n=", tot_b[b], ")")) +
  scale_x_discrete(labels = function(x) paste0(x, "\n(n=", tot_c[x], ")")) +
  labs(x = "Call Type", y = "Behavior", fill = "Proportion") +
  theme_minimal() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        text = element_text(size = 25))

#what the hell is a bubble plot...its ugly
mat <- xtabs(n ~ behavior + call.type, data = heat_df)
res <- suppressWarnings(chisq.test(mat)$stdres)      # standardized residuals

bub <- as.data.frame(as.table(res)); names(bub) <- c("behavior", "call.type", "resid")
bub$n <- as.data.frame(as.table(mat))$Freq
lim <- max(abs(bub$resid))

ggplot(bub, aes(call.type, behavior)) +
  geom_point(aes(size = n, fill = resid), shape = 21, colour = "grey30") +
  scale_size_area(max_size = 14, name = "Calls") +
  scale_fill_gradient2(low = "#2c7bb6", mid = "white", high = "#d7191c",
                       limits = c(-lim, lim), name = "Observed vs\nexpected") +
  labs(x = "Call Type", y = "Behavior") +
  theme_minimal() +
  theme(text = element_text(size = 22))

#were just messing around down here

behavior_counts <- socresultsnocc_fil |>
  pivot_longer(
    cols = c(behavior_at_call_A, behavior_at_call_B),
    values_to = "behavior"
  ) |>
  filter(!is.na(behavior)) |>
  group_by(call.type, behavior) |>
  summarise(n = n(), .groups = "drop")

contingency_table <- behavior_counts |>
  pivot_wider(names_from = call.type, values_from = n, values_fill = 0) |>
  column_to_rownames("behavior") |>
  as.matrix()

fisher.test(contingency_table, simulate.p.value = TRUE)

chisq_result <- chisq.test(contingency_table)$stdres



# B      BQCFC        DC        FOC    LHQCFC     LQCFC        QCFC          SC
# Contact       -0.1440833  1.3087929 -2.992927 -0.3951507 -2.060962  2.793477  1.04129406 -1.24207329
# Grooming       1.1730376 -1.6861797  7.673610 -1.3329807 -1.640580 -1.539621 -0.04366574 -0.39889043
# Moving        -0.4165835 -3.0847422  5.757151  3.2707853 -4.032770 -3.202968  0.63420951  1.27659452
# Scanning       5.1554753  2.3578260  2.988635 -1.5027943 -7.517854 -1.744370 -0.36486116 -0.07129495
# Wing Flapping  3.2793180 -1.5450919  9.298713  4.8355281 -4.789589 -2.845504 -1.36041122 -0.36551404
# Roosting      -2.3362235  2.5740066 -4.137848 -1.4832630  4.859980  1.469559 -1.42522317 -0.72241874
# Squabble      -4.2343911 -0.6400489 -9.484046 -1.9466625 12.360510  2.942265  0.07215735  0.65916379
# SWC          T         UC        VC
# Contact       -0.33680581  2.8186606 -0.2275085  1.030882
# Grooming      -0.86654412 -1.1158408 -0.3988904 -2.136678
# Moving         1.05676762 -0.4651157 -0.5670650  2.622371
# Scanning      -0.98459545 -1.6301870  0.9981294  6.705262
# Wing Flapping  1.81758131 -1.0224750 -0.3655140 -2.701828
# Roosting      -0.16459966  3.4845211  2.2952798 -4.390809
# Squabble      -0.09534047 -2.2262708 -1.3093796 -5.344351


corrplot(chisq_result$stdres, is.cor = FALSE, method = "color")

# run chi-square (with simulated p-value since your table is large/sparse)
chisq_result <- chisq.test(contingency_table, simulate.p.value = TRUE)

# pull standardized residuals
resid_matrix <- chisq_result$stdres

# visualize
corrplot(resid_matrix, is.cor = FALSE, method = "color",
         tl.col = "black", tl.srt = 45,
         col = colorRampPalette(c("purple", "white", "darkgreen"))(200),
         addgrid.col = "grey")


which(abs(resid_matrix) > 2, arr.ind = TRUE)

cramer_v(contingency_table)


pairwise_results <- pairwise_fisher_test(contingency_table, p.adjust.method = "BH", simulate.p.value = TRUE)
