

#loading packages

if (!require(ggplot2))
  install.packages("ggplot2")
if (!require(dplyr))
  install.packages("dplyr")
library(ggplot2)
library(dplyr)

#absolute path

data <- read.csv("/Users/hilaryarteaga/Downloads/PTERONOTOUS.DATA.CSV",
                 fileEncoding = "UTF-8-BOM")

# displaying overall data

colnames(data)
table(data$SOCIAL)
str(data)
summary(data$TOTAL.DURATION)

#finding outliers, mean duration, median duration, SD duration of calls seperated by Y/N social

count_outliers <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  lower <- q[1] - 1.5 * iqr
  upper <- q[2] + 1.5 * iqr
  sum(x < lower | x > upper, na.rm = TRUE)
}

find_outliers <- function(data, group_var, value_var) {
  data %>% group_by({{group_var}}) %>%
    mutate (
      Q1 = quantile({{value_var}}, 0.25, na.rm = TRUE),
      Q3 = quantile({{value_var}}, 0.75, na.rm = TRUE),
      IQR = Q3 - Q1,
      Lower = Q1 - 1.5 * IQR,
      Upper = Q3 + 1.5 * IQR,
      Is_Outlier = {{value_var}} < Lower |
        {{value_var}} > Upper
    ) %>%
    filter(Is_Outlier) %>%
    select(ID, CALLTYPE, SOCIAL, TOTAL.DURATION)
}

summary_stats <- data %>%
  group_by(SOCIAL) %>%
  summarise(
    Mean_Duration = round(mean(TOTAL.DURATION, na.rm = TRUE), 2),
    Median_Duration = round(median(TOTAL.DURATION, na.rm = TRUE), 2),
    SD_Duration = round(sd(TOTAL.DURATION, na.rm = TRUE), 2),
    Outliers = count_outliers(TOTAL.DURATION),
    Count = n()
  )

print("Summary of Total Duration by Social Status (milliseconds):")
print(summary_stats)
outliers_table <- find_outliers(data, SOCIAL, TOTAL.DURATION)
print("Outliers in Total Duration (milliseconds):")
print(outliers_table)

# Social vs Non-Social Call Duration Box Plot

ggplot(data, aes(x = SOCIAL, y = TOTAL.DURATION, fill = SOCIAL)) +
  geom_boxplot() +
  labs(title = "Call Duration: Social vs. Non-Social",
       x = "Social Status (Y = Yes, N = No)",
       y = "Total Duration (milliseconds)",
       fill = "Social Status") +
  theme_minimal() +
  scale_fill_manual(
    values = c("N" = "#FF9999", "Y" = "#66CC99"),
    labels = c("N (Non-Social)", "Y (Social)")
  ) +
  theme(legend.position = "top")
print("Column names:")
print(colnames(data))
print("SOCIAL column distribution:")
print(table(data$SOCIAL))
print("Data structure:")
print(str(data))

# box plot quartiles

print("Summary of TOTAL.DURATION:")
print(summary(data$TOTAL.DURATION))


# shapiro wilk normality test data validaion

print("Validating non-social data (SOCIAL = 'N'):")
nonsocial_data <- data[data$SOCIAL == "N", ]

if (nrow(nonsocial_data) == 0) {
  print("Warning: No rows with SOCIAL = 'N' found.")
} else {
  print(paste("Found", nrow(nonsocial_data), "non-social rows."))
  print("Summary of TOTAL.DURATION for SOCIAL = 'N':")
  print(summary(nonsocial_data$TOTAL.DURATION))
}

# shaprio wilk normality test for social calls

norm_social <- shapiro.test(data$TOTAL.DURATION[data$SOCIAL == "Y"])
norm_nonsocial <- shapiro.test(data$TOTAL.DURATION[data$SOCIAL == "N"])
print("Shapiro-Wilk Normality Test for Social Calls (Y):")
print(norm_social)

# shapiro wilk normality test for non social calls

print("Shapiro-Wilk Normality Test for Non-Social Calls (N):")
print(norm_nonsocial)

# shapiro wilk normality test for all calls together

norm_all <- shapiro.test(data$TOTAL.DURATION)
print("Shapiro-Wilk Normality Test for All Calls (n=150):")
print(norm_all)

# wilcoxon rank sum test

wilcox_test <- wilcox.test(TOTAL.DURATION ~ SOCIAL, data = data)
print("Wilcoxon Rank-Sum Test for Social vs. Non-Social Calls:")
print(wilcox_test)
