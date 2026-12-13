install.packages("tidyverse")
install.packages("janitor")
install.packages("lava")
install.packages("caret")
install.packages("cluster")
install.packages("factoextra")
install.packages("pROC")
install.packages("corrplot")

library(tidyverse)
library(janitor)
library(lava)
library(caret)
library(cluster)
library(factoextra)
library(pROC)
library(corrplot)

raw_data <- read_csv("C:\\Users\\LENOVO\\Desktop\\git\\1_setup_and_cleaning\\global_cancer_patients_2015_2024.csv")

df <- raw_data %>% clean_names()

glimpse(df)
summary(df)

cat("Before removing duplicates:", nrow(df), "\n")
df <- df %>% distinct()
cat("After removing duplicates:", nrow(df), "\n")

colSums(is.na(df))

df <- df %>%
  mutate(across(where(is.numeric), ~ ifelse(is.na(.), median(., na.rm = TRUE), .))) %>%
  mutate(across(where(is.character), ~ ifelse(is.na(.) | . == "", "Unknown", .)))


if ("gender" %in% names(df)) df$gender <- as.factor(df$gender)
if ("country_region" %in% names(df)) df$country_region <- as.factor(df$country_region)
if ("cancer_type" %in% names(df)) df$cancer_type <- as.factor(df$cancer_type)
if ("cancer_stage" %in% names(df)) df$cancer_stage <- as.factor(df$cancer_stage)


numeric_cols <- intersect(
  c("age", "treatment_cost_usd", "survival_years", "severity_score",
    "genetic_risk", "air_pollution", "alcohol_use", "smoking", "obesity"),
  names(df)
)
df <- df %>% mutate(across(all_of(numeric_cols), as.numeric))


if ("treatment_cost_usd" %in% names(df)) {
  df <- df %>% filter(treatment_cost_usd >= 0)
}
if ("survival_years" %in% names(df)) {
  df <- df %>% filter(survival_years >= 0)
}


write_csv(df, "cleaned_cancer_patients.csv")

df_fe <- df


if ("age" %in% names(df_fe)) {
  df_fe <- df_fe %>%
    mutate(
      age_group = case_when(
        age < 35 ~ "Young Adult (<35)",
        age >= 35 & age < 55 ~ "Middle Aged (35-54)",
        age >= 55 & age < 70 ~ "Senior (55-69)",
        age >= 70 ~ "Elderly (70+)",
        TRUE ~ "Unknown"
      ),
      age_group = factor(age_group, levels = c("Young Adult (<35)", "Middle Aged (35-54)", "Senior (55-69)", "Elderly (70+)", "Unknown"))
    )
}


if (all(c("treatment_cost_usd", "survival_years") %in% names(df_fe))) {
  df_fe <- df_fe %>%
    mutate(
      cost_per_survival_year = treatment_cost_usd / (survival_years + 1) 
    )
}


if ("treatment_cost_usd" %in% names(df_fe)) {
  cost_median <- median(df_fe$treatment_cost_usd, na.rm = TRUE)
  df_fe <- df_fe %>%
    mutate(
      high_cost_flag = factor(
        ifelse(treatment_cost_usd > cost_median, "High_Cost", "Low_Cost"),
        levels = c("Low_Cost", "High_Cost")
      )
    )
}


risk_present <- intersect(c("genetic_risk", "air_pollution", "alcohol_use", "smoking", "obesity"), names(df_fe))
if (length(risk_present) >= 2) {
  df_fe <- df_fe %>%
    mutate(
      composite_risk_score = rowMeans(across(all_of(risk_present)), na.rm = TRUE)
    )
}

glimpse(df_fe)

 