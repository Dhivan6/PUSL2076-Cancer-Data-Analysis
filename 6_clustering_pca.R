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

if ("treatment_cost_usd" %in% names(df_fe)) {
  p1 <- ggplot(df_fe, aes(x = treatment_cost_usd)) +
    geom_histogram(bins = 30, fill = "purple", color = "white", alpha = 0.85) +
    labs(
      title = "Distribution of Cancer Treatment Cost (USD)",
      subtitle = "Global Cancer Patients Dataset (2015–2024)",
      x = "Treatment Cost (USD)",
      y = "Number of Patients"
    ) +
    theme_minimal()
  print(p1)
}


if (all(c("cancer_type", "treatment_cost_usd") %in% names(df_fe))) {
  p2 <- ggplot(df_fe, aes(x = reorder(cancer_type, treatment_cost_usd, median), y = treatment_cost_usd, fill = cancer_type)) +
    geom_boxplot(show.legend = FALSE, outlier.alpha = 0.3) +
    coord_flip() +
    labs(
      title = "Treatment Cost Comparison Across Cancer Types",
      subtitle = "Median cost and spread highlight high-burden cancer categories",
      x = "Cancer Type",
      y = "Treatment Cost (USD)"
    ) +
    theme_minimal()
  print(p2)
}


if (all(c("age_group", "survival_years") %in% names(df_fe))) {
  p3 <- ggplot(df_fe, aes(x = age_group, y = survival_years, fill = age_group)) +
    geom_boxplot(show.legend = FALSE) +
    labs(
      title = "Survival Years Across Age Groups",
      subtitle = "Evaluating age-related differences in post-diagnosis survival",
      x = "Age Group",
      y = "Survival Years"
    ) +
    theme_minimal()
  print(p3)
}

num_df <- df_fe %>%
  select(where(is.numeric)) %>%
  select(where(~ sum(!is.na(.x)) > 1)) 

if (ncol(num_df) >= 2) {
  cor_matrix <- cor(num_df, use = "pairwise.complete.obs")
  cor_matrix[is.na(cor_matrix)] <- 0 
  
  corrplot(
    cor_matrix,
    method = "color",
    type = "upper",
    tl.cex = 0.8,
    title = "Correlation Matrix of Numeric Features",
    mar = c(0, 0, 2, 0)
  )
}

set.seed(123)  


candidate_predictors <- intersect(
  c("age", "survival_years", "severity_score", "cancer_type", "cancer_stage", "gender", "composite_risk_score"),
  names(df_fe)
)

model_df <- df_fe %>%
  select(all_of(c("treatment_cost_usd", candidate_predictors))) %>%
  drop_na()


train_index <- createDataPartition(model_df$treatment_cost_usd, p = 0.8, list = FALSE)
train_data <- model_df[train_index, ]
test_data  <- model_df[-train_index, ]


lm_base <- lm(treatment_cost_usd ~ ., data = train_data)
summary(lm_base)


lm_tuned <- step(lm_base, direction = "both", trace = FALSE)
summary(lm_tuned)


pred_base  <- predict(lm_base, newdata = test_data)
pred_tuned <- predict(lm_tuned, newdata = test_data)


eval_regression <- function(actual, predicted, label) {
  rmse <- sqrt(mean((actual - predicted)^2))
  mae  <- mean(abs(actual - predicted))
  r2   <- cor(actual, predicted)^2
  data.frame(Model = label, RMSE = round(rmse, 2), MAE = round(mae, 2), R_squared = round(r2, 4))
}

reg_results <- rbind(
  eval_regression(test_data$treatment_cost_usd, pred_base, "Baseline Linear Regression"),
  eval_regression(test_data$treatment_cost_usd, pred_tuned, "Tuned (Stepwise) Linear Regression")
)
print(reg_results)


par(mfrow = c(2, 2))
plot(lm_tuned)
par(mfrow = c(1, 1))

cluster_features <- intersect(
  c("age", "treatment_cost_usd", "survival_years", "severity_score", "composite_risk_score"),
  names(df_fe)
)

cluster_df <- df_fe %>%
  select(all_of(cluster_features)) %>%
  drop_na()

cluster_scaled <- scale(cluster_df)


fviz_nbclust(cluster_scaled, kmeans, method = "wss", k.max = 8) +
  labs(
    title = "Elbow Method for Optimal Number of Clusters (k)",
    subtitle = "Evaluating within-cluster sum of squares (WSS)"
  )


set.seed(123)
km_model <- kmeans(cluster_scaled, centers = 3, nstart = 25)


cluster_df$cluster <- factor(km_model$cluster)
cluster_summary <- cluster_df %>%
  group_by(cluster) %>%
  summarise(
    count = n(),
    across(where(is.numeric), ~ round(mean(.x, na.rm = TRUE), 2))
  )
print(cluster_summary)



pca_res <- prcomp(cluster_scaled, center = FALSE, scale. = FALSE)

pca_df <- data.frame(
  PC1 = pca_res$x[, 1],
  PC2 = pca_res$x[, 2],
  cluster = factor(km_model$cluster)
)


ggplot(pca_df, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.75, size = 2) +
  stat_ellipse(type = "norm", level = 0.95, linewidth = 0.8) +
  labs(
    title = "K-Means Patient Segments (PCA View)",
    subtitle = paste("Optimal clusters (k) =", length(unique(km_model$cluster))),
    x = paste0("PC1 (", round(summary(pca_res)$importance[2, 1] * 100, 1), "% variance)"),
    y = paste0("PC2 (", round(summary(pca_res)$importance[2, 2] * 100, 1), "% variance)"),
    color = "Cluster"
  ) +
  theme_minimal()
