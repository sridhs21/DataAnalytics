# The Alignment Paradox: Complete Analysis
# Swaroop Sridhar
# Data Analytics Fall 2025

# Load required libraries
library(dplyr)
library(ggplot2)
library(tidyr)
library(corrplot)
# library(car) # Not available
library(MASS)
library(randomForest)
library(caret)
library(pROC)
library(Metrics)

# Redirect output to a log file while keeping it in the console
sink("../output/project_output_log.txt", split = TRUE)

# Set working directory (adjust as needed)
# setwd("YOUR_PATH_HERE")

# SECTION 2: DATA DESCRIPTION AND PRELIMINARY ANALYSIS

# Load the dataset (NSCG 2023 Real Data)
nscg_path <- "../college_grads_2023/pcg23Public/epcg23.csv"
if (!file.exists(nscg_path)) {
  stop("Data file not found! Please check the path: ", nscg_path)
}

cat("Loading NSCG 2023 data... (This may take a moment)\n")
nscg <- read.csv(nscg_path)

# DATA PREPROCESSING FOR REAL DATA

# 1. Filter for International Graduates (Naturalized + Non-Citizens)
# CTZN: 2=Naturalized, 3=Permanent Resident, 4=Temporary Resident
data <- nscg %>%
  filter(CTZN %in% c(2, 3, 4))

# 2. Create Variables Mapped to Project Requirements

# Employment Status (LFSTAT: 1=Employed, 2=Unemployed, 3=NILF)
data$Employment_Status <- factor(ifelse(data$LFSTAT == 1, "Employed", 
                                 ifelse(data$LFSTAT == 2, "Unemployed", "NILF")))

# Filter out NILF for analysis
data <- data %>% filter(Employment_Status != "NILF")
data$Employment_Status <- droplevels(data$Employment_Status)

# Salary
# For Unemployed, Salary is NA. For Employed, filter out logical skips (9999998)
data$Salary <- ifelse(data$SALARY == 9999998, NA, data$SALARY)

# Filter: If Employed, must have valid salary. If Unemployed, keep.
data <- data %>%
  filter(Employment_Status == "Unemployed" | (Employment_Status == "Employed" & !is.na(Salary)))

# Visa Type
data$Visa_Type <- factor(data$CTZN, 
                         levels = c(2, 3, 4),
                         labels = c("Naturalized", "Permanent Resident", "Temporary Visa"))

# Field of Study (NDGMEMG - Major Group)
data$Field_of_Study <- as.factor(data$NDGMEMG)

# Job Sector (N2OCPRMG - Major Group)
data$Job_Sector <- as.factor(data$N2OCPRMG)

# Alignment Score (Innovation)
# Simple binary alignment: 100 if Field Major Group == Job Major Group, 0 otherwise
data$Alignment_Score <- ifelse(data$NDGMEMG == data$N2OCPRMG, 100, 0)

# Years Since Degree (Proxy for Experience)
# DGRYR is Degree Year. Reference Year is 2023.
data$Years_Since_Degree <- 2023 - data$DGRYR
data$Years_of_Experience <- data$Years_Since_Degree # Map to script variable name

# Job Match Variable (High vs Low Alignment)
# We define "High Job Match" as having a perfect Alignment Score (100)
data$Job_Match <- factor(ifelse(data$Alignment_Score == 100, "High", "Low"))

# Country of Origin (Not directly available in public file, using Visa Type as proxy for origin diversity)
data$Country_of_Origin <- data$Visa_Type 

# Data dimensions
cat("\nDATASET OVERVIEW (NSCG 2023 International Subset)\n")
cat("Number of records:", nrow(data), "\n")
cat("Number of variables:", ncol(data), "\n")

# Structure
str(data[, c("Salary", "Employment_Status", "Visa_Type", "Alignment_Score", "Years_of_Experience")])

# Summary statistics
summary(data[, c("Salary", "Employment_Status", "Visa_Type", "Alignment_Score", "Years_of_Experience")])

# Check for missing values
cat("\nMISSING VALUES\n")
colSums(is.na(data[, c("Salary", "Employment_Status", "Visa_Type", "Alignment_Score", "Years_of_Experience")]))

# Preliminary Analysis: Basic Distributions

## Figure 1: Employment Status Distribution
png("../figures/figure1_employment_distribution.png", width = 800, height = 600)
ggplot(data, aes(x = Employment_Status, fill = Employment_Status)) +
  geom_bar() +
  geom_text(stat = 'count', aes(label = ..count..), vjust = -0.5) +
  labs(title = "Figure 1: Distribution of Employment Status",
       x = "Employment Status", y = "Count") +
  theme_minimal() +
  scale_fill_manual(values = c("Employed" = "#2ecc71", "Unemployed" = "#e74c3c"))
dev.off()

## Figure 2: Job Match by Employment Status
png("../figures/figure2_job_match_employment.png", width = 800, height = 600)
ggplot(data, aes(x = Job_Match, fill = Employment_Status)) +
  geom_bar(position = "fill") +
  labs(title = "Figure 2: Employment Status by Job Match",
       x = "Job Match", y = "Proportion") +
  theme_minimal() +
  scale_fill_manual(values = c("Employed" = "#2ecc71", "Unemployed" = "#e74c3c"))
dev.off()

## Figure 3: Salary Distribution (Employed Only)
employed_data <- data %>% filter(Employment_Status == "Employed")

png("../figures/figure3_salary_distribution.png", width = 800, height = 600)
ggplot(employed_data, aes(x = Salary)) +
  geom_histogram(bins = 50, fill = "#3498db", alpha = 0.7) +
  geom_vline(aes(xintercept = mean(Salary, na.rm = TRUE)), 
             color = "red", linetype = "dashed", size = 1) +
  labs(title = "Figure 3: Distribution of Salaries (Employed Graduates)",
       x = "Salary ($)", y = "Frequency") +
  theme_minimal() +
  annotate("text", x = mean(employed_data$Salary, na.rm = TRUE) + 10000, 
           y = Inf, label = paste("Mean:", round(mean(employed_data$Salary, na.rm = TRUE))), 
           vjust = 2, color = "red")
dev.off()

## Figure 4: THE PARADOX - Salary by Job Match
png("../figures/figure4_alignment_paradox.png", width = 1000, height = 600)
ggplot(employed_data, aes(x = Job_Match, y = Salary, fill = Job_Match)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.2, alpha = 0.1, size = 0.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "red") +
  labs(title = "Figure 4: The Alignment Paradox - Salary Distribution by Job Match",
       subtitle = "Red diamond shows mean salary",
       x = "Job Match", y = "Salary ($)") +
  theme_minimal() +
  scale_fill_manual(values = c("High" = "#3498db", "Low" = "#95a5a6"))
dev.off()

# SECTION 3: EXPLORATORY ANALYSIS

cat("\nEXPLORATORY ANALYSIS\n")

# 3.1 Distribution Analysis of Key Variables

## Salary by Visa Type
png("../figures/figure5_salary_by_visa.png", width = 1000, height = 600)
ggplot(employed_data, aes(x = Visa_Type, y = Salary, fill = Visa_Type)) +
  geom_boxplot() +
  labs(title = "Figure 5: Salary Distribution by Visa Type",
       x = "Visa Type", y = "Salary ($)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
dev.off()

## Alignment Score Distribution
png("../figures/figure6_alignment_score.png", width = 800, height = 600)
ggplot(data, aes(x = Alignment_Score)) +
  geom_histogram(bins = 20, fill = "#9b59b6", alpha = 0.7) +
  labs(title = "Figure 6: Distribution of Field-Job Alignment Scores",
       x = "Alignment Score (0-100)", y = "Frequency") +
  theme_minimal()
dev.off()

## Salary by Alignment Score (showing the interaction)
png("../figures/figure7_salary_alignment_job_match.png", width = 1200, height = 600)
ggplot(employed_data, aes(x = Alignment_Score, y = Salary, color = Job_Match)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_smooth(method = "lm", se = TRUE, size = 1.5) +
  facet_wrap(~ Visa_Type, nrow = 2) +
  labs(title = "Figure 7: Salary vs Alignment Score by Job Match and Visa Type",
       x = "Alignment Score", y = "Salary ($)") +
  theme_minimal() +
  scale_color_manual(values = c("High" = "#e74c3c", "Low" = "#3498db"))
dev.off()

# 3.2 Statistical Tests

## T-test: Salary difference by Job Match
cat("\nT-TEST: Salary by Job Match\n")
t_test_result <- t.test(Salary ~ Job_Match, data = employed_data)
print(t_test_result)

## Chi-square: Employment status by Job Match
cat("\nCHI-SQUARE: Employment by Job Match\n")
chi_test <- chisq.test(table(data$Job_Match, data$Employment_Status))
print(chi_test)

## ANOVA: Salary across visa types
cat("\nANOVA: Salary by Visa Type\n")
anova_result <- aov(Salary ~ Visa_Type, data = employed_data)
print(summary(anova_result))

# 3.3 Correlation Analysis (Continuous Variables)

continuous_vars <- employed_data %>%
  dplyr::select(Salary, Alignment_Score, Years_of_Experience)

png("../figures/figure8_correlation_matrix.png", width = 800, height = 800)
cor_matrix <- cor(continuous_vars, use = "complete.obs")
corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         title = "Figure 8: Correlation Matrix of Continuous Variables",
         mar = c(0,0,2,0))
dev.off()

# 3.4 Data Quality Assessment

## Check for outliers in salary
Q1 <- quantile(employed_data$Salary, 0.25, na.rm = TRUE)
Q3 <- quantile(employed_data$Salary, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1
outlier_threshold_low <- Q1 - 1.5 * IQR_val
outlier_threshold_high <- Q3 + 1.5 * IQR_val

cat("\nOUTLIER ANALYSIS\n")
cat("Q1:", Q1, "\n")
cat("Q3:", Q3, "\n")
cat("IQR:", IQR_val, "\n")
cat("Lower threshold:", outlier_threshold_low, "\n")
cat("Upper threshold:", outlier_threshold_high, "\n")
cat("Number of outliers:", sum(employed_data$Salary < outlier_threshold_low | 
                                employed_data$Salary > outlier_threshold_high, na.rm = TRUE), "\n")

# 3.5 Variance Analysis - Testing the "High Risk, High Reward" Hypothesis

variance_by_match <- employed_data %>%
  group_by(Job_Match) %>%
  summarise(
    Mean_Salary = mean(Salary, na.rm = TRUE),
    SD_Salary = sd(Salary, na.rm = TRUE),
    Variance = var(Salary, na.rm = TRUE),
    CV = sd(Salary, na.rm = TRUE) / mean(Salary, na.rm = TRUE),
    N = n()
  )

cat("\nVARIANCE ANALYSIS: Evidence of Paradox\n")
print(variance_by_match)

## Levene's test for equality of variances
cat("\nLEVENE'S TEST: Variance Equality\n")
# levene_test <- leveneTest(Salary ~ Job_Match, data = employed_data)
# print(levene_test)
cat("Skipped (car package not available)\n")

# SECTION 4: MODEL DEVELOPMENT

cat("\n\nMODEL DEVELOPMENT\n")

# Prepare data: Split into train and test sets (70/30)
set.seed(123)

# For classification models (unemployment prediction)
train_index_class <- createDataPartition(data$Employment_Status, p = 0.7, list = FALSE)
train_class <- data[train_index_class, ]
test_class <- data[-train_index_class, ]

# For regression models (salary prediction) - only employed
employed_complete <- employed_data %>% drop_na(Salary)
train_index_reg <- createDataPartition(employed_complete$Salary, p = 0.7, list = FALSE)
train_reg <- employed_complete[train_index_reg, ]
test_reg <- employed_complete[-train_index_reg, ]

cat("\nTraining set (classification):", nrow(train_class), "records\n")
cat("Test set (classification):", nrow(test_class), "records\n")
cat("Training set (regression):", nrow(train_reg), "records\n")
cat("Test set (regression):", nrow(test_reg), "records\n")

# MODEL 1: Logistic Regression (Unemployment Prediction)

cat("\n\nMODEL 1: LOGISTIC REGRESSION\n")

# Build model
log_model <- glm(Employment_Status ~ Job_Match + Visa_Type + 
                   Field_of_Study + Years_of_Experience,
                 data = train_class, family = binomial)

# Summary
cat("\nModel Summary:\n")
print(summary(log_model))

# Odds Ratios
cat("\nOdds Ratios:\n")
print(exp(coef(log_model)))

# Predictions on test set
pred_prob_log <- predict(log_model, test_class, type = "response")
pred_class_log <- ifelse(pred_prob_log > 0.5, "Unemployed", "Employed")
pred_class_log <- factor(pred_class_log, levels = c("Employed", "Unemployed"))

# Confusion Matrix
conf_matrix_log <- confusionMatrix(pred_class_log, test_class$Employment_Status)
cat("\nConfusion Matrix:\n")
print(conf_matrix_log)

# ROC Curve
roc_log <- roc(test_class$Employment_Status, pred_prob_log)
png("../figures/figure9_roc_logistic.png", width = 800, height = 600)
plot(roc_log, main = "Figure 9: ROC Curve - Logistic Regression", 
     col = "#e74c3c", lwd = 2)
text(0.5, 0.3, paste("AUC =", round(pROC::auc(roc_log), 3)), cex = 1.5)
dev.off()

cat("\nAUC:", pROC::auc(roc_log), "\n")

# MODEL 2: Random Forest Classifier (Unemployment Prediction)

cat("\n\nMODEL 2: RANDOM FOREST CLASSIFIER\n")

# Build model
rf_class_model <- randomForest(Employment_Status ~ Job_Match + Visa_Type + 
                                  Field_of_Study + Years_of_Experience,
                                data = train_class, ntree = 500, importance = TRUE)

# Model details
cat("\nModel Summary:\n")
print(rf_class_model)

# Variable Importance
cat("\nVariable Importance:\n")
print(importance(rf_class_model))

png("../figures/figure10_variable_importance_class.png", width = 1000, height = 600)
varImpPlot(rf_class_model, main = "Figure 10: Variable Importance - Classification")
dev.off()

# Predictions
pred_rf_class <- predict(rf_class_model, test_class)

# Confusion Matrix
conf_matrix_rf_class <- confusionMatrix(pred_rf_class, test_class$Employment_Status)
cat("\nConfusion Matrix:\n")
print(conf_matrix_rf_class)

# ROC Curve
pred_prob_rf <- predict(rf_class_model, test_class, type = "prob")[, "Unemployed"]
roc_rf_class <- roc(test_class$Employment_Status, pred_prob_rf)
cat("\nAUC:", pROC::auc(roc_rf_class), "\n")

# MODEL 3: Multiple Linear Regression (Salary Prediction)

cat("\n\nMODEL 3: MULTIPLE LINEAR REGRESSION\n")

# Build model
lm_model <- lm(Salary ~ Job_Match + Visa_Type + 
                 Field_of_Study + Years_of_Experience,
               data = train_reg)

# Summary
cat("\nModel Summary:\n")
print(summary(lm_model))

# Check for multicollinearity
cat("\nVIF (Variance Inflation Factors):\n")
# print(vif(lm_model))
cat("Skipped (car package not available)\n")

# Predictions
pred_lm <- predict(lm_model, test_reg)

# Evaluation metrics
mae_lm <- mae(test_reg$Salary, pred_lm)
rmse_lm <- rmse(test_reg$Salary, pred_lm)
r2_lm <- cor(test_reg$Salary, pred_lm)^2

cat("\nModel Performance:\n")
cat("MAE:", mae_lm, "\n")
cat("RMSE:", rmse_lm, "\n")
cat("R-squared:", r2_lm, "\n")

# Residual plots
png("../figures/figure11_residuals_lm.png", width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm_model)
dev.off()

# Actual vs Predicted
png("../figures/figure12_actual_vs_predicted_lm.png", width = 800, height = 600)
plot(test_reg$Salary, pred_lm, 
     main = "Figure 12: Actual vs Predicted Salary - Linear Regression",
     xlab = "Actual Salary", ylab = "Predicted Salary",
     pch = 19, col = rgb(0, 0, 1, 0.3))
abline(0, 1, col = "red", lwd = 2)
text(max(test_reg$Salary) * 0.7, max(pred_lm) * 0.3, 
     paste("R² =", round(r2_lm, 3)), cex = 1.5)
dev.off()

# MODEL 4: Random Forest Regressor (Salary Prediction)

cat("\n\nMODEL 4: RANDOM FOREST REGRESSOR\n")

# Build model
rf_reg_model <- randomForest(Salary ~ Job_Match + Visa_Type + 
                               Field_of_Study + Years_of_Experience,
                             data = train_reg, ntree = 500, importance = TRUE)

# Model details
cat("\nModel Summary:\n")
print(rf_reg_model)

# Variable Importance
cat("\nVariable Importance:\n")
print(importance(rf_reg_model))

png("../figures/figure13_variable_importance_reg.png", width = 1000, height = 600)
varImpPlot(rf_reg_model, main = "Figure 13: Variable Importance - Salary Prediction")
dev.off()

# Predictions
pred_rf_reg <- predict(rf_reg_model, test_reg)

# Evaluation metrics
mae_rf <- mae(test_reg$Salary, pred_rf_reg)
rmse_rf <- rmse(test_reg$Salary, pred_rf_reg)
r2_rf <- cor(test_reg$Salary, pred_rf_reg)^2

cat("\nModel Performance:\n")
cat("MAE:", mae_rf, "\n")
cat("RMSE:", rmse_rf, "\n")
cat("R-squared:", r2_rf, "\n")

# Actual vs Predicted
png("../figures/figure14_actual_vs_predicted_rf.png", width = 800, height = 600)
plot(test_reg$Salary, pred_rf_reg, 
     main = "Figure 14: Actual vs Predicted Salary - Random Forest",
     xlab = "Actual Salary", ylab = "Predicted Salary",
     pch = 19, col = rgb(1, 0, 0, 0.3))
abline(0, 1, col = "blue", lwd = 2)
text(max(test_reg$Salary) * 0.7, max(pred_rf_reg) * 0.3, 
     paste("R² =", round(r2_rf, 3)), cex = 1.5)
dev.off()

# MODEL COMPARISON

cat("\n\nMODEL COMPARISON\n")

# Classification Models Comparison
cat("\nClassification Models (Unemployment Prediction)\n")
comparison_class <- data.frame(
  Model = c("Logistic Regression", "Random Forest"),
  Accuracy = c(conf_matrix_log$overall['Accuracy'], 
               conf_matrix_rf_class$overall['Accuracy']),
  Precision = c(conf_matrix_log$byClass['Precision'], 
                conf_matrix_rf_class$byClass['Precision']),
  Recall = c(conf_matrix_log$byClass['Recall'], 
             conf_matrix_rf_class$byClass['Recall']),
  F1 = c(conf_matrix_log$byClass['F1'], 
         conf_matrix_rf_class$byClass['F1']),
  AUC = c(pROC::auc(roc_log), pROC::auc(roc_rf_class))
)
print(comparison_class)

# Regression Models Comparison
cat("\nRegression Models (Salary Prediction)\n")
comparison_reg <- data.frame(
  Model = c("Linear Regression", "Random Forest"),
  MAE = c(mae_lm, mae_rf),
  RMSE = c(rmse_lm, rmse_rf),
  R_squared = c(r2_lm, r2_rf)
)
print(comparison_reg)

# Save comparison tables
write.csv(comparison_class, "../output/model_comparison_classification.csv", row.names = FALSE)
write.csv(comparison_reg, "../output/model_comparison_regression.csv", row.names = FALSE)

# TESTING THE PARADOX HYPOTHESIS

cat("\n\nTESTING THE PARADOX HYPOTHESIS\n")

# Interaction analysis: Job Match × Visa Type
interaction_model <- lm(Salary ~ Job_Match * Visa_Type,
                        data = train_reg)

cat("\nInteraction Model Summary:\n")
print(summary(interaction_model))

# Stratified analysis by alignment level
employed_complete$Alignment_Category <- cut(employed_complete$Alignment_Score, 
                                            breaks = c(0, 40, 70, 100),
                                            labels = c("Low", "Medium", "High"))

stratified_analysis <- employed_complete %>%
  group_by(Job_Match, Alignment_Category) %>%
  summarise(
    Mean_Salary = mean(Salary, na.rm = TRUE),
    SD_Salary = sd(Salary, na.rm = TRUE),
    Unemployment_Rate = sum(is.na(Salary)) / n(),
    N = n()
  )

cat("\nStratified Analysis by Alignment:\n")
print(stratified_analysis)

# Visualization of the paradox
png("../figures/figure15_alignment_paradox_by_visa.png", width = 1200, height = 600)
ggplot(employed_complete, aes(x = Alignment_Category, y = Salary, 
                              fill = Job_Match)) +
  geom_boxplot() +
  facet_wrap(~ Visa_Type, nrow = 2) +
  labs(title = "Figure 15: The Alignment Paradox - Salary by Alignment and Visa Type",
       x = "Field-Job Alignment", y = "Salary ($)") +
  theme_minimal() +
  scale_fill_manual(values = c("High" = "#e74c3c", "Low" = "#3498db"))
dev.off()

cat("\n\nANALYSIS COMPLETE\n")
cat("All figures saved as PNG files.\n")
cat("Model comparison tables saved as CSV files.\n")

# Stop redirecting output
sink()