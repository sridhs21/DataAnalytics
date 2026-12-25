# NYC Housing Data Analysis - R Script

library(ggplot2)
library(dplyr)
library(caret)
library(randomForest)
library(class)
library(corrplot)

dir.create("plots", showWarnings = FALSE)

# Load data
data <- read.csv("C:/Users/swaro/OneDrive/Desktop/Classes/Data Analytics/DataAnalytics/Assignment 5/NYC_Citywide_Annualized_Calendar_Sales_Update_20241107.csv", stringsAsFactors = FALSE)

# Fix numeric columns that have commas
data$LAND.SQUARE.FEET <- as.numeric(gsub(",", "", data$LAND.SQUARE.FEET))
data$GROSS.SQUARE.FEET <- as.numeric(gsub(",", "", data$GROSS.SQUARE.FEET))
data$SALE.PRICE <- as.numeric(gsub(",", "", data$SALE.PRICE))

print("Dataset loaded:")
print(paste("Dimensions:", nrow(data), "rows,", ncol(data), "columns"))

# QUESTION 1: SINGLE BOROUGH ANALYSIS

# Filter for Manhattan (Borough 1)
borough1_data <- data %>% filter(BOROUGH == 1)
print(paste("Borough 1 (Manhattan) size:", nrow(borough1_data)))

# QUESTION 1.B: EXPLORATORY DATA ANALYSIS

borough1_clean <- borough1_data %>% filter(SALE.PRICE > 0)
print(paste("After removing zero prices:", nrow(borough1_clean)))

print("Sale Price Statistics:")
print(summary(borough1_clean$SALE.PRICE))

# Plot 1: Price distributions
png("plots/1b_price_distribution.png", width=1200, height=800, res=120)
par(mfrow=c(2,2))
hist(borough1_clean$SALE.PRICE, breaks=50, main="Sale Price Distribution", 
     xlab="Sale Price", col="lightblue")
hist(log10(borough1_clean$SALE.PRICE), breaks=50, main="Log10 Sale Price", 
     xlab="Log10(Sale Price)", col="lightgreen")
boxplot(borough1_clean$SALE.PRICE, main="Sale Price Boxplot", ylab="Price")
boxplot(log10(borough1_clean$SALE.PRICE), main="Log10 Price Boxplot", ylab="Log10(Price)")
dev.off()
print("Saved: plots/1b_price_distribution.png")

# Identify outliers using IQR
Q1 <- quantile(borough1_clean$SALE.PRICE, 0.25)
Q3 <- quantile(borough1_clean$SALE.PRICE, 0.75)
IQR_value <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value

outliers <- borough1_clean %>% 
  filter(SALE.PRICE < lower_bound | SALE.PRICE > upper_bound)

print(paste("Number of outliers:", nrow(outliers)))
print(paste("Percentage of outliers:", round(nrow(outliers)/nrow(borough1_clean)*100, 2), "%"))

# Plot 2: Outliers
png("plots/1b_outliers.png", width=1400, height=600, res=120)
par(mfrow=c(1,2))

plot(1:nrow(borough1_clean), borough1_clean$SALE.PRICE, 
     pch=20, col="blue", log="y", main="Sale Prices with Outliers Highlighted",
     xlab="Data Point", ylab="Sale Price (log scale)")
points(which(borough1_clean$SALE.PRICE %in% outliers$SALE.PRICE), 
       outliers$SALE.PRICE, pch=17, col="red", cex=1.5)
abline(h=upper_bound, col="red", lty=2, lwd=2)
abline(h=lower_bound, col="red", lty=2, lwd=2)
legend("topright", c("Normal", "Outliers", "Bounds"), 
       col=c("blue", "red", "red"), pch=c(20, 17, NA), lty=c(NA, NA, 2))

boxplot(list(Normal=borough1_clean$SALE.PRICE[!(borough1_clean$SALE.PRICE %in% outliers$SALE.PRICE)],
             Outliers=outliers$SALE.PRICE),
        main="Normal vs Outliers", ylab="Sale Price", log="y", col=c("lightblue", "lightcoral"))

dev.off()
print("Saved: plots/1b_outliers.png")

# Plot 3: Neighborhoods
png("plots/1b_neighborhoods.png", width=1400, height=600, res=120)
par(mfrow=c(1,2), mar=c(8,4,4,2))

top_neighborhoods <- head(sort(table(borough1_clean$NEIGHBORHOOD), decreasing=TRUE), 15)
barplot(top_neighborhoods, main="Top 15 Neighborhoods by Sales Count",
        las=2, col="steelblue", cex.names=0.7)

avg_price <- borough1_clean %>% 
  group_by(NEIGHBORHOOD) %>% 
  summarise(avg_price = mean(SALE.PRICE)) %>%
  arrange(desc(avg_price)) %>%
  head(15)

barplot(avg_price$avg_price, names.arg=avg_price$NEIGHBORHOOD,
        main="Top 15 Neighborhoods by Avg Price", las=2, col="darkgreen", cex.names=0.7)

dev.off()
print("Saved: plots/1b_neighborhoods.png")

# QUESTION 1.C: REGRESSION ANALYSIS

regression_data <- borough1_clean %>%
  filter(SALE.PRICE > 1000,
         SALE.PRICE < quantile(SALE.PRICE, 0.95),
         !is.na(RESIDENTIAL.UNITS),
         !is.na(COMMERCIAL.UNITS),
         !is.na(TOTAL.UNITS),
         !is.na(LAND.SQUARE.FEET),
         !is.na(GROSS.SQUARE.FEET),
         GROSS.SQUARE.FEET > 0,
         LAND.SQUARE.FEET > 0)

print(paste("Regression dataset size:", nrow(regression_data)))

numeric_cols <- c("RESIDENTIAL.UNITS", "COMMERCIAL.UNITS", 
                  "TOTAL.UNITS", "LAND.SQUARE.FEET", "GROSS.SQUARE.FEET")

set.seed(42)
train_index <- createDataPartition(regression_data$SALE.PRICE, p=0.8, list=FALSE)
train_data <- regression_data[train_index, ]
test_data <- regression_data[-train_index, ]

X_train <- train_data[, numeric_cols]
y_train <- train_data$SALE.PRICE
X_test <- test_data[, numeric_cols]
y_test <- test_data$SALE.PRICE

# Linear Regression
lm_model <- lm(y_train ~ ., data=X_train)
lm_pred <- predict(lm_model, X_test)
lm_r2 <- cor(y_test, lm_pred)^2
lm_rmse <- sqrt(mean((y_test - lm_pred)^2))

print("Linear Regression Results:")
print(paste("R²:", round(lm_r2, 4)))
print(paste("RMSE: $", format(lm_rmse, big.mark=",", scientific=FALSE)))

# Random Forest
rf_model <- randomForest(x=X_train, y=y_train, ntree=100, maxnodes=50)
rf_pred <- predict(rf_model, X_test)
rf_r2 <- cor(y_test, rf_pred)^2
rf_rmse <- sqrt(mean((y_test - rf_pred)^2))

print("Random Forest Results:")
print(paste("R²:", round(rf_r2, 4)))
print(paste("RMSE: $", format(rf_rmse, big.mark=",", scientific=FALSE)))

# Plot 4: Regression results
png("plots/1c_regression_results.png", width=1400, height=1000, res=120)
par(mfrow=c(2,2))

plot(y_test, lm_pred, pch=20, col=rgb(0,0,1,0.5),
     main=paste("Linear Regression (R² =", round(lm_r2, 3), ")"),
     xlab="Actual Price", ylab="Predicted Price")
abline(0, 1, col="red", lwd=2)

plot(lm_pred, y_test - lm_pred, pch=20, col=rgb(0,0,1,0.5),
     main="Linear Regression Residuals",
     xlab="Predicted Price", ylab="Residuals")
abline(h=0, col="red", lwd=2)

plot(y_test, rf_pred, pch=20, col=rgb(0,1,0,0.5),
     main=paste("Random Forest (R² =", round(rf_r2, 3), ")"),
     xlab="Actual Price", ylab="Predicted Price")
abline(0, 1, col="red", lwd=2)

plot(rf_pred, y_test - rf_pred, pch=20, col=rgb(0,1,0,0.5),
     main="Random Forest Residuals",
     xlab="Predicted Price", ylab="Residuals")
abline(h=0, col="red", lwd=2)

dev.off()
print("Saved: plots/1c_regression_results.png")

# Plot 5: Feature importance
png("plots/1c_feature_importance.png", width=1000, height=600, res=120)
par(mar=c(5,8,4,2))
importance <- importance(rf_model)
importance_sorted <- sort(importance[,1], decreasing=FALSE)
barplot(importance_sorted, horiz=TRUE, las=1, col="darkgreen",
        main="Random Forest Feature Importance", xlab="Importance")
dev.off()
print("Saved: plots/1c_feature_importance.png")

# QUESTION 1.D: CLASSIFICATION ANALYSIS

classification_data <- borough1_clean %>%
  filter(SALE.PRICE > 1000,
         !is.na(GROSS.SQUARE.FEET),
         GROSS.SQUARE.FEET > 0,
         !is.na(NEIGHBORHOOD))

top_neighborhoods <- names(head(sort(table(classification_data$NEIGHBORHOOD), decreasing=TRUE), 10))
classification_data <- classification_data %>% 
  filter(NEIGHBORHOOD %in% top_neighborhoods)

neighborhood_counts <- table(classification_data$NEIGHBORHOOD)
valid_neighborhoods <- names(neighborhood_counts[neighborhood_counts >= 30])
classification_data <- classification_data %>%
  filter(NEIGHBORHOOD %in% valid_neighborhoods)

print(paste("Classification dataset size:", nrow(classification_data)))
print(paste("Number of neighborhoods:", length(unique(classification_data$NEIGHBORHOOD))))

set.seed(42)
train_idx <- createDataPartition(classification_data$NEIGHBORHOOD, p=0.8, list=FALSE)
train_class <- classification_data[train_idx, ]
test_class <- classification_data[-train_idx, ]

X_train_class <- data.frame(
  SALE.PRICE = train_class$SALE.PRICE,
  GROSS.SQUARE.FEET = train_class$GROSS.SQUARE.FEET
)
y_train_class <- train_class$NEIGHBORHOOD

X_test_class <- data.frame(
  SALE.PRICE = test_class$SALE.PRICE,
  GROSS.SQUARE.FEET = test_class$GROSS.SQUARE.FEET
)
y_test_class <- test_class$NEIGHBORHOOD

# Scale features for k-NN
X_train_scaled <- scale(X_train_class)
X_test_scaled <- scale(X_test_class, 
                       center=attr(X_train_scaled, "scaled:center"),
                       scale=attr(X_train_scaled, "scaled:scale"))

# k-NN
knn_pred <- knn(train=X_train_scaled, test=X_test_scaled, cl=y_train_class, k=5)

# Random Forest Classifier
rf_class <- randomForest(x=X_train_class, y=as.factor(y_train_class), ntree=100)
rf_class_pred <- predict(rf_class, X_test_class)

# Calculate metrics
calc_metrics <- function(actual, predicted) {
  cm <- confusionMatrix(factor(predicted, levels=levels(as.factor(actual))), 
                        as.factor(actual))
  
  accuracy <- cm$overall['Accuracy']
  precision <- mean(cm$byClass[,'Precision'], na.rm=TRUE)
  recall <- mean(cm$byClass[,'Recall'], na.rm=TRUE)
  f1 <- mean(cm$byClass[,'F1'], na.rm=TRUE)
  
  list(accuracy=accuracy, precision=precision, recall=recall, f1=f1, cm=cm$table)
}

knn_metrics <- calc_metrics(y_test_class, knn_pred)
print("k-NN Results:")
print(paste("Accuracy:", round(knn_metrics$accuracy, 4)))
print(paste("Precision:", round(knn_metrics$precision, 4)))
print(paste("Recall:", round(knn_metrics$recall, 4)))
print(paste("F1-Score:", round(knn_metrics$f1, 4)))

rf_metrics <- calc_metrics(y_test_class, rf_class_pred)
print("Random Forest Classifier Results:")
print(paste("Accuracy:", round(rf_metrics$accuracy, 4)))
print(paste("Precision:", round(rf_metrics$precision, 4)))
print(paste("Recall:", round(rf_metrics$recall, 4)))
print(paste("F1-Score:", round(rf_metrics$f1, 4)))

# Plot 6: Classification results
png("plots/1d_classification_results.png", width=1400, height=600, res=120)
par(mfrow=c(1,2))

metrics_matrix <- matrix(c(knn_metrics$accuracy, knn_metrics$precision, knn_metrics$recall, knn_metrics$f1,
                           rf_metrics$accuracy, rf_metrics$precision, rf_metrics$recall, rf_metrics$f1),
                         nrow=2, byrow=TRUE)
colnames(metrics_matrix) <- c("Accuracy", "Precision", "Recall", "F1-Score")
rownames(metrics_matrix) <- c("k-NN", "Random Forest")

barplot(t(metrics_matrix), beside=TRUE, col=c("steelblue", "darkgreen", "orange", "purple"),
        main="Classification Model Performance", ylim=c(0, 1), las=1,
        legend.text=TRUE, args.legend=list(x="topleft"))

cm_prop <- rf_metrics$cm / rowSums(rf_metrics$cm)
corrplot(cm_prop, is.corr=FALSE, method="color", tl.col="black",
         title="Random Forest Confusion Matrix", mar=c(0,0,2,0))

dev.off()
print("Saved: plots/1d_classification_results.png")

# QUESTION 2: SECOND BOROUGH (Brooklyn = 3)

borough2_data <- data %>% filter(BOROUGH == 3)
print(paste("Borough 2 (Brooklyn) size:", nrow(borough2_data)))

borough2_clean <- borough2_data %>% 
  filter(SALE.PRICE > 1000,
         SALE.PRICE < quantile(SALE.PRICE, 0.95, na.rm=TRUE))

# QUESTION 2.A: Apply regression models to Brooklyn

borough2_reg <- borough2_clean %>%
  filter(!is.na(RESIDENTIAL.UNITS),
         !is.na(COMMERCIAL.UNITS),
         !is.na(TOTAL.UNITS),
         !is.na(LAND.SQUARE.FEET),
         !is.na(GROSS.SQUARE.FEET),
         GROSS.SQUARE.FEET > 0,
         LAND.SQUARE.FEET > 0)

X_borough2 <- borough2_reg[, numeric_cols]
y_borough2 <- borough2_reg$SALE.PRICE

print(paste("Borough 2 regression data:", nrow(borough2_reg)))

# Apply models
lm_pred_b2 <- predict(lm_model, X_borough2)
lm_r2_b2 <- cor(y_borough2, lm_pred_b2)^2
lm_rmse_b2 <- sqrt(mean((y_borough2 - lm_pred_b2)^2))

print("Linear Regression on Borough 2:")
print(paste("R²:", round(lm_r2_b2, 4)))
print(paste("RMSE: $", format(lm_rmse_b2, big.mark=",", scientific=FALSE)))

rf_pred_b2 <- predict(rf_model, X_borough2)
rf_r2_b2 <- cor(y_borough2, rf_pred_b2)^2
rf_rmse_b2 <- sqrt(mean((y_borough2 - rf_pred_b2)^2))

print("Random Forest on Borough 2:")
print(paste("R²:", round(rf_r2_b2, 4)))
print(paste("RMSE: $", format(rf_rmse_b2, big.mark=",", scientific=FALSE)))

# Plot 7: Borough 2 regression
png("plots/2a_borough2_regression.png", width=1400, height=1000, res=120)
par(mfrow=c(2,2))

plot(y_borough2, lm_pred_b2, pch=20, col=rgb(0,0,1,0.5),
     main=paste("LM on Borough 2 (R² =", round(lm_r2_b2, 3), ")"),
     xlab="Actual Price", ylab="Predicted Price")
abline(0, 1, col="red", lwd=2)

plot(lm_pred_b2, y_borough2 - lm_pred_b2, pch=20, col=rgb(0,0,1,0.5),
     main="LM Residuals on Borough 2",
     xlab="Predicted Price", ylab="Residuals")
abline(h=0, col="red", lwd=2)

plot(y_borough2, rf_pred_b2, pch=20, col=rgb(0,1,0,0.5),
     main=paste("RF on Borough 2 (R² =", round(rf_r2_b2, 3), ")"),
     xlab="Actual Price", ylab="Predicted Price")
abline(0, 1, col="red", lwd=2)

plot(rf_pred_b2, y_borough2 - rf_pred_b2, pch=20, col=rgb(0,1,0,0.5),
     main="RF Residuals on Borough 2",
     xlab="Predicted Price", ylab="Residuals")
abline(h=0, col="red", lwd=2)

dev.off()
print("Saved: plots/2a_borough2_regression.png")

# Plot 8: Performance comparison
png("plots/2a_performance_comparison.png", width=1000, height=600, res=120)
comparison <- matrix(c(lm_r2, lm_r2_b2, rf_r2, rf_r2_b2), nrow=2, byrow=TRUE)
colnames(comparison) <- c("Borough 1", "Borough 2")
rownames(comparison) <- c("Linear Regression", "Random Forest")
barplot(comparison, beside=TRUE, col=c("steelblue", "darkgreen"),
        main="R² Comparison: Borough 1 vs Borough 2", ylim=c(0, 1),
        legend.text=TRUE, args.legend=list(x="topright"))
dev.off()
print("Saved: plots/2a_performance_comparison.png")

# QUESTION 2.B: Apply classification models to Brooklyn

borough2_class <- borough2_clean %>%
  filter(SALE.PRICE > 1000,
         !is.na(GROSS.SQUARE.FEET),
         GROSS.SQUARE.FEET > 0,
         !is.na(NEIGHBORHOOD))

X_b2_class <- data.frame(
  SALE.PRICE = borough2_class$SALE.PRICE,
  GROSS.SQUARE.FEET = borough2_class$GROSS.SQUARE.FEET
)
y_b2_class <- borough2_class$NEIGHBORHOOD

print(paste("Borough 2 classification data:", nrow(borough2_class)))
print(paste("Unique neighborhoods:", length(unique(y_b2_class))))

X_b2_scaled <- scale(X_b2_class, 
                     center=attr(X_train_scaled, "scaled:center"),
                     scale=attr(X_train_scaled, "scaled:scale"))

knn_pred_b2 <- knn(train=X_train_scaled, test=X_b2_scaled, cl=y_train_class, k=5)
rf_pred_b2_class <- predict(rf_class, X_b2_class)

print("NOTE: Models predict Manhattan neighborhoods for Brooklyn data")
print("Poor performance is expected (different neighborhoods)")

knn_match_rate <- mean(as.character(knn_pred_b2) %in% unique(as.character(y_b2_class)))
rf_match_rate <- mean(as.character(rf_pred_b2_class) %in% unique(as.character(y_b2_class)))

print(paste("k-NN match rate:", round(knn_match_rate*100, 2), "%"))
print(paste("RF match rate:", round(rf_match_rate*100, 2), "%"))

# Plot 9: Classification generalization
png("plots/2b_classification_generalization.png", width=1000, height=600, res=120)
par(mar=c(10,4,4,2))
pred_dist_knn <- table(knn_pred_b2)

barplot(head(sort(pred_dist_knn, decreasing=TRUE), 10), 
        main="Top 10 Predicted Neighborhoods on Brooklyn (k-NN)",
        las=2, col="steelblue", cex.names=0.7, ylab="Count")

dev.off()
print("Saved")


