library(caret); library(randomForest); library(xgboost); library(pROC)
library(corrplot); library(ROSE); library(cluster); library(moments)

set.seed(42)
output_dir <- "outputs"
if (!dir.exists(output_dir)) dir.create(output_dir)

cat("Loading Bank Marketing dataset from bank-full.csv...\n")
df <- read.csv("bank+marketing/bank/bank-full.csv", sep=";", stringsAsFactors=FALSE)
df <- as.data.frame(lapply(df, function(x) if(is.character(x)) gsub('"','',x) else x))
df[,c("age","balance","day","duration","campaign","pdays","previous")] <- 
  lapply(df[,c("age","balance","day","duration","campaign","pdays","previous")], as.numeric)
categorical_vars <- c("job","marital","education","default","housing","loan","contact","month","poutcome")
df[categorical_vars] <- lapply(df[categorical_vars], factor)
df$y <- factor(df$y, levels=c("no","yes"))

cat(sprintf("Dataset: %d rows, %d columns\n\n", nrow(df), ncol(df)))

cat("SECTION 1: EXPLORATORY DATA ANALYSIS\n\n")
cat("Target Distribution:\n"); print(table(df$y))
numerical_features <- c("age","balance","day","duration","campaign","pdays","previous")

png(file.path(output_dir,"01_eda_visualizations.png"), width=5000, height=4000, res=250)
par(mfrow=c(4,3), mar=c(4,4,3,1))
barplot(table(df$y), main="Target Distribution", col=c("salmon","lightgreen"))
hist(df$age, breaks=30, main="Age", col="steelblue")
hist(df$balance[df$balance<quantile(df$balance,0.99)], breaks=50, main="Balance", col="goldenrod")
barplot(sort(table(df$job),decreasing=TRUE), main="Job", col="cyan3", horiz=TRUE, las=1, cex.names=0.6)
barplot(table(df$education), main="Education", col="purple", las=2)
pie(table(df$marital), main="Marital", col=c("#ff9999","#66b3ff","#99ff99"))
barplot(table(df$contact), main="Contact", col="coral")
hist(df$campaign[df$campaign<=10], breaks=10, main="Campaign", col="darkorange")
barplot(table(df$poutcome), main="Prev Outcome", col="mediumseagreen", las=2)
boxplot(duration~y, data=df[df$duration<quantile(df$duration,0.95),], main="Duration by Target", col=c("salmon","lightgreen"))
plot(table(df$month)[c("jan","feb","mar","apr","may","jun","jul","aug","sep","oct","nov","dec")], type="o", main="Monthly Activity", col="navy", lwd=2, pch=19)
plot(df$age[1:3000], df$balance[1:3000], pch=19, cex=0.5, col=ifelse(df$y[1:3000]=="yes","red","blue"), main="Age vs Balance")
dev.off()

df_numeric <- df; df_numeric$y_numeric <- as.numeric(df$y)-1
for(col in categorical_vars) df_numeric[[col]] <- as.numeric(df_numeric[[col]])
correlation_matrix <- cor(df_numeric[,c(numerical_features,"y_numeric")])
png(file.path(output_dir,"02_correlation_matrix.png"), width=3000, height=2500, res=250)
corrplot(correlation_matrix, method="color", addCoef.col="black", number.cex=0.7, tl.col="black", tl.srt=45, title="Correlation Matrix", mar=c(0,0,2,0))
dev.off()

cat("\nSECTION 2: MODEL DEVELOPMENT\n\n")
X <- df[,names(df)!="y"]; y <- df$y
X_encoded <- as.data.frame(model.matrix(~.-1, data=X))
colnames(X_encoded) <- make.names(colnames(X_encoded))
train_index <- createDataPartition(y, p=0.8, list=FALSE)
X_train <- X_encoded[train_index,]; X_test <- X_encoded[-train_index,]
y_train <- y[train_index]; y_test <- y[-train_index]

preprocess_params <- preProcess(X_train, method=c("center","scale"))
X_train_scaled <- predict(preprocess_params, X_train)
X_test_scaled <- predict(preprocess_params, X_test)

train_data_balanced <- ovun.sample(y_train~., data=cbind(X_train_scaled, y_train=y_train), method="over", p=0.5, seed=42)$data
X_train_balanced <- train_data_balanced[,names(train_data_balanced)!="y_train"]
y_train_balanced <- train_data_balanced$y_train

lr_model <- glm(y_train~., data=cbind(X_train_scaled, y_train=y_train), family=binomial())
lr_pred_prob <- predict(lr_model, newdata=X_test_scaled, type="response")
lr_pred_class <- factor(ifelse(lr_pred_prob>0.5,"yes","no"), levels=c("no","yes"))
lr_conf_matrix <- confusionMatrix(lr_pred_class, y_test, positive="yes")
lr_roc <- roc(y_test, lr_pred_prob, levels=c("no","yes"), direction="<")
cat(sprintf("Logistic Regression ROC-AUC: %.4f\n", auc(lr_roc)))

cat("Training Random Forest...\n")
rf_model <- randomForest(x=X_train_balanced, y=y_train_balanced, ntree=100, importance=TRUE)
rf_pred_prob <- predict(rf_model, newdata=X_test_scaled, type="prob")[,"yes"]
rf_pred_class <- predict(rf_model, newdata=X_test_scaled, type="class")
rf_conf_matrix <- confusionMatrix(rf_pred_class, y_test, positive="yes")
rf_roc <- roc(y_test, rf_pred_prob, levels=c("no","yes"), direction="<")
cat(sprintf("Random Forest ROC-AUC: %.4f\n", auc(rf_roc)))

y_train_numeric <- as.numeric(y_train)-1; y_test_numeric <- as.numeric(y_test)-1
dtrain <- xgb.DMatrix(data=as.matrix(X_train_scaled), label=y_train_numeric)
dtest <- xgb.DMatrix(data=as.matrix(X_test_scaled), label=y_test_numeric)
scale_pos_weight <- sum(y_train_numeric==0)/sum(y_train_numeric==1)
xgb_params <- list(objective="binary:logistic", eval_metric="auc", max_depth=5, eta=0.1, scale_pos_weight=scale_pos_weight)
xgb_model <- xgb.train(params=xgb_params, data=dtrain, nrounds=100, verbose=0)
xgb_pred_prob <- predict(xgb_model, dtest)
xgb_pred_class <- factor(ifelse(xgb_pred_prob>0.5,"yes","no"), levels=c("no","yes"))
xgb_conf_matrix <- confusionMatrix(xgb_pred_class, y_test, positive="yes")
xgb_roc <- roc(y_test, xgb_pred_prob, levels=c("no","yes"), direction="<")
cat(sprintf("XGBoost ROC-AUC: %.4f (BEST)\n", auc(xgb_roc)))

optimal_k <- 4
kmeans_model <- kmeans(X_train_scaled[sample(nrow(X_train_scaled),5000),], centers=optimal_k, nstart=10)
cat(sprintf("K-Means: %d clusters\n", optimal_k))

pca_model <- prcomp(X_train_scaled, center=FALSE, scale.=FALSE)
explained_var <- cumsum(pca_model$sdev^2/sum(pca_model$sdev^2))
X_train_pca <- predict(pca_model, X_train_scaled)[,1:10]
X_test_pca <- predict(pca_model, X_test_scaled)[,1:10]
dtrain_pca <- xgb.DMatrix(data=X_train_pca, label=y_train_numeric)
dtest_pca <- xgb.DMatrix(data=X_test_pca, label=y_test_numeric)
xgb_pca_model <- xgb.train(params=xgb_params, data=dtrain_pca, nrounds=100, verbose=0)
xgb_pca_pred_prob <- predict(xgb_pca_model, dtest_pca)
xgb_pca_roc <- roc(y_test, xgb_pca_pred_prob, levels=c("no","yes"), direction="<")
cat(sprintf("XGBoost+PCA ROC-AUC: %.4f\n", auc(xgb_pca_roc)))

png(file.path(output_dir,"03_model_results.png"), width=5000, height=3500, res=250)
par(mfrow=c(3,3), mar=c(5,4,3,1))
plot(lr_roc, col="blue", lwd=2, main="ROC Curves")
lines(rf_roc, col="orange", lwd=2); lines(xgb_roc, col="green", lwd=2); lines(xgb_pca_roc, col="red", lwd=2)
abline(0,1,lty=2)
legend("bottomright", legend=c(sprintf("LR (%.3f)",auc(lr_roc)), sprintf("RF (%.3f)",auc(rf_roc)), sprintf("XGB (%.3f)",auc(xgb_roc)), sprintf("XGB+PCA (%.3f)",auc(xgb_pca_roc))), col=c("blue","orange","green","red"), lwd=2, cex=0.7)
conf_mat <- xgb_conf_matrix$table
image(1:2, 1:2, t(conf_mat[2:1,]), col=heat.colors(100)[100:1], main="XGBoost Confusion Matrix", xlab="Predicted", ylab="Actual", xaxt="n", yaxt="n")
axis(1, at=1:2, labels=c("No","Yes")); axis(2, at=1:2, labels=c("Yes","No"))
text(rep(1:2,each=2), rep(2:1,2), labels=as.vector(t(conf_mat[2:1,])), cex=1.5, font=2)
rf_imp <- importance(rf_model)
barplot(head(sort(rf_imp[,"MeanDecreaseGini"],decreasing=TRUE),10), horiz=TRUE, las=1, col="forestgreen", main="RF Features", cex.names=0.6)
xgb_imp <- xgb.importance(model=xgb_model, feature_names=colnames(X_train_scaled))
barplot(head(xgb_imp$Gain,10), names.arg=head(xgb_imp$Feature,10), horiz=TRUE, las=1, col="coral", main="XGBoost Features", cex.names=0.6)
plot(1:min(20,length(explained_var)), explained_var[1:min(20,length(explained_var))], type="b", pch=19, col="purple", lwd=2, main="PCA Variance", xlab="Components", ylab="Cumulative Variance")
abline(h=0.90, col="red", lty=2); abline(h=0.95, col="orange", lty=2)
dev.off()

cat("\nSECTION 3: DECISION ANALYSIS\n\n")
tn <- xgb_conf_matrix$table[1,1]; fp <- xgb_conf_matrix$table[1,2]
fn <- xgb_conf_matrix$table[2,1]; tp <- xgb_conf_matrix$table[2,2]
net_benefit <- tp*200 - (tp+fp)*5
random_net <- round(sum(y_test=="yes")*200 - length(y_test)*5)
cat(sprintf("Net Benefit (Model): €%s\n", format(net_benefit, big.mark=",")))
cat(sprintf("Net Benefit (Random): €%s\n", format(random_net, big.mark=",")))

thresholds <- seq(0.3,0.7,0.1)
for(t in thresholds) {
  pred <- factor(ifelse(xgb_pred_prob>t,"yes","no"), levels=c("no","yes"))
  cm <- confusionMatrix(pred, y_test, positive="yes")
  cat(sprintf("Threshold %.1f: Precision=%.3f, Recall=%.3f\n", t, cm$byClass["Pos Pred Value"], cm$byClass["Sensitivity"]))
}

png(file.path(output_dir,"04_decision_analysis.png"), width=4000, height=2500, res=250)
par(mfrow=c(2,3), mar=c(5,4,3,2))
barplot(c(random_net, net_benefit), names.arg=c("Random","Model"), col=c("lightcoral","lightgreen"), main="Net Benefit", ylab="€")
precisions <- sapply(thresholds, function(t) confusionMatrix(factor(ifelse(xgb_pred_prob>t,"yes","no"), levels=c("no","yes")), y_test, positive="yes")$byClass["Pos Pred Value"])
recalls <- sapply(thresholds, function(t) confusionMatrix(factor(ifelse(xgb_pred_prob>t,"yes","no"), levels=c("no","yes")), y_test, positive="yes")$byClass["Sensitivity"])
plot(thresholds, precisions, type="b", col="blue", lwd=2, pch=19, main="Threshold Optimization", ylim=c(0,1))
lines(thresholds, recalls, type="b", col="red", lwd=2, pch=15)
legend("right", legend=c("Precision","Recall"), col=c("blue","red"), lwd=2)
hist(xgb_pred_prob[y_test=="no"], breaks=30, col=rgb(1,0,0,0.5), main="Confidence", xlim=c(0,1))
hist(xgb_pred_prob[y_test=="yes"], breaks=30, col=rgb(0,1,0,0.5), add=TRUE)
abline(v=0.5, lwd=2, lty=2)
dev.off()

cat("\nANALYSIS COMPLETE\n")
cat("Files saved:\n  01_eda_visualizations.png\n  02_correlation_matrix.png\n  03_model_results.png\n  04_decision_analysis.png\n")