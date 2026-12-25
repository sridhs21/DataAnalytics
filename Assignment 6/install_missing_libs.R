packages <- c("xgboost", "pROC", "corrplot", "ROSE", "cluster", "moments")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}
