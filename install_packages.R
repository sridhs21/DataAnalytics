# Install missing R packages
cat("Installing missing R packages...\n\n")

packages_to_install <- c("class", "caret", "ggfortify")

for (pkg in packages_to_install) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat(paste("Installing:", pkg, "\n"))
    install.packages(pkg, repos = "https://cran.r-project.org", dependencies = TRUE)
    cat(paste("✓ Installed:", pkg, "\n\n"))
  } else {
    cat(paste("✓ Already installed:", pkg, "\n\n"))
  }
}

cat("\nAll packages installed successfully!\n")
