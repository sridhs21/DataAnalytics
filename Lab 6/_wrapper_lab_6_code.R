
# Automated plot capture for lab_6_code.R

# Set output directory
output_dir <- "C:/Users/swaro/OneDrive/Desktop/Classes/Data Analytics/DataAnalytics/Lab 6"

# Start PDF device for plots
pdf_file <- file.path(output_dir, "lab_6_code_plots.pdf")
pdf(pdf_file, width = 11, height = 8.5)

# Source the original R script (suppress console output)
tryCatch({
    invisible(capture.output(source("C:/Users/swaro/OneDrive/Desktop/Classes/Data Analytics/DataAnalytics/Lab 6/lab_6_code.R")))
}, error = function(e) {
    # Silently handle errors
})

# Close PDF device
dev.off()

cat("Plots saved to:", pdf_file, "\n")
