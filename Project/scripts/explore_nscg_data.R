# 🎓 NSCG 2023 Data Exploration Script
# This script explores the real NSCG 2023 dataset found in the college_grads_2023 folder.

# Load necessary libraries
library(dplyr)
library(ggplot2)

# 1. Load the Data
# Note: The file is large (~50MB+), so reading might take a moment.
nscg_path <- "../college_grads_2023/pcg23Public/epcg23.csv"

if (file.exists(nscg_path)) {
  cat("Loading NSCG 2023 data...\n")
  nscg <- read.csv(nscg_path)
  cat("Data loaded successfully. Dimensions:", dim(nscg)[1], "rows,", dim(nscg)[2], "columns.\n")
} else {
  stop("Data file not found! Please check the path.")
}

# 2. Variable Inspection

# A. Citizenship Status (CTZUS)
# CTZUS: Citizenship status
cat("\nCitizenship Status (CTZUS)\n")
print(class(nscg$CTZUS))
print(table(nscg$CTZUS))

cat("\nCitizenship Indicator (CTZN)\n")
print(table(nscg$CTZN))

cat("\nForeign Citizenship (CTZFOR)\n")
print(table(nscg$CTZFOR))

# B. Salary (SALARY)
cat("\nSalary Summary\n")
summary(nscg$SALARY)

# C. Field of Study (DGRDG)
# DGRDG: Degree field code
cat("\nField of Study (DGRDG) - First 10 unique codes\n")
print(head(unique(nscg$DGRDG), 10))

# D. Occupation (N3OCPR)
# N3OCPR: Principal Job Occupation Code
cat("\nOccupation (N3OCPR) - First 10 unique codes\n")
print(head(unique(nscg$N3OCPR), 10))

# 3. Filter for International Graduates
# Based on SAS Formats:
# CTZN "1" = Native (Born US or Born Abroad US Parents)
# CTZN "2" = Naturalized
# CTZN "3" = Permanent Resident
# CTZN "4" = Temporary Resident

# We define "International" as Naturalized (2) + Non-Citizens (3, 4)
international_grads <- nscg %>%
  filter(CTZN %in% c("2", "3", "4")) %>%
  filter(SALARY != 9999998) # Remove logical skips/missing salary

cat("\nInternational Graduates Subset\n")
cat("Total International Graduates (Naturalized + Non-Citizen) with Salary:", nrow(international_grads), "\n")
print(table(international_grads$CTZN))

# 4. Create Alignment Score
# We use Major Group Codes for Field (NDGMEMG) and Occupation (N2OCPRMG)
# Note: N2OCPRMG is the Major Occupation Group variable in 2023 data.
# Both use 1-7 scale (Computer, Bio, Physical, Social, Eng, S&E Rel, Non-S&E)

# Check if variables exist
if("NDGMEMG" %in% names(international_grads) && "N2OCPRMG" %in% names(international_grads)) {
  
  # Create simple binary alignment first
  international_grads$Aligned <- international_grads$NDGMEMG == international_grads$N2OCPRMG
  
  cat("\nAlignment Summary\n")
  print(table(international_grads$Aligned))
  
  # Calculate Alignment Score (Simple 100 for match, 0 for mismatch for now)
  # You can make this more complex later (e.g., partial credit)
  international_grads$Alignment_Score <- ifelse(international_grads$Aligned, 100, 0)
  
  cat("\nAlignment Score created. Mean score:", mean(international_grads$Alignment_Score), "\n")
  
} else {
  cat("\nWarning: Could not find NDGMEMG or N2OCPRMG variables.\n")
  cat("Available variables:", head(names(international_grads)), "...\n")
}

cat("\nReady for analysis! Use 'international_grads' dataframe for your models.\n")

