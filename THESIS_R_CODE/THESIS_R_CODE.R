## Setting Directory and preparing for First Objective

setwd("F:/documents from desktop/Thesis_Final/1")
# Install the readxl package if not already installed
install.packages("readxl")

# Load the readxl package
library(readxl)

# Set the file path (assuming the file is in your working directory)
file_path <- "Final_Dataset - Copy.xlsx"

# Import the Excel file
data <- read_excel(file_path)

# View the first few rows of the dataset
head(data)

################################_____________________####################
# Load libraries
library(dplyr)
library(openxlsx)

# Read data
df <- readxl::read_excel("F:/documents from desktop/Thesis_Final/1/Final_Dataset - Copy.xlsx")

# Function to assign significance stars
get_stars <- function(p) {
  if (p < 0.001) return("***")
  else if (p < 0.01) return("**")
  else if (p < 0.05) return("*")
  else return("")
}

# ------------------------------
# 1. Within-State Correlations
# ------------------------------
within_state_corr <- df %>%
  group_by(State) %>%
  summarise(
    correlation = cor(Per_Capita_Income, Nightlights_Radiance, method = "pearson", use = "complete.obs"),
    p_value = cor.test(Per_Capita_Income, Nightlights_Radiance, method = "pearson")$p.value,
    .groups = "drop"
  ) %>%
  mutate(Significance = sapply(p_value, get_stars)) %>%
  select(State, correlation, Significance)

# ------------------------------
# 2. Pooled Correlation (all states together)
# ------------------------------
pooled_test <- cor.test(df$Per_Capita_Income, df$Nightlights_Radiance, method = "pearson")

pooled_corr <- data.frame(
  correlation = pooled_test$estimate,
  Significance = get_stars(pooled_test$p.value)
)

# ------------------------------
# 3. Export to Excel (different sheets)
# ------------------------------
wb <- createWorkbook()

# Add sheets
addWorksheet(wb, "Within-State Correlation")
addWorksheet(wb, "Pooled Correlation")

# Write data
writeData(wb, "Within-State Correlation", within_state_corr)
writeData(wb, "Pooled Correlation", pooled_corr)

# Save file
saveWorkbook(wb, "F:/documents from desktop/Thesis_Final/1/Correlation_Results.xlsx", overwrite = TRUE)

cat("Exported successfully: Correlation_Results.xlsx\n")



##################_________________________________#################################

##Load and Prepare Data for 2nd Objective
df <- read_excel("CITIES_Final_DATA_NO2.xlsx")

# Clean column names
colnames(df) <- toupper(colnames(df))
colnames(df) <- gsub(" ", "_", colnames(df))

# Convert to factors
df$CITY <- as.factor(df$CITY)
df$YEAR <- as.factor(df$YEAR)


##Regression 

# ======================================================
# 📌 Two-Stage Regression for EKC (Only for NO2 Pollutant)
# ======================================================

library(fixest)     # For feols
library(dplyr)      # For data manipulation
library(broom)      # For tidy results
library(openxlsx)   # For exporting Excel

# ------------------------------------------------------
# 🎯 First-Stage Regression
# ------------------------------------------------------
cat("\n--- Running First-Stage Regression (Instrumenting VIIRS) ---\n")

first_stage <- feols(
  VIIRS_NIGHTLIGHTS ~ DMSP_IV + RAINFALL + WIND | YEAR,
  data = df
)

cat("\n--- First-Stage Regression Summary ---\n")
print(summary(first_stage))

# Save fitted values
df <- df %>%
  mutate(
    VIIRS_hat = fitted(first_stage)
  )

# Center VIIRS_hat and create squared term
df <- df %>%
  mutate(
    VIIRS_c = VIIRS_hat - mean(VIIRS_hat, na.rm = TRUE),
    VIIRS_c_sq = VIIRS_c^2
  )

# ------------------------------------------------------
# 📈 Second-Stage EKC Regression (NO2 only)
# ------------------------------------------------------
cat("\n--- Running Second-Stage EKC Regression with Centered Variables (Dependent Variable: NO2) ---\n")

second_stage_centered <- feols(
  NO2 ~ VIIRS_c + VIIRS_c_sq + RAINFALL + WIND | YEAR,
  data = df,
  cluster = ~YEAR
)

cat("\n--- Second-Stage Regression Summary (NO2) ---\n")
print(summary(second_stage_centered))

# ------------------------------------------------------
# 📝 Format Results with Significance Stars (*, **, ***)
# ------------------------------------------------------
add_stars <- function(pval) {
  if (pval < 0.01) return("***")
  else if (pval < 0.05) return("**")
  else if (pval < 0.1) return("*")
  else return("")
}

# First-stage tidy results
first_stage_results <- broom::tidy(first_stage) %>%
  mutate(Significance = sapply(p.value, add_stars))

# Second-stage tidy results
second_stage_results <- broom::tidy(second_stage_centered) %>%
  mutate(Significance = sapply(p.value, add_stars))

# ------------------------------------------------------
# 📤 Export Results to Excel (Separate Sheets)
# ------------------------------------------------------
wb <- createWorkbook()

addWorksheet(wb, "First Stage (VIIRS)")
writeData(wb, "First Stage (VIIRS)", first_stage_results)

addWorksheet(wb, "Second Stage (NO2)")
writeData(wb, "Second Stage (NO2)", second_stage_results)

saveWorkbook(wb, "EKC_NO2_Results.xlsx", overwrite = TRUE)

cat("\n✅ Results exported successfully to 'EKC_NO2_Results.xlsx'\n")



#############_____________________###################################
## ======================================================
## 📂 Load and Prepare Data for 2nd Objective (SO2)
## ======================================================
library(readxl)

df_so2 <- read_excel("CITIES_Final_DATA_SO2.xlsx")

# Clean column names
colnames(df_so2) <- toupper(colnames(df_so2))
colnames(df_so2) <- gsub(" ", "_", colnames(df_so2))

# Convert to factors
df_so2$CITY <- as.factor(df_so2$CITY)
df_so2$YEAR <- as.factor(df_so2$YEAR)

## ======================================================
## 📌 Two-Stage Regression for EKC (Only for SO2 Pollutant)
## ======================================================

library(fixest)     # For feols
library(dplyr)      # For data manipulation
library(broom)      # For tidy results
library(openxlsx)   # For exporting Excel

# ------------------------------------------------------
# 🎯 First-Stage Regression
# ------------------------------------------------------
cat("\n--- Running First-Stage Regression (Instrumenting VIIRS) ---\n")

first_stage_so2 <- feols(
  VIIRS_NIGHTLIGHTS ~ DMSP_IV + RAINFALL + WIND | YEAR,
  data = df_so2
)

cat("\n--- First-Stage Regression Summary ---\n")
print(summary(first_stage_so2))

# Save fitted values
df_so2 <- df_so2 %>%
  mutate(
    VIIRS_hat = fitted(first_stage_so2)
  )

# Center VIIRS_hat and create squared term
df_so2 <- df_so2 %>%
  mutate(
    VIIRS_c = VIIRS_hat - mean(VIIRS_hat, na.rm = TRUE),
    VIIRS_c_sq = VIIRS_c^2
  )

# ------------------------------------------------------
# 📈 Second-Stage EKC Regression (SO2 only)
# ------------------------------------------------------
cat("\n--- Running Second-Stage EKC Regression with Centered Variables (Dependent Variable: SO2) ---\n")

second_stage_so2 <- feols(
  SO2 ~ VIIRS_c + VIIRS_c_sq + RAINFALL + WIND | YEAR,
  data = df_so2,
  cluster = ~YEAR
)

cat("\n--- Second-Stage Regression Summary (SO2) ---\n")
print(summary(second_stage_so2))

# ------------------------------------------------------
# 📝 Format Results with Significance Stars (*, **, ***)
# ------------------------------------------------------
add_stars <- function(pval) {
  if (pval < 0.01) return("***")
  else if (pval < 0.05) return("**")
  else if (pval < 0.1) return("*")
  else return("")
}

# First-stage tidy results
first_stage_results_so2 <- broom::tidy(first_stage_so2) %>%
  mutate(Significance = sapply(p.value, add_stars))

# Second-stage tidy results
second_stage_results_so2 <- broom::tidy(second_stage_so2) %>%
  mutate(Significance = sapply(p.value, add_stars))

# ------------------------------------------------------
# 📤 Export Results to Excel (Separate Sheets)
# ------------------------------------------------------
wb <- createWorkbook()

addWorksheet(wb, "First Stage (VIIRS)")
writeData(wb, "First Stage (VIIRS)", first_stage_results_so2)

addWorksheet(wb, "Second Stage (SO2)")
writeData(wb, "Second Stage (SO2)", second_stage_results_so2)

saveWorkbook(wb, "EKC_SO2_Results.xlsx", overwrite = TRUE)

cat("\n✅ Results exported successfully to 'EKC_SO2_Results.xlsx'\n")



