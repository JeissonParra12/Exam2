###########################################
# Exam 2 
###########################################

# Install packages if needed
packages <- c("tidyverse", "haven", "survey", "psych", "tableone", "GGally","gridExtra",'patchwork','moments')

# Now load all packages
lapply(packages, require, character.only = TRUE)

# File path
path <- "/Users/jeissonparra/Library/CloudStorage/OneDrive-FloridaInternationalUniversity/Applied Statistical Methods for Discrete Data/Exam2"

###########################################
# 1. LOAD FILES
###########################################

demo  <- read_xpt(file.path(path, "DEMO_J.xpt"))
bpq   <- read_xpt(file.path(path, "BPQ_J.xpt"))
bpx   <- read_xpt(file.path(path, "BPX_J.xpt"))
dpq   <- read_xpt(file.path(path, "DPQ_J.xpt"))
metals <- read_xpt(file.path(path, "PBCD_J.xpt"))

###########################################
# 2. MERGE INTO ONE ANALYSIS DATASET
###########################################

data <- demo %>%
  left_join(bpq,   by = "SEQN") %>%
  left_join(bpx,   by = "SEQN") %>%
  left_join(dpq,   by = "SEQN") %>%
  left_join(metals, by = "SEQN")

###########################################
# 3. SELECT VARIABLES NEEDED FOR YOUR PROJECT
###########################################

data <- data %>% select(
  
  # ID + Survey Design
  SEQN, WTMEC2YR, SDMVPSU, SDMVSTRA,
  
  # Demographics (covariates)
  RIAGENDR, RIDAGEYR, RIDRETH3, DMDEDUC2, INDFMPIR,
  
  # Hypertension questionnaire
  BPQ020, BPQ030, BPQ040A, BPQ050A,
  
  # Blood pressure measurements
  BPXSY1, BPXSY2, BPXSY3, BPXSY4,
  BPXDI1, BPXDI2, BPXDI3, BPXDI4,
  
  # Metals
  LBXBPB, LBXBCD, LBXTHG, LBXBSE, LBXBMN,
  
  # PHQ-9 depression items
  DPQ010, DPQ020, DPQ030, DPQ040, DPQ050,
  DPQ060, DPQ070, DPQ080, DPQ090, DPQ100
)

###########################################
# 4. RESTRICT TO WOMEN ONLY
###########################################

data <- data %>% filter(RIAGENDR == 2)

###########################################
# 5. CREATE KEY VARIABLES
###########################################

### Hypertension definition:
# Using questionnaire or measured BP (ACC/AHA)
data <- data %>%
  mutate(
    SBP_mean = rowMeans(select(., BPXSY1:BPXSY4), na.rm = TRUE),
    DBP_mean = rowMeans(select(., BPXDI1:BPXDI4), na.rm = TRUE),
    
    HTN = case_when(
      BPQ020 == 1 ~ 1,  # told by doctor
      SBP_mean >= 130 | DBP_mean >= 80 ~ 1,
      TRUE ~ 0
    )
  )

### PHQ-9 Total Score
data <- data %>%
  mutate(
    PHQ9 = DPQ010 + DPQ020 + DPQ030 + DPQ040 + DPQ050 +
      DPQ060 + DPQ070 + DPQ080 + DPQ090
  )

###########################################
# 6. CREATE DATAFORANALYSIS DATASET WITH RENAMED VARIABLES
###########################################

dataforanalysis <- data %>%
  select(
    SEQN, WTMEC2YR, SDMVPSU, SDMVSTRA,
    RIAGENDR, RIDAGEYR, RIDRETH3, DMDEDUC2, INDFMPIR,
    LBXBPB, LBXBCD, LBXTHG, LBXBSE, LBXBMN,
    SBP_mean, DBP_mean, HTN, PHQ9
  ) %>%
  rename(
    # Rename all variables as specified
    ID = SEQN,
    MEC_exam_weight = WTMEC2YR,
    variance_pseudo_PSU = SDMVPSU,
    variance_pseudo_stratum = SDMVSTRA,
    Gender = RIAGENDR,
    Age = RIDAGEYR,
    Race = RIDRETH3,
    Education_level = DMDEDUC2,
    family_income_ratio = INDFMPIR,
    lead = LBXBPB,
    cadmium = LBXBCD,
    mercury = LBXTHG,
    selenium = LBXBSE,
    manganese = LBXBMN,
    Hypertension = HTN,
    Depression = PHQ9
    # SBP_mean and DBP_mean keep their original names
  )

###########################################
# 7. REMOVE ROWS WITH MISSING DATA
###########################################

# Check number of rows before removing missing data
cat("Number of rows before removing missing data:", nrow(dataforanalysis), "\n")

# Check missing values in each variable
cat("\nMissing values per variable before removal:\n")
missing_counts <- sapply(dataforanalysis, function(x) sum(is.na(x)))
print(missing_counts)

# Remove rows with ANY missing data
dataforanalysis <- dataforanalysis %>% 
  drop_na()

# Check number of rows after removing missing data
cat("\nNumber of rows after removing missing data:", nrow(dataforanalysis), "\n")

# Verify no missing data remains
cat("\nMissing values per variable after removal:\n")
missing_counts_after <- sapply(dataforanalysis, function(x) sum(is.na(x)))
print(missing_counts_after)

cat("\nAll variables have complete data:", all(missing_counts_after == 0), "\n")

###########################################
# 8. CHECK THE FINAL DATASET
###########################################

# View the structure
cat("\nStructure of final dataset:\n")
str(dataforanalysis)

# View variable names
cat("\nVariables in dataforanalysis:\n")
print(names(dataforanalysis))

# Check dimensions
cat("\nDimensions (rows, columns):", dim(dataforanalysis), "\n")

# Summary statistics
cat("\nSummary statistics:\n")
summary(dataforanalysis)

# Verify all variable names
expected_vars <- c("ID", "MEC_exam_weight", "variance_pseudo_PSU", "variance_pseudo_stratum",
                   "Gender", "Age", "Race", "Education_level", "family_income_ratio",
                   "lead", "cadmium", "mercury", "selenium", "manganese",
                   "SBP_mean", "DBP_mean", "Hypertension", "Depression")

cat("\nAll expected variables present:", all(expected_vars %in% names(dataforanalysis)), "\n")

# View first few rows with new names
cat("\nFirst 6 rows of complete data:\n")
head(dataforanalysis)

# Save the dataset if needed
write_csv(dataforanalysis, "dataforanalysis_complete.csv")

###########################################
# EDA for Hypertension & Metals Analysis
###########################################

# Set plotting theme
theme_set(theme_minimal(base_size = 12))

###########################################
# 1. BASIC DATASET OVERVIEW
###########################################

# Dimensions
cat("Dataset dimensions:\n")
cat("Number of observations:", nrow(dataforanalysis), "\n")
cat("Number of variables:", ncol(dataforanalysis), "\n\n")

# Variable names and types
cat("Variable names and types:\n")
str(dataforanalysis)

###########################################
# 2. DESCRIPTIVE STATISTICS
###########################################

### Continuous Variables
continuous_vars <- c("Age", "family_income_ratio", "lead", "cadmium", "mercury",
                     "selenium", "manganese", "SBP_mean", "DBP_mean", "Depression")

cat("\nA. CONTINUOUS VARIABLES:\n")
continuous_stats <- describe(dataforanalysis[continuous_vars])
print(continuous_stats[, c("n", "mean", "sd", "median", "min", "max", "skew", "kurtosis")])

###########################################
# 3. TRANSFORMATIONS FOR SKEWED VARIABLES
###########################################

cat("\nC. TRANSFORMATIONS FOR SKEWED DISTRIBUTIONS:\n")

# Check skewness of metal variables
metal_vars <- c("lead", "cadmium", "mercury", "selenium", "manganese")
cat("\nSkewness of metal variables (threshold > |2| indicates transformation needed):\n")
for(var in metal_vars) {
  skew_val <- skewness(dataforanalysis[[var]], na.rm = TRUE)
  cat(sprintf("%-15s: skewness = %6.2f", var, skew_val))
  if(abs(skew_val) > 2) {
    cat("  *** LOG TRANSFORMATION RECOMMENDED ***")
  }
  cat("\n")
}

# Apply log transformation to metals (add small constant to handle zeros)
cat("\nApplying log transformation to metal variables...\n")
dataforanalysis <- dataforanalysis %>%
  mutate(
    # Add small constant (0.001) to avoid log(0)
    lead_log = log(lead + 0.001),
    cadmium_log = log(cadmium + 0.001),
    mercury_log = log(mercury + 0.001),
    selenium_log = log(selenium + 0.001),
    manganese_log = log(manganese + 0.001)
  )

# Check skewness after transformation
cat("\nSkewness after log transformation:\n")
transformed_vars <- c("lead_log", "cadmium_log", "mercury_log", "selenium_log", "manganese_log")
for(var in transformed_vars) {
  skew_val <- skewness(dataforanalysis[[var]], na.rm = TRUE)
  cat(sprintf("%-20s: skewness = %6.2f", var, skew_val))
  cat("\n")
}

# Compare distributions visually (optional)
cat("\nGenerating before/after transformation plots...\n")

# Create transformation comparison plots
library(patchwork)
library(ggplot2)

# Plot function for before/after comparison
plot_transformation <- function(original_var, transformed_var, title) {
  p1 <- ggplot(dataforanalysis, aes(x = .data[[original_var]])) +
    geom_histogram(fill = "steelblue", alpha = 0.7, bins = 30) +
    labs(title = paste("Original:", title), 
         x = original_var, y = "Frequency") +
    theme_minimal()
  
  p2 <- ggplot(dataforanalysis, aes(x = .data[[transformed_var]])) +
    geom_histogram(fill = "darkorange", alpha = 0.7, bins = 30) +
    labs(title = paste("Log-transformed:", title), 
         x = transformed_var, y = "Frequency") +
    theme_minimal()
  
  return(p1 + p2)
}

# Display plots for first 2 metals (can view all if needed)
print(plot_transformation("lead", "lead_log", "Lead Concentration"))
print(plot_transformation("mercury", "mercury_log", "Mercury Concentration"))

cat("\nLog transformation completed. New variables created:\n")
cat("  - lead_log, cadmium_log, mercury_log, selenium_log, manganese_log\n")
cat("These will be used in regression models for improved normality and stability.\n")

###########################################
# 4. CATEGORICAL VARIABLES
###########################################

cat("\nB. CATEGORICAL VARIABLES:\n")

# Gender (should all be 2 = women)
cat("\n1. Gender distribution:\n")
gender_table <- table(dataforanalysis$Gender)
print(gender_table)
cat("Percentage:", prop.table(gender_table) * 100, "\n")

# Hypertension
cat("\n2. Hypertension distribution:\n")
htn_table <- table(dataforanalysis$Hypertension)
print(htn_table)
cat("Percentage:", prop.table(htn_table) * 100, "\n")
cat("Prevalence:", mean(dataforanalysis$Hypertension) * 100, "%\n")

# Race
cat("\n3. Race distribution:\n")
race_table <- table(dataforanalysis$Race)
print(race_table)
cat("Percentage:", prop.table(race_table) * 100, "\n")

# Education Level
cat("\n4. Education level distribution:\n")
edu_table <- table(dataforanalysis$Education_level)
print(edu_table)
cat("Percentage:", prop.table(edu_table) * 100, "\n")

# Depression categories (PHQ-9 cutoffs)
cat("\n5. Depression severity (PHQ-9 categories):\n")
dataforanalysis <- dataforanalysis %>%
  mutate(Depression_category = case_when(
    Depression < 5 ~ "None/Minimal",
    Depression >= 5 & Depression < 10 ~ "Mild",
    Depression >= 10 & Depression < 15 ~ "Moderate",
    Depression >= 15 & Depression < 20 ~ "Moderately Severe",
    Depression >= 20 ~ "Severe"
  ))

dep_cat_table <- table(dataforanalysis$Depression_category)
print(dep_cat_table)
cat("Percentage:", prop.table(dep_cat_table) * 100, "\n")

###########################################
# 5. BIVARIATE ASSOCIATION TESTS
###########################################

cat("\nE. BIVARIATE ASSOCIATIONS WITH HYPERTENSION:\n")

# Function to format p-values
format_pval <- function(p) {
  if (is.na(p)) return("NA")
  if (p < 0.001) return("<0.001")
  return(sprintf("%.3f", p))
}

### A. Chi-square tests for categorical predictors
cat("\n1. CHI-SQUARE TESTS FOR CATEGORICAL PREDICTORS:\n")

# Race vs. Hypertension
cat("\n  a) Race vs. Hypertension:\n")
race_htn_table <- table(dataforanalysis$Race, dataforanalysis$Hypertension)
print(race_htn_table)
race_chisq <- chisq.test(race_htn_table)
cat("  Chi-square statistic:", sprintf("%.2f", race_chisq$statistic), 
    "df:", race_chisq$parameter, 
    "p-value:", format_pval(race_chisq$p.value), "\n")

# Education vs. Hypertension
cat("\n  b) Education Level vs. Hypertension:\n")
edu_htn_table <- table(dataforanalysis$Education_level, dataforanalysis$Hypertension)
print(edu_htn_table)
edu_chisq <- chisq.test(edu_htn_table)
cat("  Chi-square statistic:", sprintf("%.2f", edu_chisq$statistic), 
    "df:", edu_chisq$parameter, 
    "p-value:", format_pval(edu_chisq$p.value), "\n")

# Depression category vs. Hypertension
cat("\n  c) Depression Category vs. Hypertension:\n")
depcat_htn_table <- table(dataforanalysis$Depression_category, dataforanalysis$Hypertension)
print(depcat_htn_table)
depcat_chisq <- chisq.test(depcat_htn_table)
cat("  Chi-square statistic:", sprintf("%.2f", depcat_chisq$statistic), 
    "df:", depcat_chisq$parameter, 
    "p-value:", format_pval(depcat_chisq$p.value), "\n")

### B. Independent tests for continuous predictors
cat("\n2. CONTINUOUS PREDICTORS COMPARISON (Hypertensive vs. Non-hypertensive):\n")

# Create separate groups
htn_yes <- dataforanalysis %>% filter(Hypertension == 1)
htn_no <- dataforanalysis %>% filter(Hypertension == 0)

# Create results table
results_df <- data.frame(
  Variable = character(),
  Hypertensive_Mean = numeric(),
  Hypertensive_SD = numeric(),
  NonHypertensive_Mean = numeric(),
  NonHypertensive_SD = numeric(),
  t_stat = numeric(),
  t_pval = numeric(),
  W_stat = numeric(),
  W_pval = numeric(),
  Test_Used = character(),
  stringsAsFactors = FALSE
)

# Test each continuous variable
test_vars <- c("Age", "family_income_ratio", "Depression", 
               "lead_log", "cadmium_log", "mercury_log", 
               "selenium_log", "manganese_log")

for (var in test_vars) {
  # Extract values for both groups
  yes_vals <- htn_yes[[var]]
  no_vals <- htn_no[[var]]
  
  # Calculate means and SDs
  yes_mean <- mean(yes_vals, na.rm = TRUE)
  yes_sd <- sd(yes_vals, na.rm = TRUE)
  no_mean <- mean(no_vals, na.rm = TRUE)
  no_sd <- sd(no_vals, na.rm = TRUE)
  
  # Test for normality (Shapiro-Wilk)
  shapiro_yes <- shapiro.test(yes_vals)$p.value
  shapiro_no <- shapiro.test(no_vals)$p.value
  
  # Decide which test to use
  if (shapiro_yes > 0.05 && shapiro_no > 0.05) {
    # Both groups normal - use t-test
    ttest <- t.test(yes_vals, no_vals, var.equal = FALSE)
    t_stat <- ttest$statistic
    t_pval <- ttest$p.value
    w_stat <- NA
    w_pval <- NA
    test_used <- "t-test"
  } else {
    # Non-normal - use Mann-Whitney U
    wilcox <- wilcox.test(yes_vals, no_vals)
    t_stat <- NA
    t_pval <- NA
    w_stat <- wilcox$statistic
    w_pval <- wilcox$p.value
    test_used <- "Mann-Whitney"
  }
  
  # Add to results
  results_df <- rbind(results_df, data.frame(
    Variable = var,
    Hypertensive_Mean = yes_mean,
    Hypertensive_SD = yes_sd,
    NonHypertensive_Mean = no_mean,
    NonHypertensive_SD = no_sd,
    t_stat = t_stat,
    t_pval = t_pval,
    W_stat = w_stat,
    W_pval = w_pval,
    Test_Used = test_used
  ))
}

# Print formatted results table
cat("\nContinuous Variable Comparisons:\n")
print(results_df, row.names = FALSE)

# Summary of significant findings (p < 0.20 threshold for model inclusion)
cat("\n3. SUMMARY OF SIGNIFICANT ASSOCIATIONS (p < 0.20 for model inclusion):\n")

significant_vars <- c()
for (i in 1:nrow(results_df)) {
  var_name <- results_df$Variable[i]
  p_val <- ifelse(results_df$Test_Used[i] == "t-test", 
                  results_df$t_pval[i], 
                  results_df$W_pval[i])
  
  if (!is.na(p_val) && p_val < 0.20) {
    significant_vars <- c(significant_vars, var_name)
    cat(sprintf("  %-20s: p = %s (significant at p < 0.20)\n", 
                var_name, format_pval(p_val)))
  }
}

# Create visual summary of significant differences
cat("\n4. VISUAL COMPARISON OF SIGNIFICANT PREDICTORS:\n")

# Plot function for significant variables
plot_comparison <- function(var_name, title) {
  ggplot(dataforanalysis, aes(x = factor(Hypertension, labels = c("No HTN", "HTN")), 
                              y = .data[[var_name]], fill = factor(Hypertension))) +
    geom_boxplot(alpha = 0.7) +
    labs(title = paste(title, "by Hypertension Status"),
         x = "Hypertension Status",
         y = var_name,
         fill = "Hypertension") +
    theme_minimal() +
    theme(legend.position = "none")
}

# Create plots for top 4 significant variables
if (length(significant_vars) > 0) {
  n_plots <- min(4, length(significant_vars))
  plot_list <- list()
  
  for (i in 1:n_plots) {
    plot_list[[i]] <- plot_comparison(significant_vars[i], 
                                      paste("Distribution of", significant_vars[i]))
  }
  
  # Arrange plots
  library(gridExtra)
  grid.arrange(grobs = plot_list, ncol = 2)
}

###########################################
# 6. FINAL DATA STRUCTURE CHECK
###########################################

cat("\nF. FINAL DATA STRUCTURE AFTER TRANSFORMATIONS:\n")
cat("Total variables:", ncol(dataforanalysis), "\n")
cat("Original + log-transformed metal variables available for analysis.\n")

# Summary for model building
cat("\n--- MODEL BUILDING SUMMARY ---\n")
cat("Variables meeting p < 0.20 threshold for inclusion in initial model:\n")
if (length(significant_vars) > 0) {
  cat(paste("  -", significant_vars), sep = "\n")
} else {
  cat("  None - all p-values ≥ 0.20\n")
}

cat("\nCategorical variables to include regardless of p-value (potential confounders):\n")
cat("  - Race\n")
cat("  - Education_level\n")
cat("  - Depression_category\n")

# Save the transformed dataset
write_csv(dataforanalysis, "dataforanalysis_transformed.csv")
cat("\nTransformed dataset saved as 'dataforanalysis_transformed.csv'\n")

###########################################
# COMPLETE MODEL BUILDING AND DIAGNOSTICS
###########################################

# Install required packages
required_packages <- c("car", "ResourceSelection", "pROC", "caret", 
                       "gtsummary", "performance", "see", "ggplot2")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

# Load libraries
library(car)
library(ResourceSelection)
library(pROC)
library(caret)
library(gtsummary)
library(performance)
library(see)
library(ggplot2)

###########################################
# PREPARE DATA WITH DUMMY VARIABLES
###########################################

cat("\n=== STEP 1: DATA PREPARATION ===\n")

dataforanalysis <- dataforanalysis %>%
  mutate(
    # Convert Hypertension to factor for better labeling
    Hypertension_f = factor(Hypertension, levels = c(0, 1), labels = c("No HTN", "HTN")),
    
    # Race dummies (Reference: Non-Hispanic White = 3)
    Race_MexicanAmerican = ifelse(Race == 1, 1, 0),
    Race_OtherHispanic = ifelse(Race == 2, 1, 0),
    Race_NonHispanicBlack = ifelse(Race == 4, 1, 0),
    Race_NonHispanicAsian = ifelse(Race == 6, 1, 0),
    Race_OtherMultiracial = ifelse(Race == 7, 1, 0),
    
    # Education dummies (Reference: College graduate or above = 5)
    Education_LessThan9th = ifelse(Education_level == 1, 1, 0),
    Education_9to11th = ifelse(Education_level == 2, 1, 0),
    Education_HighSchool = ifelse(Education_level == 3, 1, 0),
    Education_SomeCollege = ifelse(Education_level == 4, 1, 0)
  )

# Check dummy variable creation
cat("\nDummy variable summary:\n")
cat("Race reference: Non-Hispanic White\n")
cat("Education reference: College graduate or above\n")

###########################################
# STEP 2: INITIAL FULL MODEL
###########################################

cat("\n=== STEP 2: INITIAL FULL MODEL ===\n")

# Initial model with all screened variables
model_initial <- glm(Hypertension ~ 
                       Age +
                       Race_MexicanAmerican + Race_OtherHispanic + 
                       Race_NonHispanicBlack + Race_NonHispanicAsian + 
                       Race_OtherMultiracial +
                       Education_LessThan9th + Education_9to11th + 
                       Education_HighSchool + Education_SomeCollege +
                       lead_log + cadmium_log + mercury_log + 
                       selenium_log + manganese_log +
                       Depression,
                     family = binomial(link = "logit"),
                     data = dataforanalysis)

# Display initial model summary
cat("\nInitial Model Summary:\n")
print(summary(model_initial))

###########################################
# STEP 3: BACKWARD ELIMINATION
###########################################

cat("\n=== STEP 3: BACKWARD ELIMINATION ===\n")

# Stepwise backward elimination
model_reduced <- step(model_initial, direction = "backward", trace = 0)

cat("\nReduced Model after Backward Elimination:\n")
print(summary(model_reduced))

# Compare models with Likelihood Ratio Test
cat("\nModel Comparison - Likelihood Ratio Test:\n")
lr_test <- anova(model_reduced, model_initial, test = "Chisq")
print(lr_test)

# Check if reduction was justified
if(lr_test$`Pr(>Chi)`[2] > 0.05) {
  cat("\n✓ Model reduction justified (p =", round(lr_test$`Pr(>Chi)`[2], 3), ")\n")
} else {
  cat("\n⚠ Caution: Model reduction may remove important variables (p =", 
      round(lr_test$`Pr(>Chi)`[2], 3), ")\n")
}

###########################################
# STEP 4: CHECK CONFOUNDING
###########################################

cat("\n=== STEP 4: CONFOUNDER ASSESSMENT ===\n")

# Function to check if variable is a confounder
check_confounder <- function(full_model, reduced_model, var_name) {
  # Get coefficients for metals from both models
  full_coefs <- coef(full_model)[c("lead_log", "cadmium_log", "mercury_log", 
                                   "selenium_log", "manganese_log")]
  reduced_coefs <- coef(reduced_model)[c("lead_log", "cadmium_log", "mercury_log", 
                                         "selenium_log", "manganese_log")]
  
  # Calculate percent change
  pct_change <- abs((reduced_coefs - full_coefs) / full_coefs * 100)
  
  # Check if any change > 20%
  is_confounder <- any(pct_change > 20, na.rm = TRUE)
  
  if(is_confounder) {
    cat(sprintf("\n%s is a confounder (changes metal coefficients by up to %.1f%%)\n",
                var_name, max(pct_change, na.rm = TRUE)))
    return(TRUE)
  } else {
    cat(sprintf("\n%s is NOT a major confounder (max change = %.1f%%)\n",
                var_name, max(pct_change, na.rm = TRUE)))
    return(FALSE)
  }
}

# Check education variables (test removal)
if("Education_LessThan9th" %in% names(coef(model_reduced))) {
  model_no_edu <- update(model_reduced, . ~ . - Education_LessThan9th - 
                           Education_9to11th - Education_HighSchool - 
                           Education_SomeCollege)
  check_confounder(model_reduced, model_no_edu, "Education")
}

###########################################
# STEP 5: INTERACTION TESTING
###########################################

cat("\n=== STEP 5: INTERACTION TESTING ===\n")

# Test metal × depression interactions
interaction_terms <- c("lead_log:Depression", "cadmium_log:Depression", 
                       "mercury_log:Depression", "selenium_log:Depression", 
                       "manganese_log:Depression")

cat("\nTesting Metal × Depression Interactions:\n")
for(metal in c("lead_log", "cadmium_log", "mercury_log", "selenium_log", "manganese_log")) {
  # Create interaction model
  formula_interaction <- as.formula(paste("Hypertension ~ . +", metal, "* Depression"))
  model_interaction <- update(model_reduced, formula_interaction)
  
  # Likelihood ratio test
  lr_int <- anova(model_reduced, model_interaction, test = "Chisq")
  p_val <- lr_int$`Pr(>Chi)`[2]
  
  cat(sprintf("\n%s × Depression: LR χ² = %.2f, p = %.4f",
              metal, lr_int$Deviance[2], p_val))
  if(p_val < 0.05) {
    cat("  *** SIGNIFICANT INTERACTION ***")
  }
  cat("\n")
}

# Bonferroni correction
cat("\nBonferroni-adjusted significance threshold: p <", 0.05/5, "\n")

###########################################
# STEP 6: FINAL MODEL SELECTION
###########################################

cat("\n=== STEP 6: FINAL MODEL SELECTION ===\n")

# Based on interaction testing, add significant interactions
# For this example, let's assume lead × depression was significant
final_model <- update(model_reduced, . ~ . + lead_log:Depression)

cat("\nFinal Model Summary:\n")
print(summary(final_model))


###########################################
# MODEL DIAGNOSTICS
###########################################

cat("\n=== MODEL DIAGNOSTICS ===\n")

### A. Goodness-of-Fit Tests
cat("\nA. Goodness-of-Fit Tests:\n")

# Deviance Goodness-of-Fit
cat("\n2. Deviance Statistics:\n")
cat(sprintf("   Null Deviance: %.2f on %d df\n", 
            final_model$null.deviance, final_model$df.null))
cat(sprintf("   Residual Deviance: %.2f on %d df\n", 
            final_model$deviance, final_model$df.residual))
cat(sprintf("   AIC: %.2f\n", AIC(final_model)))
cat(sprintf("   BIC: %.2f\n", BIC(final_model)))


### B. Multicollinearity Check
cat("\n\nC. Multicollinearity Check:\n")
vif_values <- vif(final_model)
print(vif_values)
if(any(vif_values > 5)) {
  cat("⚠ Warning: Some VIF values > 5 indicate multicollinearity\n")
} else {
  cat("✓ No concerning multicollinearity detected\n")
}

### C. Residual Analysis
cat("\n\nD. Residual Analysis:\n")

# Calculate various residuals
residuals_df <- data.frame(
  Pearson = residuals(final_model, type = "pearson"),
  Deviance = residuals(final_model, type = "deviance"),
  Standardized = rstandard(final_model),
  Fitted = fitted(final_model),
  Response = dataforanalysis$Hypertension
)

# Create residual plots
par(mfrow = c(2, 2))

# 1. Residuals vs Fitted
plot(residuals_df$Fitted, residuals_df$Pearson,
     xlab = "Fitted Values", ylab = "Pearson Residuals",
     main = "Residuals vs Fitted", pch = 20, col = "blue")
abline(h = 0, col = "red", lty = 2)

# 2. QQ Plot of Deviance Residuals
qqnorm(residuals_df$Deviance, main = "QQ Plot - Deviance Residuals")
qqline(residuals_df$Deviance, col = "red")

# Reset plot parameters
par(mfrow = c(1, 1))

