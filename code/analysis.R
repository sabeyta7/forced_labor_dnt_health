##========================================##
##      PEMS India Baseline Analysis      ##
##========================================##

#------Reading in Libraries
library(readxl)
library(openxlsx)
library(dplyr)
library(ggplot2)
library(tidyverse)
library(tibble)
library(tableone)
library(report)
library(knitr)
library(kableExtra)
library(corrplot)
library(car)
library(qgraph)
library(tidyr)
library(htmlTable)
library(binom)
library(patchwork)
library(gridExtra)
library(stringdist)
library(stringr)
library(lme4)
library(Matrix)
library(glmmTMB)
library(broom.mixed)
library(data.table)
library(ordinal)
library(brant)
library(MASS)
library(lmerTest)
library(ggsci)
library(ggrepel)
library(ggh4x)
library(ggtext)

#------Setting up directories and loading data
current_dir <- getwd()
data_folder <- file.path(current_dir, "data")
output_folder <- file.path(current_dir, "output")
syntax_folder <- file.path(current_dir, "code")
source(file.path(syntax_folder, "functions.R"))

# Load data
df <- read.csv(file.path(data_folder, "final_baseline_india_submission.csv"))

##====================##


##=======================##
##   List Creation       ##
##=======================##

#-----Dichotomous Exploitation Variables
exploitation_vars <- c(
  "r1s_dichotomous", "r2s_dichotomous", "dc1_dichotomous",
  "ep01_dichotomous", "ep02_dichotomous",  "dd01_dichotomous",
  "pl1s_dichotomous", "v8m_dichotomous", "v3s_dichotomous", "v4s_dichotomous",
  "exploitation_dichotomous"
)

#-----Health Variables
health_vars <- c(
  "general_health", "health_limit_physical", "health_limit_regular",
  "mental_health_limit", "pain_limits_work", "felt_calm", "felt_energetic",
  "felt_depressed", "health_limit_social", "hospital_stays"
)

#-----The Exploitation Variables Specifically for Job Profiles (Just removoing overall exploitation)
exploitation_vars_for_profiles <- c(
  "r1s_dichotomous", "r2s_dichotomous", "dc1_dichotomous",
  "ep01_dichotomous", "ep02_dichotomous", "dd01_dichotomous",
  "pl1s_dichotomous", "v8m_dichotomous", "v3s_dichotomous", "v4s_dichotomous"
)

#-----Mapping for exploitation variables to descriptive names
exploitation_mapping <- c(
  "r1s_dichotomous" = "Coercive Recruitment (R1S)",
  "r2s_dichotomous" = "Deceptive Recruitment (R2S)",
  "dc1_dichotomous" = "Deception and Coercion (DC1)",
  "ep01_dichotomous" = "Issue of Wages (EP01)",
  "ep02_dichotomous" = "Fees and Control (EP02)",
  "dd01_dichotomous" = "Debt Bondage (DD01)",
  "pl1s_dichotomous" = "Lack of Control Over Work and Life (PL1S)",
  "v8m_dichotomous" = "Psychological Violence and Threats (V8M)",
  "v3s_dichotomous" = "Physical Violence (V3S)",
  "v4s_dichotomous" = "Sexual Violence (V4S)",
  "exploitation_dichotomous" = "Any Exploitation",
  "exploitation" = "Any Exploitation"
)

#-------Other Control Variables
predictors <- c(
 "Gender_Female_num", 
 "MaritalStatus_Never.Married_num",
 "BPL_Yes_num",
 "BPL_I.do.not.know_num",
 "Education",
 "has_caste_cert",
 "access_distance",
 "access_transport",
 "gram_sabha",
 "ayushman",
 "age_18_25",
  "age_26_40",
  "mgnrega",
  "household_size"
)

#-------Adding exploitation to health predictors
health_predictors <- c(
 "Gender_Female_num", 
 "MaritalStatus_Never.Married_num",
 "BPL_Yes_num",
 "BPL_I.do.not.know_num",
 "Education",
 "age_18_25",
  "age_26_40",
  "household_size"
)

#-------All Variables for Descriptive Analysis
all_variables <- c(
    "X2.14.1.Do.they.migrate.for.work.", "gram_sabha", "ayushman", "Gender_Female", 
    "MaritalStatus_Never.Married", "BPL_Yes", "Education", "X2.4.Age",
    "health_limit_physical", "health_limit_social", "pain_limits_work", 
    "felt_calm", "felt_energetic", "X2.10.Do.they.have.a.caste.certificate.",
    "Disability_Yes", "LivelihoodSkillDevelopment_Yes", "general_health",
    "health_limit_regular", "mental_health_limit", "felt_depressed",
    "access_distance", "access_transport"
)

#------Health Variables Mapping
health_names <- c(
  "Q_3.1." = "general_health",
  "Q_3.2." = "health_limit_physical",
  "Q_3.3." = "health_limit_regular",
  "Q_3.4." = "mental_health_limit",
  "Q_3.5." = "pain_limits_work",
  "Q_3.6." = "felt_calm",
  "Q_3.7." = "felt_energetic",
  "Q_3.8." = "felt_depressed",
  "Q_3.9." = "health_limit_social",
  "Q_3.10._2" = "access_distance",
  "Q_3.10._3" = "access_transport",
  "Q_3.10._4" = "access_alone",
  "Q_3.10._5" = "access_none",
  "Q_3.11." = "hospital_stays",
  "Q_3.12." = "healthcare_cost"
)

#------Health Mapping
health_mapping <- c(
  "general_health" = "General Health Rating",
  "health_limit_physical" = "Health Limits Typical Daily Activity",
  "health_limit_regular" = "Activity Limited by Physical Health",
  "mental_health_limit" = "Activity Limited by Mental Health",
  "pain_limits_work" = "Pain Limits Work",
  "felt_calm" = "Felt Calm",
  "felt_energetic" = "Felt Energetic",
  "felt_depressed" = "Felt Depressed",
  "health_limit_social" = "Health Limits Social Activity",
  "hospital_stays" = "Hospital Stays"
)

##=======================##
##   Data Preprocessing  ##
##=======================##

# Tableing all health variables
for (var in health_vars) {
  print(paste("Variable:", var))
  print(table(df[[var]], useNA = "ifany"))
}

#--Looking at the missing rate for each before filling in missing values
missing_rates <- sapply(df[exploitation_vars], function(x) mean(is.na(x)) * 100)
missing_counts <- sapply(df[exploitation_vars], function(x) sum(is.na(x)))
print("Missing rates for exploitation variables (%):")
print(missing_rates)
print("Missing counts for exploitation variables:")
print(missing_counts)

# Making a table of missing rates and counts
missing_table <- data.frame(
  Variable = names(missing_rates),
  Missing_Rate_Percent = round(missing_rates, 2),
  Missing_Count = missing_counts
)

# Replacing variable names with descriptive names
missing_table$Variable <- sapply(missing_table$Variable, function(x) {
  if(x %in% names(exploitation_mapping)) {
    return(exploitation_mapping[[x]])
  } else {
    return(x)
  }
})


#------Analyzing Missing Data Patterns------#
result <- analyze_missing_exploitation(df, exploitation_vars)

# Print summary statistics
print(paste("Total rows analyzed:", result$summary$total_rows))
print(paste("Rows dropped (all missing):", result$summary$rows_dropped))
print(paste("Rows with filled values:", result$summary$rows_with_fills))
print(paste("Dichotomous values filled:", result$summary$total_fills_dichotomous))
print(paste("Percent of rows dropped:", result$summary$percent_dropped, "%"))

#------Prepare final dataset for analysis------#
df <- result$data
names(df)[names(df) %in% names(health_names)] <- health_names[names(df)[names(df) %in% names(health_names)]]

#------Create job dummies
names(df)[names(df) == "Q_4.8.1"] <- "exploitative_job"
dummies <- as.data.frame(model.matrix(~ exploitative_job - 1, data = df))
df <- cbind(df, dummies)
names(dummies) <- gsub("exploitative_job", "exploit_type", names(dummies))
exploitation_freq <- table(df$exploitative_job)
print("Frequency of exploitation types:")
print(exploitation_freq)

#------Descriptives
desc_table <- data.frame()

# Total N
desc_table <- rbind(desc_table, data.frame(
  Category = "Total N",
  Response = "",
  Overall = as.character(nrow(df)),
  North = as.character(sum(df$Source_North == 'True')),
  South = as.character(sum(df$Source_North == 'False'))
))

# Overall
overall_male <- sum(df$Gender_Female == 'False', na.rm = TRUE)
overall_female <- sum(df$Gender_Female == 'True', na.rm = TRUE)
overall_male_p <- (overall_male / nrow(df)) * 100
overall_female_p <- (overall_female / nrow(df)) * 100

# North
north_male <- sum(df$Source_North == 'True' & df$Gender_Female == 'False', na.rm = TRUE)
north_female <- sum(df$Source_North == 'True' & df$Gender_Female == 'True', na.rm = TRUE)
north_male_p <- (north_male / sum(df$Source_North == 'True')) * 100
north_female_p <- (north_female / sum(df$Source_North == 'True')) * 100

# South
south_male <- sum(df$Source_North == 'False' & df$Gender_Female == 'False', na.rm = TRUE)
south_female <- sum(df$Source_North == 'False' & df$Gender_Female == 'True', na.rm = TRUE)
south_male_p <- (south_male / sum(df$Source_North == 'False')) * 100
south_female_p <- (south_female / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "Gender",
  Response = "Male",
  Overall = paste0(overall_male, " (", sprintf("%.1f", overall_male_p), "%)"),
  North = paste0(north_male, " (", sprintf("%.1f", north_male_p), "%)"),
  South = paste0(south_male, " (", sprintf("%.1f", south_male_p), "%)")
))

desc_table <- rbind(desc_table, data.frame(
  Category = "",
  Response = "Female",
  Overall = paste0(overall_female, " (", sprintf("%.1f", overall_female_p), "%)"),
  North = paste0(north_female, " (", sprintf("%.1f", north_female_p), "%)"),
  South = paste0(south_female, " (", sprintf("%.1f", south_female_p), "%)")
))

# Age
age_levels <- c("18-25", "26-40", "41-60") # The initial survey question ends at 60, but we have incllusion criteria of being under 55 so just manually relabeling so as to not create confsuion

for(i in 1:length(age_levels)) {
  age_level <- age_levels[i]
  
  # Overall
  overall_n <- sum(df$X2.4.Age == age_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100
  
  # North
  north_n <- sum(df$Source_North == 'True' & df$X2.4.Age == age_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100
  
  # South
  south_n <- sum(df$Source_North == 'False' & df$X2.4.Age == age_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100
  
  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "Age" else "",
    Response = age_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

# Marital Status
overall_married <- sum(df$MaritalStatus_Never.Married == 'False', na.rm = TRUE)
overall_married_p <- (overall_married / nrow(df)) * 100
north_married <- sum(df$Source_North == 'True' & df$MaritalStatus_Never.Married == 'False', na.rm = TRUE)
north_married_p <- (north_married / sum(df$Source_North == 'True')) * 100
south_married <- sum(df$Source_North == 'False' & df$MaritalStatus_Never.Married == 'False', na.rm = TRUE)
south_married_p <- (south_married / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "Marital Status",
  Response = "Married",
  Overall = paste0(overall_married, " (", sprintf("%.1f", overall_married_p), "%)"),
  North = paste0(north_married, " (", sprintf("%.1f", north_married_p), "%)"),
  South = paste0(south_married, " (", sprintf("%.1f", south_married_p), "%)")
))

overall_never <- sum(df$MaritalStatus_Never.Married == 'True', na.rm = TRUE)
overall_never_p <- (overall_never / nrow(df)) * 100
north_never <- sum(df$Source_North == 'True' & df$MaritalStatus_Never.Married == 'True', na.rm = TRUE)
north_never_p <- (north_never / sum(df$Source_North == 'True')) * 100
south_never <- sum(df$Source_North == 'False' & df$MaritalStatus_Never.Married == 'True', na.rm = TRUE)
south_never_p <- (south_never / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "",
  Response = "Never Married",
  Overall = paste0(overall_never, " (", sprintf("%.1f", overall_never_p), "%)"),
  North = paste0(north_never, " (", sprintf("%.1f", north_never_p), "%)"),
  South = paste0(south_never, " (", sprintf("%.1f", south_never_p), "%)")
))

# Illiterate
overall_n <- sum(df$Education == 0, na.rm = TRUE)
overall_p <- (overall_n / nrow(df)) * 100
north_n <- sum(df$Source_North == 'True' & df$Education == 0, na.rm = TRUE)
north_p <- (north_n / sum(df$Source_North == 'True')) * 100
south_n <- sum(df$Source_North == 'False' & df$Education == 0, na.rm = TRUE)
south_p <- (south_n / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "Education",
  Response = "No formal - illiterate",
  Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
  North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
  South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
))

# Literate
overall_n <- sum(df$Education == 1, na.rm = TRUE)
overall_p <- (overall_n / nrow(df)) * 100
north_n <- sum(df$Source_North == 'True' & df$Education == 1, na.rm = TRUE)
north_p <- (north_n / sum(df$Source_North == 'True')) * 100
south_n <- sum(df$Source_North == 'False' & df$Education == 1, na.rm = TRUE)
south_p <- (south_n / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "",
  Response = "No formal - literate",
  Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
  North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
  South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
))

# 1st-6th standard
overall_n <- sum(df$Education %in% c(2, 3), na.rm = TRUE)
overall_p <- (overall_n / nrow(df)) * 100
north_n <- sum(df$Source_North == 'True' & df$Education %in% c(2, 3), na.rm = TRUE)
north_p <- (north_n / sum(df$Source_North == 'True')) * 100
south_n <- sum(df$Source_North == 'False' & df$Education %in% c(2, 3), na.rm = TRUE)
south_p <- (south_n / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "",
  Response = "1st-6th standard",
  Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
  North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
  South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
))

# 7th-9th standard
overall_n <- sum(df$Education == 4, na.rm = TRUE)
overall_p <- (overall_n / nrow(df)) * 100
north_n <- sum(df$Source_North == 'True' & df$Education == 4, na.rm = TRUE)
north_p <- (north_n / sum(df$Source_North == 'True')) * 100
south_n <- sum(df$Source_North == 'False' & df$Education == 4, na.rm = TRUE)
south_p <- (south_n / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "",
  Response = "7th-9th standard",
  Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
  North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
  South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
))

# 10th-12th standard
overall_n <- sum(df$Education == 5, na.rm = TRUE)
overall_p <- (overall_n / nrow(df)) * 100
north_n <- sum(df$Source_North == 'True' & df$Education == 5, na.rm = TRUE)
north_p <- (north_n / sum(df$Source_North == 'True')) * 100
south_n <- sum(df$Source_North == 'False' & df$Education == 5, na.rm = TRUE)
south_p <- (south_n / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "",
  Response = "10th-12th standard",
  Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
  North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
  South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
))

# Higher education
overall_n <- sum(df$Education %in% c(6, 7, 8), na.rm = TRUE)
overall_p <- (overall_n / nrow(df)) * 100
north_n <- sum(df$Source_North == 'True' & df$Education %in% c(6, 7, 8), na.rm = TRUE)
north_p <- (north_n / sum(df$Source_North == 'True')) * 100
south_n <- sum(df$Source_North == 'False' & df$Education %in% c(6, 7, 8), na.rm = TRUE)
south_p <- (south_n / sum(df$Source_North == 'False')) * 100

desc_table <- rbind(desc_table, data.frame(
  Category = "",
  Response = "Higher education",
  Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
  North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
  South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
))

# Caste Certificate
caste_levels <- unique(df$X2.10.Do.they.have.a.caste.certificate.)
caste_levels <- caste_levels[!is.na(caste_levels)]

for(i in 1:length(caste_levels)) {
  caste_level <- caste_levels[i]
  
  overall_n <- sum(df$X2.10.Do.they.have.a.caste.certificate. == caste_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100
  
  north_n <- sum(df$Source_North == 'True' & df$X2.10.Do.they.have.a.caste.certificate. == caste_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100
  
  south_n <- sum(df$Source_North == 'False' & df$X2.10.Do.they.have.a.caste.certificate. == caste_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100
  
  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "Caste Certificate" else "",
    Response = caste_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

# BPL Status
bpl_levels <- unique(df$X3.3.Is.the.household.listed.as.B.P.L..below.poverty.line.)
bpl_levels <- bpl_levels[!is.na(bpl_levels)]

for(i in 1:length(bpl_levels)) {
  bpl_level <- bpl_levels[i]
  
  overall_n <- sum(df$X3.3.Is.the.household.listed.as.B.P.L..below.poverty.line. == bpl_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100
  
  north_n <- sum(df$Source_North == 'True' & df$X3.3.Is.the.household.listed.as.B.P.L..below.poverty.line. == bpl_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100
  
  south_n <- sum(df$Source_North == 'False' & df$X3.3.Is.the.household.listed.as.B.P.L..below.poverty.line. == bpl_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100
  
  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "BPL Status" else "",
    Response = bpl_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

# Gram Sabha
gram_levels <- unique(df$gram_sabha)
gram_levels <- gram_levels[!is.na(gram_levels)]

for(i in 1:length(gram_levels)) {
  gram_level <- gram_levels[i]
  
  overall_n <- sum(df$gram_sabha == gram_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100
  
  north_n <- sum(df$Source_North == 'True' & df$gram_sabha == gram_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100
  
  south_n <- sum(df$Source_North == 'False' & df$gram_sabha == gram_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100
  
  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "Gram Sabha" else "",
    Response = gram_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

# Ayushman
ayushman_levels <- unique(df$ayushman)
ayushman_levels <- ayushman_levels[!is.na(ayushman_levels)]

for(i in 1:length(ayushman_levels)) {
  ayushman_level <- ayushman_levels[i]
  
  overall_n <- sum(df$ayushman == ayushman_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100
  
  north_n <- sum(df$Source_North == 'True' & df$ayushman == ayushman_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100
  
  south_n <- sum(df$Source_North == 'False' & df$ayushman == ayushman_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100
  
  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "Ayushman" else "",
    Response = ayushman_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

# MGNREGA
mgnrega_levels <- unique(df$mgnrega)
mgnrega_levels <- mgnrega_levels[!is.na(mgnrega_levels)]

for(i in 1:length(mgnrega_levels)) {
  mgnrega_level <- mgnrega_levels[i]
  
  overall_n <- sum(df$mgnrega == mgnrega_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100
  
  north_n <- sum(df$Source_North == 'True' & df$mgnrega == mgnrega_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100
  
  south_n <- sum(df$Source_North == 'False' & df$mgnrega == mgnrega_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100
  
  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "MGNREGA" else "",
    Response = mgnrega_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

# Household Size - Mean (SD)
overall_mean <- mean(df$household_size, na.rm = TRUE)
overall_sd <- sd(df$household_size, na.rm = TRUE)
north_mean <- mean(df$household_size[df$Source_North == 'True'], na.rm = TRUE)
north_sd <- sd(df$household_size[df$Source_North == 'True'], na.rm = TRUE)
south_mean <- mean(df$household_size[df$Source_North == 'False'], na.rm = TRUE)
south_sd <- sd(df$household_size[df$Source_North == 'False'], na.rm = TRUE)

desc_table <- rbind(desc_table, data.frame(
  Category = "Household Size",
  Response = "Mean (SD)",
  Overall = sprintf("%.2f (%.2f)", overall_mean, overall_sd),
  North = sprintf("%.2f (%.2f)", north_mean, north_sd),
  South = sprintf("%.2f (%.2f)", south_mean, south_sd)
))

# Barriers to Healthcare Access - Distance
distance_levels <- unique(df$access_distance)
distance_levels <- distance_levels[!is.na(distance_levels)]
for(i in 1:length(distance_levels)) {
  distance_level <- distance_levels[i]
  
  overall_n <- sum(df$access_distance == distance_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100
  
  north_n <- sum(df$Source_North == 'True' & df$access_distance == distance_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100
  
  south_n <- sum(df$Source_North == 'False' & df$access_distance == distance_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100
  
  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "Barrier to Healthcare Access - Distance" else "",
    Response = distance_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

# Barriers to Healthcare Access - Transport
transport_levels <- unique(df$access_transport)
transport_levels <- transport_levels[!is.na(transport_levels)]
for(i in 1:length(transport_levels)) {
  transport_level <- transport_levels[i]

  overall_n <- sum(df$access_transport == transport_level, na.rm = TRUE)
  overall_p <- (overall_n / nrow(df)) * 100

  north_n <- sum(df$Source_North == 'True' & df$access_transport == transport_level, na.rm = TRUE)
  north_p <- (north_n / sum(df$Source_North == 'True')) * 100

  south_n <- sum(df$Source_North == 'False' & df$access_transport == transport_level, na.rm = TRUE)
  south_p <- (south_n / sum(df$Source_North == 'False')) * 100

  desc_table <- rbind(desc_table, data.frame(
    Category = if(i == 1) "Barrier to Healthcare Access - Transport" else "",
    Response = transport_level,
    Overall = paste0(overall_n, " (", sprintf("%.1f", overall_p), "%)"),
    North = paste0(north_n, " (", sprintf("%.1f", north_p), "%)"),
    South = paste0(south_n, " (", sprintf("%.1f", south_p), "%)")
  ))
}

print(desc_table)
write.csv(desc_table, "india_descriptive_table.csv", row.names = FALSE)

#-----Hamlet descriptives

hamlet_desc <- df %>%
  group_by(X1.3.Hamlet) %>%
  summarise(
    count = n(),
    male_population = sum(Gender_Female == 'False', na.rm = TRUE),
    male_percent = round((male_population / count) * 100, 2),
    female_population = sum(Gender_Female == 'True', na.rm = TRUE),
    female_percent = round((female_population / count) * 100, 2),
    average_education = round(mean(Education, na.rm = TRUE), 0),
    average_hh_size = round(mean(household_size, na.rm = TRUE), 2)
  )
# Just numbering the hamlets for anaonymity
hamlet_desc$Hamlet_ID <- 1:nrow(hamlet_desc)
hamlet_desc <- hamlet_desc %>%
  dplyr::select(Hamlet_ID, everything(), -X1.3.Hamlet)

hamlet_desc$average_education <- case_when(
  hamlet_desc$average_education == 0 ~ "No formal - illiterate",
  hamlet_desc$average_education == 1 ~ "No formal - literate",
  hamlet_desc$average_education %in% c(2, 3) ~ "1st-6th standard",
  hamlet_desc$average_education == 4 ~ "7th-9th standard",
  hamlet_desc$average_education == 5 ~ "10th-12th standard",
  hamlet_desc$average_education %in% c(6, 7, 8) ~ "Higher education",
  TRUE ~ "Other"
)

hamlet_desc <- hamlet_desc %>%
  rename(
    Hamlet = Hamlet_ID,
    `Total Respondents` = count,
    `Male Population` = male_population,
    `Male Percentage` = male_percent,
    `Female Population` = female_population,
    `Female Percentage` = female_percent,
    `Average Education` = average_education,
    `Average Household Size` = average_hh_size
  )
print(hamlet_desc)

write.csv(hamlet_desc, "hamlet_descriptives.csv", row.names = FALSE)

#------Create site variable
df$X1.3.Hamlet <- as.factor(df$X1.3.Hamlet)

#------Creating predictor variables

# Migration for work
df$migrate_work <- case_when(
  df$X2.14.1.Do.they.migrate.for.work. == "" ~ NA_character_,
  df$X2.14.1.Do.they.migrate.for.work. == "Yes" ~ "1",
  df$X2.14.1.Do.they.migrate.for.work. == "No" ~ "0"
)
df$migrate_work <- as.numeric(df$migrate_work)

# Binary predictors
binary_vars <- c("Gender_Female", "MaritalStatus_Never.Married", 
               "BPL_Yes", "Disability_Yes", "LivelihoodSkillDevelopment_Yes", "BPL_I.do.not.know", "BPL_Prefer.not.to.say")
for(var in binary_vars) {
  df[[paste0(var, "_num")]] <- as.numeric(df[[var]] == "True")
}

# Age groups
df$age_num <- case_when(
  df$X2.4.Age == "18-25" ~ 1,
  df$X2.4.Age == "26-40" ~ 2,
  df$X2.4.Age == "41-60" ~ 3
)
df <- df %>%
  mutate(age_18_25 = as.numeric(X2.4.Age == "18-25"),
         age_26_40 = as.numeric(X2.4.Age == "26-40"),
         age_41_60 = as.numeric(X2.4.Age == "41-60"))

# Caste certificate
df$has_caste_cert <- as.numeric(df$X2.10.Do.they.have.a.caste.certificate. == "Yes")
head(df[,c("migrate_work", paste0(binary_vars, "_num"), "age_num", "has_caste_cert")])

# Below Poverty Line (BPL) status
df$BPL_Yes_num <- as.numeric(df$X3.3.Is.the.household.listed.as.B.P.L..below.poverty.line. == "Yes")
df$BPL_No_num <- as.numeric(df$X3.3.Is.the.household.listed.as.B.P.L..below.poverty.line. == "No")
df$BPL_I.do.not.know_num <- as.numeric(df$X3.3.Is.the.household.listed.as.B.P.L..below.poverty.line. %in% c("I do not know", "Prefer not to say"))

# North vs South site
df$Source_North_num <- ifelse(df$Source_North == "True", 1, 0)

##=======================##

##==============##
##   Plotting   ##
##==============##

#-------Common theme for plots
plot_theme <- theme_minimal() +
  theme(
    text = element_text(family = "serif"),
    legend.position = "none",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, family = "serif"),
    axis.text.y = element_text(family = "serif"),
    strip.text = element_text(family = "serif")
  )

# Binary outcomes
results_overall <- do.call(rbind, lapply(exploitation_vars, function(var) {get_overall_predictions(df, var)}))
results_overall$Outcome <- exploitation_mapping[results_overall$Outcome]
results_overall <- results_overall %>% arrange(desc(Overall_Estimate))

df_north <- df %>% filter(Source_North == "True")
results_north <- do.call(rbind, lapply(exploitation_vars, function(var) {get_overall_predictions(df_north, var)}))
results_north$Outcome <- exploitation_mapping[results_north$Outcome]
results_north <- results_north %>% rename(North_Estimate = Overall_Estimate, North_Lower_CI = Overall_Lower_CI, North_Upper_CI = Overall_Upper_CI)
results_north <- results_north %>% arrange(desc(North_Estimate))

df_south <- df %>% filter(Source_North == "False")
results_south <- do.call(rbind, lapply(exploitation_vars, function(var) {get_overall_predictions(df_south, var)}))
results_south$Outcome <- exploitation_mapping[results_south$Outcome]
results_south <- results_south %>% rename(South_Estimate = Overall_Estimate, South_Lower_CI = Overall_Lower_CI, South_Upper_CI = Overall_Upper_CI)
results_south <- results_south %>% arrange(desc(South_Estimate))

results <- results_overall %>%
  left_join(results_north %>% dplyr::select(Outcome, North_Estimate, North_Lower_CI, North_Upper_CI), by = "Outcome") %>%
  left_join(results_south %>% dplyr::select(Outcome, South_Estimate, South_Lower_CI, South_Upper_CI), by = "Outcome") %>%
  arrange(desc(Overall_Estimate))

results_table <- results %>%
  dplyr::select(Outcome,
         Overall_Estimate, Overall_Lower_CI, Overall_Upper_CI,
         North_Estimate, North_Lower_CI, North_Upper_CI,
         South_Estimate, South_Lower_CI, South_Upper_CI) %>%
  mutate(
    Overall = paste0(sprintf("%.2f", Overall_Estimate * 100), "% (",
                     sprintf("%.2f", Overall_Lower_CI * 100), "% - ",
                     sprintf("%.2f", Overall_Upper_CI * 100), "%)"),
    North = paste0(sprintf("%.2f", North_Estimate * 100), "% (",
                   sprintf("%.2f", North_Lower_CI * 100), "% - ",
                   sprintf("%.2f", North_Upper_CI * 100), "%)"),
    South = paste0(sprintf("%.2f", South_Estimate * 100), "% (",
                   sprintf("%.2f", South_Lower_CI * 100), "% - ",
                   sprintf("%.2f", South_Upper_CI * 100), "%)")
  ) %>%
  dplyr::select(Outcome, Overall, North, South)
write.csv(results_table, file.path(current_dir, "predicted_probabilities_table_by_site.csv"), row.names = FALSE)

# Health outcomes
health_results_list <- list()
for (var in health_vars) {
  formula_str <- paste0(var, " ~ (1|X1.3.Hamlet)")
  model <- lmer(as.formula(formula_str),
          data = df,
          control = lmerControl(optimizer = "bobyqa",
          optCtrl = list(maxfun = 2e5)))
  intercept <- fixef(model)[1]
  ci <- confint(model, parm = "(Intercept)", level = 0.95, method = "Wald")
  lower_ci <- ci[1]
  upper_ci <- ci[2]
  n_obs <- sum(!is.na(df[[var]]))
  n_hamlets <- length(unique(df$X1.3.Hamlet))
  health_results_list[[var]] <- data.frame(
    Outcome = var,
    Overall_Estimate = intercept,
    Overall_Lower_CI = lower_ci,
    Overall_Upper_CI = upper_ci,
    Overall_N = n_obs,
    Overall_Hamlets = n_hamlets,
    Residual_SD = sd(resid(model))
  )
}
health_results <- do.call(rbind, health_results_list)
health_results$Outcome <- health_mapping[health_results$Outcome]
health_results <- health_results %>% arrange(desc(Overall_Estimate))
health_results_table <- health_results %>% dplyr::select(Outcome, Overall_Estimate, Overall_Lower_CI, Overall_Upper_CI) %>%
  mutate(Overall = paste0(sprintf("%.2f", Overall_Estimate), " (",
                     sprintf("%.2f", Overall_Lower_CI), " - ",
                     sprintf("%.2f", Overall_Upper_CI), ")")) %>%dplyr::select(Outcome, Overall)
write.csv(health_results_table, file.path(current_dir, "health_outcomes_table.csv"), row.names = FALSE)

#----Plotting binary outcomes
custom_colors <- c("North" = "#2c5f8d", "Overall" = "#69b3a2", "South" = "#f0d75e")     
bar_data <- results %>%
  dplyr::select(Outcome,
         Overall_Estimate, Overall_Lower_CI, Overall_Upper_CI,
         North_Estimate, North_Lower_CI, North_Upper_CI,
         South_Estimate, South_Lower_CI, South_Upper_CI) %>%
  pivot_longer(cols = -Outcome, names_to = c("Site", ".value"), names_pattern = "(Overall|North|South)_(.*)")
  
by_site_bar_plot <- ggplot(bar_data, aes(x = Outcome, y = Estimate, fill = Site)) +
  geom_bar(position = position_dodge(width = 0.85), stat = "identity", width = 0.7) +
  geom_errorbar(aes(ymin = Lower_CI, ymax = Upper_CI), position = position_dodge(width = 0.85), width = 0.25) +
  scale_fill_manual(values = custom_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(caption = str_wrap("The figure represents the mean rate of each exploitation type and 95% CIs derived from the mixed-effect logistic regression models with hamlet-level random effect parameters that account for within-Hamlet clustering.")) +
  labs(y = "Predicted Probability", x = "Exploitation Type", fill = "Site") +
  plot_theme +
  theme(legend.position = "bottom",axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1), legend.title = element_blank(), plot.caption = element_text(hjust = 0, size = 8, face = "italic"))
print(by_site_bar_plot)
by_site_bar_plot <- by_site_bar_plot + ggtitle("Figure 1: Predicted Probabilities of Exploitation Types by Site")
ggsave(filename = file.path(current_dir, "fig_1_by_site_binary_outcomes_plot.pdf"), plot = by_site_bar_plot, width = 8, height = 6)


#-----Historgramming residuals for all the health outcomes
health_plots <- list()
for(var in health_vars) {
  model <- lmer(as.formula(paste(var, "~ (1 | X1.3.Hamlet)")), data = df, control = lmerControl(optimizer = "bobyqa"))
  residuals <- resid(model, type = "pearson")
  residuals_df <- data.frame(residuals = residuals)
  residual_plot <- ggplot(residuals_df, aes(x = residuals)) +
    geom_histogram(binwidth = 0.5, fill = "#69b3a2", color = "black") +
    labs(
      title = paste("Residuals for", health_mapping[var]),
      x = "Pearson Residuals",
      y = "Frequency"
    ) +
    plot_theme
  print(residual_plot)
  health_plots[[var]] <- residual_plot
}
combined_plots <- cowplot::plot_grid(plotlist = health_plots, ncol = 2)
print(combined_plots)


#-------Job Type Analysis

job_cols <- names(df)[grep("^exploitative_job", names(df))]
df[job_cols] <- lapply(df[job_cols], as.numeric)

south_top10 <- df %>%
  filter(Source_North_num == 0) %>%
  pivot_longer(cols = starts_with("exploitative_job"), 
               names_to = "job", 
               values_to = "has_job") %>%
  filter(has_job == 1, job != "exploitative_jobNone of the above") %>%
  mutate(job = gsub("exploitative_job", "", job)) %>%
  group_by(job) %>%
  summarise(
    n_workers = n(),
    n_exploited = sum(exploitation_dichotomous == 1, na.rm = TRUE),
    n_valid = sum(!is.na(exploitation_dichotomous)),
    exploitation_rate = ifelse(n_valid > 0, (n_exploited / n_valid) * 100, NA_real_),
    ci_lower = ifelse(n_valid > 0, binom::binom.wilson(n_exploited, n_valid, conf.level = 0.95)$lower * 100, NA_real_),
    ci_upper = ifelse(n_valid > 0, binom::binom.wilson(n_exploited, n_valid, conf.level = 0.95)$upper * 100, NA_real_)
  ) %>%
  arrange(desc(n_workers)) %>%
  slice_head(n = 12) %>%
  mutate(
    exploitation_rate_and_ci = sprintf("%.1f%% (%.1f%% - %.1f%%)", exploitation_rate, ci_lower, ci_upper)
  ) %>%
  dplyr::select(job, n_workers, n_exploited, n_valid, exploitation_rate, exploitation_rate_and_ci)

north_top10 <- df %>%
  filter(Source_North_num == 1) %>%
  pivot_longer(cols = starts_with("exploitative_job"), 
               names_to = "job", 
               values_to = "has_job") %>%
  filter(has_job == 1, job != "exploitative_jobNone of the above") %>%
  mutate(job = gsub("exploitative_job", "", job)) %>%
  group_by(job) %>%
  summarise(
    n_workers = n(),
    n_exploited = sum(exploitation_dichotomous == 1, na.rm = TRUE),
    n_valid = sum(!is.na(exploitation_dichotomous)),
    exploitation_rate = ifelse(n_valid > 0, (n_exploited / n_valid) * 100, NA_real_),
    ci_lower = ifelse(n_valid > 0, binom::binom.wilson(n_exploited, n_valid, conf.level = 0.95)$lower * 100, NA_real_),
    ci_upper = ifelse(n_valid > 0, binom::binom.wilson(n_exploited, n_valid, conf.level = 0.95)$upper * 100, NA_real_)
  ) %>%
  arrange(desc(n_workers)) %>%
  slice_head(n = 12) %>%
  mutate(
    exploitation_rate_and_ci = sprintf("%.1f%% (%.1f%% - %.1f%%)", exploitation_rate, ci_lower, ci_upper)
  ) %>%
  dplyr::select(job, n_workers, n_exploited, n_valid, exploitation_rate, exploitation_rate_and_ci)

print(south_top10)
write.csv(south_top10, file.path(current_dir, "south_top10_jobs.csv"), row.names = FALSE)
print(north_top10)
write.csv(north_top10, file.path(current_dir, "north_top10_jobs.csv"), row.names = FALSE)

# For Site 0
site_0_profiles <- df %>%
  filter(Source_North_num == 0) %>%
  filter(`exploitative_jobAgricultural labor` == 1 | 
         `exploitative_jobOther` == 1 |
         `exploitative_jobSkilled and semi-skilled work (e.g. mason, driver)` == 1) %>%
  mutate(job = case_when(
    `exploitative_jobAgricultural labor` == 1 ~ "Agricultural labor",
    `exploitative_jobOther` == 1 ~ "Other",
    `exploitative_jobSkilled and semi-skilled work (e.g. mason, driver)` == 1 ~ "Skilled/semi-skilled"
  )) %>%
  pivot_longer(all_of(exploitation_vars), names_to = "variable", values_to = "value") %>%
  group_by(job, variable) %>%
  summarise(
    mean = mean(value, na.rm = TRUE) * 100,
    lower_ci = binom::binom.wilson(sum(value, na.rm = TRUE), sum(!is.na(value)), conf.level = 0.95)$lower * 100,
    upper_ci = binom::binom.wilson(sum(value, na.rm = TRUE), sum(!is.na(value)), conf.level = 0.95)$upper * 100,
    .groups = "drop",
    site = 0
  ) %>%
  mutate(
    mean_ci = sprintf("%.1f%% (%.1f%% - %.1f%%)", mean, lower_ci, upper_ci)
  ) %>% dplyr::select(job, variable, mean_ci, site) %>%
  arrange(job, variable) %>%
  mutate(
  variable = exploitation_mapping[variable])

wide_profile_0 <- site_0_profiles %>%
  dplyr::select(-site) %>%
  pivot_wider(names_from = job, values_from = mean_ci, id_cols = variable) %>%
  dplyr::rename(exploitation_type = variable)
colnames(wide_profile_0) <- c("Exploitation Type", "Agricultural labor", "Other (South)", "Skilled/semi-skilled")

write.csv(site_0_profiles, file.path(current_dir, "site_0_job_profiles.csv"), row.names = FALSE)


# For Site 1  
site_1_profiles <- df %>%
  filter(Source_North_num == 1) %>%
  filter(`exploitative_jobSex Work` == 1 | 
         `exploitative_jobOther` == 1 |
         `exploitative_jobDaily wage labour` == 1) %>%
  mutate(job = case_when(
    `exploitative_jobSex Work` == 1 ~ "Sex Work",
    `exploitative_jobOther` == 1 ~ "Other",
    `exploitative_jobDaily wage labour` == 1 ~ "Daily wage labour"
  )) %>%
  pivot_longer(all_of(exploitation_vars), names_to = "variable", values_to = "value") %>%
  group_by(job, variable) %>%
  summarise(
    mean = mean(value, na.rm = TRUE) * 100,
    lower_ci = binom::binom.wilson(sum(value, na.rm = TRUE), sum(!is.na(value)), conf.level = 0.95)$lower * 100,
    upper_ci = binom::binom.wilson(sum(value, na.rm = TRUE), sum(!is.na(value)), conf.level = 0.95)$upper * 100,
    .groups = "drop",
    site = 1
  ) %>%
  mutate(
    mean_ci = sprintf("%.1f%% (%.1f%% - %.1f%%)", mean, lower_ci, upper_ci)
  ) %>% dplyr::select(job, variable, mean_ci, site) %>%
  arrange(job, variable) %>%
  mutate(
    variable = exploitation_mapping[variable])
write.csv(site_1_profiles, file.path(current_dir, "site_1_job_profiles.csv"), row.names = FALSE)

wide_profile_1 <- site_1_profiles %>%
  dplyr::select(-site) %>%
  pivot_wider(names_from = job, values_from = mean_ci, id_cols = variable) %>%
  dplyr::rename(exploitation_type = variable)
colnames(wide_profile_1) <- c("Exploitation Type", "Daily wage labour", "Other (North)", "Sex Work")

all_profiles <- full_join(wide_profile_0, wide_profile_1, by = "Exploitation Type")
print(all_profiles)
write.csv(all_profiles, file.path(current_dir, "job_profiles.csv"), row.names = FALSE)

##=======================##

##=======================##
##  Regression Analysis  ##
##=======================##

#------Convert age category to factor variable
df$age_category <- factor(df$X2.4.Age, levels = c("18-25", "26-40", "41-60"))
df$mgnrega <- ifelse(is.na(df$mgnrega), 0, df$mgnrega)

#------Running univariate and multivariate mixed effects logistic regression
exploitation_model__results_list <- lapply(exploitation_vars, function(outcome) {
  multi_results <- run_multivariate(df, outcome, predictors)
  n_size <- sum(complete.cases(df[c(outcome, predictors, "X1.3.Hamlet")]))
  size_row <- data.frame(
    term = "Sample Size",
    estimate = n_size,
    std.error = NA,
    statistic = NA,
    p.value = NA,
    conf.low = NA,
    conf.high = NA,
    model_type = c("multivariate")
  )
  icc_row <- data.frame(
    term = "ICC",
    estimate = multi_results[['icc']][1],
    std.error = NA,
    statistic = NA,
    p.value = NA,
    conf.low = NA,
    conf.high = NA,
    model_type = c("multivariate")
  )
  results <- bind_rows( multi_results %>% dplyr::select(-icc), size_row, icc_row)
  results$outcome <- outcome
  return(results)
})
exploitation_model__results_list <- exploitation_model__results_list[!sapply(exploitation_model__results_list, is.null)]


#------Formatting final results table
final_results <- do.call(rbind, exploitation_model__results_list) %>%
  filter(!grepl("sd__", term)) %>%
  mutate(
    stars = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ ""
    ),
    coef_se = case_when(
      term == "Sample Size" ~ as.character(estimate),
      TRUE ~ sprintf("%.2f (%.2f, %.2f)%s", estimate, conf.low, conf.high, stars)
    )
  ) %>%
  dplyr::select(outcome, term, model_type, coef_se) %>%
  pivot_wider(
    names_from = c(outcome, model_type),
    values_from = coef_se,
    names_sep = "_"
  ) %>%
  mutate(
    term = case_when(
      term == "Gender_Female_num" ~ "Female",
      term == "MaritalStatus_Never.Married_num" ~ "Never Married",
      term == "Education" ~ "Education Level",
      term == "age_18_25" ~ "Age 18-25",
      term == "age_26_40" ~ "Age 26-40",
      term == "household_size" ~ "Household Size",
      term == "BPL_Yes_num" ~ "Below Poverty Line (Yes)",
      term == "BPL_I.do.not.know_num" ~ "Below Poverty Line (Don't Know)",
      term == "ayushman" ~ "Ayushman Bharat",
      term == "gram_sabha" ~ "Gram Sabha",
      term == "mgnrega" ~ "MGNREGA",
      term == "has_caste_cert" ~ "Caste Certificate",
      term == "access_distance" ~ "Access Distance",
      term == "access_transport" ~ "Access Transport",
      TRUE ~ term
    )
  ) %>%
  mutate(
    order = case_when(
      term == "Female" ~ 2,
      term == "Never Married" ~ 3,
      term == "Education Level" ~ 4,
      term == "Age 18-25" ~ 5,
      term == "Age 26-40" ~ 6,
      term == "Household Size" ~ 7,
      term == "Below Poverty Line (Yes)" ~ 8,
      term == "Below Poverty Line (Don't Know)" ~ 9,
      term == "Ayushman Bharat" ~ 11,
      term == "Gram Sabha" ~ 12,
      term == "MGNREGA" ~ 13,
      term == "Caste Certificate" ~ 14,
      term == "Access Distance" ~ 15,
      term == "Access Transport" ~ 16,
      term == "Sample Size" ~ 17,
      term == "ICC" ~ 18,
      TRUE ~ 99
    )
  ) %>%
  arrange(order) %>%
  dplyr::select(-order)
sociodem_header <- final_results[1,]
sociodem_header[1,] <- NA
sociodem_header$term <- "SOCIODEMOGRAPHIC INFORMATION"
institutional_header <- final_results[1,]
institutional_header[1,] <- NA
institutional_header$term <- "INSTITUTIONAL ACCESS"
final_results <- bind_rows(
  sociodem_header,
  final_results[1:9, ],
  institutional_header,
  final_results[10:nrow(final_results), ]
)
print(final_results, max = Inf, width = Inf)
write.csv(final_results, "india_baseline_regression_results.csv", row.names = FALSE)

#-----Trying a forest plot instead of tables
exploitation_model__results_combined <- do.call(rbind, exploitation_model__results_list)
exploitation_model__results_combined <- exploitation_model__results_combined %>%
  filter(!grepl("Sample Size|ICC|Intercept", term)) %>%
  mutate(Significance = ifelse(p.value < 0.05, "Significant", "Not Significant")) %>%
  mutate(outcome_num = as.numeric(factor(outcome)),
         row_fill = ifelse(outcome_num %% 2 == 0, "even", "odd")) %>%
  mutate(term = case_when(
      term == "mgnrega" ~ "MGNREGA",
      term == "ayushman" ~ "Ayushman Bharat",
      term == "gram_sabha" ~ "Gram Sabha",
      term == "has_caste_cert" ~ "Caste Certificate",
      term == "access_distance" ~ "Distance to Healthcare",
      term == "access_transport" ~ "Access to Transport",
      term == "age_18_25" ~ "Age 18-25",
      term == "age_26_40" ~ "Age 26-40",
      term == "household_size" ~ "Household Size",
      term == "BPL_Yes_num" ~ "Below Poverty Line (Yes)",
      term == "BPL_I.do.not.know_num" ~ "Below Poverty Line (Don't Know)",
      term == "Education" ~ "Education Level",
      term == "MaritalStatus_Never.Married_num" ~ "Never Married",
      term == "Gender_Female_num" ~ "Female",
      TRUE ~ term
    )) %>% mutate(category = case_when(
      outcome %in% c('exploitation_dichotomous') ~ "Overall Exploitation",
      outcome %in% c('dc1_dichotomous', 'r1s_dichotomous', 'r2s_dichotomous') ~ "Recruitment and Deceptions",
      outcome %in% c('ep01_dichotomous', 'ep02_dichotomous', 'dd01_dichotomous', 'pl1s_dichotomous') ~ "Wages Control",
      outcome %in% c('v3s_dichotomous', 'v4s_dichotomous', 'v8m_dichotomous') ~ "Psych, Phys, and Sex Violence",
      TRUE ~ "Other"
    )) %>%
    mutate(outcome = case_when(
      outcome == 'exploitation_dichotomous' ~ "Any Exploitation",
      outcome == 'dc1_dichotomous' ~ "Decept and Coerc",
      outcome == 'r1s_dichotomous' ~ "Coerced Recruitment",
      outcome == 'r2s_dichotomous' ~ "Decept Recruit",
      outcome == 'ep01_dichotomous' ~ "Wage Exploit",
      outcome == 'ep02_dichotomous' ~ "Control of Fees",
      outcome == 'dd01_dichotomous' ~ "Debt Bondage",
      outcome == 'pl1s_dichotomous' ~ "No Control",
      outcome == 'v3s_dichotomous' ~ "Phys Violence",
      outcome == 'v4s_dichotomous' ~ "Sex Violence",
      outcome == 'v8m_dichotomous' ~ "Psych Violence",
      TRUE ~ outcome
    )
)
outcome_lookup <- exploitation_model__results_combined %>%
  distinct(category, outcome) %>%
  filter(!is.na(outcome))

reference_rows <- tribble(
  ~term, ~category,
  "Age 41-55", "Overall Exploitation",
  "Age 41-55", "Psych, Phys, and Sex Violence",
  "Age 41-55", "Recruitment and Deceptions",
  "Age 41-55", "Wages Control",
  "Below Poverty Line (No)", "Overall Exploitation",
  "Below Poverty Line (No)", "Psych, Phys, and Sex Violence",
  "Below Poverty Line (No)", "Recruitment and Deceptions",
  "Below Poverty Line (No)", "Wages Control"
) %>%
  left_join(outcome_lookup, by = "category") %>%
  mutate(
    estimate = 1,
    std.error = NA_real_,
    statistic = NA_real_,
    p.value  = NA_real_,
    conf.low = NA_real_,
    conf.high = NA_real_,
    Significance = "Reference",
    row_fill = "ref",
    outcome_num  = NA_real_
  )

exploitation_model__results_combined <- bind_rows(exploitation_model__results_combined, reference_rows)

exploitation_model__results_combined <- exploitation_model__results_combined %>%
  mutate(
    term = factor(term, levels = c(
      "Access to Transport",
      "Distance to Healthcare",
      "<b>HEALTHCARE ACCESS BARRIERS</b>",
      "Caste Certificate",
      "MGNREGA",
      "Gram Sabha",
      "Ayushman Bharat",
      "<b>INSTITUTIONAL ACCESS</b>",
      "Below Poverty Line (Don't Know)",
      "Below Poverty Line (Yes)",
      "Below Poverty Line (No)",
      "Household Size",
      "Age 41-55",
      "Age 26-40",
      "Age 18-25",
      "Education Level",
      "Never Married",
      "Female",
      "<b>DEMOGRAPHICS</b>"
    ))
) %>%
mutate(
  observations_right = !is.na(conf.high) & conf.high > 5,
  observations_left = !is.na(conf.low) & conf.low < 0.20,
  conf_high_clipped = pmin(conf.high, 5, na.rm = TRUE),
  conf_low_clipped = pmax(conf.low, 0.20, na.rm = TRUE)
) 

# Plotting
dodge <- position_dodge(width = 0.4)
colors <- pal_d3("category20")(20)
significance_colors <- c("Significant" = "#4B9CD3", "Not Significant" = "grey60", "Reference" = "black")

overall_plot <- plot_forest_plot(exploitation_model__results_combined, "Overall Exploitation", cols_count = 1)
overall_plot <- overall_plot + ggtitle("Figure 2: Overall Exploitation Forest Plot") 
ggsave(filename = file.path(current_dir, "fig_2_overall_exploitation_forest_plot.pdf"), plot = overall_plot, width = 6, height = 8)


recruitment_plot <- plot_forest_plot(exploitation_model__results_combined, "Recruitment and Deceptions", cols_count = 3)
recruitment_plot <- recruitment_plot + ggtitle("Figure 3a: Recruitment and Deceptions Forest Plot")
ggsave(filename = file.path(current_dir, "fig_3a_recruitment_exploitation_forest_plot.pdf"), plot = recruitment_plot, width = 11, height = 8) 

wages_plot <- plot_forest_plot(exploitation_model__results_combined, "Wages Control", cols_count = 4)
wages_plot <- wages_plot + ggtitle("Figure 3b: Wages and Control Forest Plot")
ggsave(filename = file.path(current_dir, "fig_3b_wages_exploitation_forest_plot.pdf"), plot = wages_plot, width = 11, height = 8)

violence_plot <- plot_forest_plot(exploitation_model__results_combined, "Psych, Phys, and Sex Violence", cols_count = 3)
violence_plot <- violence_plot + ggtitle("Figure 3c: Psych, Phys, and Sex Violence Forest Plot")
ggsave(filename = file.path(current_dir, "fig_3c_violence_exploitation_forest_plot.pdf"), plot = violence_plot, width = 11, height = 8)

combined_plot <- violence_plot / recruitment_plot / wages_plot 
print(combined_plot)

ggsave(filename = file.path(current_dir, "multivariate_forest_subplots.pdf"), plot = combined_plot, width = 12, height = 8)

#------Health outcome analysis
health_outcome_list <- lapply(health_vars, function(outcome) {
  all_results <- list()
  for(var in exploitation_vars){
    multi_results <- health_models(df, outcome, health_predictors, var)
    n_size <- sum(complete.cases(df[c(outcome, health_predictors, var, "X1.3.Hamlet")]))
    size_row <- data.frame(
      term = "Sample Size",
      estimate = n_size,
      std.error = NA,
      statistic = NA,
      p.value = NA,
      conf.low = NA,
      conf.high = NA,
      model_type = c("multivariate")
    )
    icc_row <- data.frame(
      term = "ICC",
      estimate = as.numeric(multi_results[['icc']][1]),
      std.error = NA,
      statistic = NA,
      p.value = NA,
      conf.low = NA,
      conf.high = NA,
      model_type = c("multivariate")
    )
    results <- bind_rows( multi_results %>% dplyr::select(-icc), size_row, icc_row)
    results$outcome <- outcome
    results$exploitation_var <- var
    all_results[[ var ]] <- results
  }
    return(bind_rows(all_results))
  })
health_outcome_list <- health_outcome_list[!sapply(health_outcome_list, is.null)]

#------Formatting final results table
# First just tghe health and exploitation
final_health_results <- do.call(rbind, health_outcome_list) %>%
  filter(grepl("_dichotomous", term)) %>%
  mutate(
    stars = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ ""
    ),
    coef_se = case_when(
      term == "Sample Size" ~ as.character(estimate),
      TRUE ~ sprintf("%.2f%s (%.2f, %.2f)", estimate, stars, conf.low, conf.high)
    )
  ) %>%
  dplyr::select(outcome, term, model_type, coef_se) %>%
  pivot_wider(
    names_from = c(outcome, model_type),
    values_from = coef_se,
    names_sep = "_"
  ) %>%
  mutate(
    term = case_when(
      term == "exploitation_dichotomous" ~ "Overall Exploitation",
      term == "r1s_dichotomous" ~ "Coercive Recruitment",
      term == "r2s_dichotomous" ~ "Deceptive Recruitment",
      term == "dc1_dichotomous" ~ "Deception and Coercion",
      term == "ep01_dichotomous" ~ "Issues of Wages",
      term == "ep02_dichotomous" ~ "Fees and Control",
      term == "dd01_dichotomous" ~ "Debt Bondage",
      term == "pl1s_dichotomous" ~ "Lack of Control Over Work and Life",
      term == "v8m_dichotomous" ~ "Psychological Violence and Threats",
      term == "v3s_dichotomous" ~ "Physical Violence",
      term == "v4s_dichotomous" ~ "Sexual Violence",
      TRUE ~ term
    )
  ) %>%
  add_row(
    term = "PHYSICAL, PSYCHOLOGICAL, AND SEXUAL VIOLENCE"
  ) %>%
  add_row(
    term = "RECRUITMENT AND DECEPTIONS"
  ) %>%
  add_row(
    term = "WAGES AND CONTROL"
  ) %>%
  mutate(
    order = case_when(
      term == "Overall Exploitation" ~ 2,
      term == "PHYSICAL, PSYCHOLOGICAL, AND SEXUAL VIOLENCE" ~ 3,
      term == "Physical Violence" ~ 4,
      term == "Psychological Violence and Threats" ~ 5,
      term == "Sexual Violence" ~ 6,
      term == "RECRUITMENT AND DECEPTIONS" ~ 7,
      term == "Coercive Recruitment" ~ 8,
      term == "Deceptive Recruitment" ~ 9,
      term == "Deception and Coercion" ~ 10,
      term == "WAGES AND CONTROL" ~ 11,
      term == "Issues of Wages" ~ 12,
      term == "Fees and Control" ~ 13,
      term == "Debt Bondage" ~ 14,
      term == "Lack of Control Over Work and Life" ~ 15,
      TRUE ~ 99
    )
  ) %>%
  arrange(order) %>%
  dplyr::select(-order)
final_health_results <- rename(final_health_results, c("General Health Rating [0-4]" = "general_health_multivariate", "Health Limits Typical Daily Activity [0-2]" = "health_limit_physical_multivariate", "Activity Limited by Physical Health [0-4]" = "health_limit_regular_multivariate", "Activity Limited by Mental Health [0-4]" = "mental_health_limit_multivariate", "Pain Limits Work [0-4]" = "pain_limits_work_multivariate", "Felt Calm [0-4]" = "felt_calm_multivariate", "Felt Energetic [0-4]" = "felt_energetic_multivariate", "Felt Depressed [0-4]" = "felt_depressed_multivariate", "Health Limits Social Activity [0-4]" = "health_limit_social_multivariate", "Hospital Stays [0-4]" = "hospital_stays_multivariate"))
#write.csv(final_health_results, "india_baseline_health_regression_results.csv", row.names = FALSE)

# Alright, trying to make the table a heatmap based on effect and direction of effect. Text for the coef and CIs. Also making a row for the Overall column of the health_results_table as a row for the mean
overall_means <- health_results_table %>%
  dplyr::select(Outcome, Overall) %>%
  pivot_wider(names_from = Outcome, values_from = c(Overall)) %>%
  mutate(term = "Mean (95% CI)") %>%
  dplyr::select(term, everything())
overall_means <- overall_means %>%
  rename(
    "General Health Rating [0-4]" = "General Health Rating",
    "Health Limits Typical Daily Activity [0-2]" = "Health Limits Typical Daily Activity",
    "Activity Limited by Physical Health [0-4]" = "Activity Limited by Physical Health",
    "Activity Limited by Mental Health [0-4]" = "Activity Limited by Mental Health",
    "Pain Limits Work [0-4]" = "Pain Limits Work",
    "Felt Calm [0-4]" = "Felt Calm",
    "Felt Energetic [0-4]" = "Felt Energetic",
    "Felt Depressed [0-4]" = "Felt Depressed",
    "Health Limits Social Activity [0-4]" = "Health Limits Social Activity",
    "Hospital Stays [0-4]" = "Hospital Stays"
  )

# Inserting the mean row into the final_health_results table
final_health_results_with_mean <- bind_rows(overall_means, final_health_results) %>%
  mutate(
    term = factor(term, levels = c(
      "Mean (95% CI)",
      "Overall Exploitation",
      "PHYSICAL, PSYCHOLOGICAL, AND SEXUAL VIOLENCE",
      "Physical Violence",
      "Psychological Violence and Threats",
      "Sexual Violence",
      "RECRUITMENT AND DECEPTIONS",
      "Coercive Recruitment",
      "Deceptive Recruitment",
      "Deception and Coercion",
      "WAGES AND CONTROL",
      "Issues of Wages",
      "Fees and Control",
      "Debt Bondage",
      "Lack of Control Over Work and Life"
    ))
  ) %>%
  arrange(term)
print(final_health_results_with_mean, max = Inf, width = Inf)

# Turning the non-mean rows into a heatmap based on the effect size and direction of effect, with text for the coef and CIs
heatmap_data <- pivot_longer(
  final_health_results_with_mean,
  cols = -term,
  names_to = "Outcome",
  values_to = "Base_Result"
) 

# This is essentially just doing a bunch of damn html to make the formatting right. Friggin nightmmare, but the heatmap ended up looking nice! Shoulda taught myself more html during the pandemic
heatmap_edited <- heatmap_data %>%
  mutate(
    coef_raw = case_when(is.na(Base_Result) ~ NA_real_, Base_Result == "" ~ NA_real_, TRUE ~ str_extract(Base_Result, "-?\\d+\\.\\d+")%>% as.numeric()),
    stars = case_when(
      is.na(Base_Result) ~ "",
      Base_Result == "" ~ "",
      str_detect(Base_Result, "\\*\\*\\*") ~ "***",
      str_detect(Base_Result, "\\*\\*") ~ "**",
      str_detect(Base_Result, "\\*") ~ "*",
      TRUE ~ ""
    ),
    cleaned_text = replace_na(as.character(Base_Result), ""),
    lebel_html = case_when(
      is.na(Base_Result) ~ NA_character_,
      cleaned_text == "" ~ NA_character_,
      term == "Mean (95% CI)" ~ 
      paste0('<span style="font-size:10pt; font-family:Serif">', midline(sprintf("%.2f", coef_raw)), stars, '</span><br>', '<span style="font-size:8pt; color:#555555; font-family:Serif">', midline(str_extract(Base_Result, "\\(.*\\)")), '</span>'),
      TRUE ~ paste0('<span style="font-weight:bold; font-size:14pt; color:black; font-family:Serif">', midline(sprintf("%.2f", coef_raw)), stars, '</span><br>',
      '<span style="font-size:8pt; color:#555555; font-family:Serif">',
      midline(str_extract(Base_Result, "\\(.*\\)")), '</span>')
    ),
    colors = case_when(str_detect(term, "Mean")~0, TRUE ~ coef_raw)
  )

mean_position <- which(rev(levels(factor(heatmap_edited$term))) == "Mean (95% CI)")
plot_attempt <- ggplot(heatmap_edited, aes(x = Outcome, y = term)) +
  geom_tile(aes(fill = colors), color = "white") +
  geom_richtext(aes(label = lebel_html), size = 3, fill = NA, label.color = NA) +
  geom_hline(yintercept = c(mean_position - 0.5, mean_position + 0.5), color = "black", size = 0.8) +
  scale_x_discrete(position = "top", labels = function(x) str_wrap(x, width = 18)) +
  scale_fill_gradient2(low = "#5b9bd5", mid = "white", high = "#d95f5f", midpoint = 0, na.value = "white", name = "Coefficient", limits = c(min(heatmap_edited$colors, na.rm = TRUE), max(heatmap_edited$colors, na.rm = TRUE))) +
  scale_y_discrete(limits = rev, labels = function(y) str_wrap(y, width = 28)) +
  theme_minimal(base_family = "Serif") +
  theme(axis.text.x.top = element_text(angle = 0, hjust = 0.5),
  axis.title.x = element_blank(),
  axis.title.y = element_blank(),
  panel.grid.major = element_blank(),
  panel.grid.minor = element_blank(),
  panel.grid.background = element_blank(),
  axis.ticks = element_blank())
print(plot_attempt)

plot_attempt <- plot_attempt + ggtitle("Figure 4: Health Outcomes of Exploitation")
ggsave(filename = file.path(current_dir, "health_outcomes_heatmap.pdf"), plot = plot_attempt, width = 15, height = 10, device = cairo_pdf)

# A version with all the variables for the supplementary material
full_results <- list()
for (i in 1:length(health_outcome_list)) {
  health_df <- health_outcome_list[[i]] %>%
    filter(!grepl("sd__", term)) %>%
    mutate(
      stars = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01 ~ "**",
        p.value < 0.05 ~ "*",
        TRUE ~ ""
      ),
      coef_se = case_when(
        term == "Sample Size" ~ as.character(estimate),
        TRUE ~ sprintf("%.2f (%.2f, %.2f)%s", estimate, conf.low, conf.high, stars)
      )
    ) %>%
    dplyr::select(outcome, term, coef_se) %>%
    mutate(
      term = case_when(
        term == "Gender_Female_num" ~ "Female",
        term == "MaritalStatus_Never.Married_num" ~ "Never Married",
        term == "Education" ~ "Education Level",
        term == "age_18_25" ~ "Age 18-25",
        term == "age_26_40" ~ "Age 26-40",
        term == "household_size" ~ "Household Size",
        term == "BPL_Yes_num" ~ "Below Poverty Line (Yes)",
        term == "BPL_I.do.not.know_num" ~ "Below Poverty Line (Don't Know)",
        term == "ayushman" ~ "Ayushman Bharat",
        term == "gram_sabha" ~ "Gram Sabha",
        term == "mgnrega" ~ "MGNREGA",
        term == "has_caste_cert" ~ "Caste Certificate",
        term == "access_distance" ~ "Access Distance",
        term == "access_transport" ~ "Access Transport",
        term == "exploitation_dichotomous" ~ "Overall Exploitation",
        term == "r1s_dichotomous" ~ "Coercive Recruitment",
        term == "r2s_dichotomous" ~ "Deceptive Recruitment",
        term == "dc1_dichotomous" ~ "Deception and Coercion",
        term == "ep01_dichotomous" ~ "Issues of Wages",
        term == "ep02_dichotomous" ~ "Fees and Control",
        term == "dd01_dichotomous" ~ "Debt Bondage",
        term == "pl1s_dichotomous" ~ "Lack of Control Over Work and Life",
        term == "v8m_dichotomous" ~ "Psychological Violence and Threats",
        term == "v3s_dichotomous" ~ "Physical Violence",
        term == "v4s_dichotomous" ~ "Sexual Violence",
        TRUE ~ term
      )
    ) %>%
    mutate(
      outcome = dplyr::recode(outcome,
                      "general_health" = "General Health Rating",
                      "health_limit_physical" = "Physical Health Limits Activity",
                      "health_limit_regular" = "Health Limits Regular Activity",
                      "mental_health_limit" = "Mental Health Limits Activity",
                      "pain_limits_work" = "Pain Limits Work",
                      "felt_calm" = "Felt Calm",
                      "felt_energetic" = "Felt Energetic",
                      "felt_depressed" = "Felt Depressed",
                      "health_limit_social" = "Social Health Limits Activity",
                      "hospital_stays" = "Hospital Stays"
      )) 
  health_df <- health_df %>% rename(., !!paste(unique(health_df$outcome), " Coef") := coef_se)
  full_results[[i]] <- health_df
}
# Saving each as a csv
for(result in full_results) {
  write.csv(result, file.path(current_dir, paste0("health_regression_results_", unique(result$outcome), ".csv")), row.names = FALSE)
}
print(full_results[[1]])



