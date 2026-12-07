library(readxl)
library(janitor)
library(writexl)
library(tidyverse)
library(openxlsx)
library(purrr)
library(anytime)
library(dplyr)
library(stringr)
library(lubridate)
library(validate)

source("FunctionHarmoniseClinicalData.R")

#####################################
# Data harmonisation and validation #
#####################################

input_data <- read_excel("[input data in Excel file]", trim_ws = TRUE)
input_data <- input_data[-1,]

# Remove duplicate column
# TODO add sanity check that needs to be same values between those two columns, before removing
input_data <- input_data[, -42]

# Fix column names 
colnames(input_data)[str_detect(colnames(input_data), "Patient Name")] <- "Patient Initials"
input_data$`Patient Initials` <- rep("AA", times = nrow(input_data))
colnames(input_data)[str_detect(colnames(input_data), "Date of informed consent")] <- "Date of Informed Consent"
colnames(input_data)[str_detect(colnames(input_data), "Does the patient meet the inclusion criteria?")] <- "Does the patient meet the inclusion criteria"
colnames(input_data)[str_detect(colnames(input_data), "Ethnicity")] <- "Ethnicity (optional)"
colnames(input_data)[str_detect(colnames(input_data), "Heart valve defect...22")] <- "Heart valve defect"
colnames(input_data)[str_detect(colnames(input_data), "Pax gene samples taken")] <- "Pax-Gene sample taken (gene expression)?"
colnames(input_data)[str_detect(colnames(input_data), "Thrombocytes \\(PLT\\)")] <- "Thrombocytes"
colnames(input_data)[str_detect(colnames(input_data), "Alcohol Drinks per Week")] <- "Alcohol Drinks per Week (Instructions for estimating number of units)"

# baseline
baseline <- input_data[, colnames(input_data) %in% rules_baseline$VARIABLE]

# Procedural
procedural <- input_data[, colnames(input_data) %in% rules_procedural$VARIABLE]

# Parse ATC
atc <- input_data[, str_detect(colnames(input_data), "MED_*")]
atc$patient <- paste0("Sample", 1:nrow(atc))

atc <- atc %>% 
  mutate(across(
    matches("DOS"),
    ~as.numeric(na_if(as.character(.x), "N.A."))
  )) %>%
  pivot_longer(
    cols = -patient,
    names_to = c("med_index", ".value"),
    names_pattern = "MED_(\\d+)_(.*)"
  ) %>%
  rename(
    ATC_CODE = `ATC-CODE`,
    DAILY_DOSE = `DAILY DOSE (in mg)`,
    WEEKLY_DOSE = `WEEKLY DOSE (in mg)`,
    MONTHLY_DOSE = `MONTHLY_DOSE (in mg)`,
    OTHER_DOSE = `OTHER DOSING`
  ) %>%
  select(-med_index) %>%                  
  arrange(patient, ATC_CODE)

# Validation rules
rules_baseline <- read_excel("CMD/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx", sheet = 1, trim_ws = TRUE)
rules_procedural <- read_excel("CMD/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx", sheet = 3, trim_ws = TRUE)

# Fix autocorrect to numbers
rules_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_baseline$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")
rules_procedural$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_procedural$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")
rules_followup$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_followup$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")

rules_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_baseline$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")
rules_procedural$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_procedural$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")
rules_followup$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_followup$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")

rules_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_baseline$`CODING (if binary: 0=no, 1=yes)`, "LETTERNN,NN", "LETTERNN.NN")
rules_followup <- read_excel("CMD/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx", sheet = 4, trim_ws = TRUE)


# Harmonise and validate
baseline_harmonised_output <- HarmoniseDataTables(input_data = baseline, definition_table = rules_baseline, log_file = "[output folder]/1_baseline_error_log.txt")
procedural_harmonised_output <- HarmoniseDataTables(input_data = procedural, definition_table = rules_procedural, log_file = "[output folder]/3_procedural_error_log.txt")
atc_harmonised_output <- HarmoniseDataTables(input_data = atc, log_file = "[output folder]/2_dischargemed_error_log.txt")

write.table(baseline_harmonised_output$data, "[output folder]/1_baseline_harmonised.txt", sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
write.table(atc_harmonised_output$data, "[output folder]/2_dischargemed_harmonised.txt", sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
write.table(procedural_harmonised_output$data, "[output folder]/3_procedural_harmonised.txt", sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)

# Run external validation rules against harmonised dataset
ValidationRules <- validator(.file = "ValidationRulesProspectiveDataExample.yaml")
harmonised_data_baseline <- fread("[output folder]/1_baseline_harmonised.txt")

# Validation
out <- confront(harmonised_data_baseline, ValidationRules)
validation_summary <- summary(out)

validation_summary