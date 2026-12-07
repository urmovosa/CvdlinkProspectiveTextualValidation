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

CombineSeparateExcels <- function(excel_files_folder){
  
  excel_files <- list.files(excel_files_folder,
                            full.names = TRUE)
  
  excel_files <- excel_files[!str_detect(excel_files, pattern = "\\~\\$")]
  
  # ATC data format
  atc <- tibble(patient = NA, 
                ATC_CODE = NA,
                DAILY_DOSE = NA,
                WEEKLY_DOSE = NA,
                MONTHLY_DOSE = NA,
                OTHER_DOSE = NA)[-1, ]
  
  
  ind <- 1
  for(excel_file in excel_files){
    
  message(paste("Combining:", excel_file))

  # Baseline sheet
  baseline <- read_excel(excel_file, sheet = 1, col_types = "text")
  
  baseline <- baseline[!is.na(baseline$VARIABLE),]
  
  # There is duplicate value on "Heart valve defect"
  # Check if duplicate value, then remove
  
  if (length(unique(baseline[baseline$VARIABLE == "Heart valve defect", ]$`CODING (if binary: 0=no, 1=yes)`)) == 1) {
    
    baseline <- baseline[!(baseline$Explanation == "0=no, 1=yes (required survellaince or operative treatment)" & baseline$VARIABLE == "Heart valve defect"), ]
    
  } else {
    message("Warning! There are two different values for supposed duplicate variable: Heart valve defect. Currently the second occurence is removed but do check input errors.")
    baseline <- baseline[!(baseline$Explanation == "0=no, 1=yes (required survellaince or operative treatment)" & baseline$VARIABLE == "Heart valve defect"), ]
  }
  
  baseline <- baseline %>% select(c("VARIABLE", "CODING (if binary: 0=no, 1=yes)"))
  baseline <- baseline %>% pivot_wider(names_from = VARIABLE, values_from = `CODING (if binary: 0=no, 1=yes)`)
  
  # Drug usage data
  temp_atc <- read_excel(excel_file, sheet = 2)
  temp_atc <- temp_atc[, c(1,4)]
  colnames(temp_atc)[2] <- "data"
  
  temp_atc$"patient" <- paste0("Sample", ind)
  temp_atc$data <- str_trim(temp_atc$data, "both")
  
  temp_atc <- temp_atc[!is.na(temp_atc$VARIABLE) & !str_detect(temp_atc$VARIABLE, "\\*More rows can be added.*"), ]
  
  temp_atc_code <- temp_atc[str_detect(temp_atc$VARIABLE, "_ATC-CODE"), ]
  indic <- !is.na(temp_atc_code$data)
  
  temp_atc_code <- temp_atc_code[indic, ]
  temp_atc_daily <- temp_atc[str_detect(temp_atc$VARIABLE, "DAILY"), ][indic, ]
  temp_atc_weekly <- temp_atc[str_detect(temp_atc$VARIABLE, "WEEKLY"), ][indic, ]
  temp_atc_monthly <- temp_atc[str_detect(temp_atc$VARIABLE, "MONTHLY"), ][indic, ]
  temp_atc_other <- temp_atc[str_detect(temp_atc$VARIABLE, "OTHER"), ][indic, ]
  
  temp_data <- tibble(patient = temp_atc_code$patient,
                      ATC_CODE = temp_atc_code$data, 
                      DAILY_DOSE = temp_atc_daily$data,
                      WEEKLY_DOSE = temp_atc_weekly$data,
                      MONTHLY_DOSE = temp_atc_monthly$data,
                      OTHER_DOSE = temp_atc_other$data,
  )
  
  
  temp_data$ATC_CODE <- as.character(temp_data$ATC_CODE)
  temp_data$DAILY_DOSE <- as.integer(as.character(temp_data$DAILY_DOSE))
  temp_data$WEEKLY_DOSE <- as.integer(as.character(temp_data$WEEKLY_DOSE))
  temp_data$MONTHLY_DOSE <- as.integer(as.character(temp_data$MONTHLY_DOSE))
  temp_data$OTHER_DOSE <- as.integer(as.character(temp_data$OTHER_DOSE))
  
  atc <- rbind(atc, temp_data)
  
  # Cardiac procedural data sheet
  procedural <- read_excel(excel_file, sheet = 3)
  procedural <- procedural %>% select(c("VARIABLE", "CODING (if binary: 0=no, 1=yes)"))
  procedural <- procedural %>% pivot_wider(names_from = VARIABLE, values_from = `CODING (if binary: 0=no, 1=yes)`)
  
  # Follow-up three data sheet
   followup1 <- read_excel(excel_file, sheet = 4)
   followup1 <- followup1 %>% select(c("FEATURE", "CODING (if binary: 0=no, 1=yes)"))
   followup1 <- followup1 %>% pivot_wider(names_from = FEATURE, values_from = `CODING (if binary: 0=no, 1=yes)`)
  # 
  #TODO consider if needed to have column names named "FOLLOWUP1
  
  ## For now only one year follow-up
  # followup2 <- read_excel(excel_file, sheet = 4)
  # followup2 <- followup2 %>% select(c("FEATURE", "CODING (if binary: 0=no, 1=yes)"))
  # followup2 <- followup2 %>% pivot_wider(names_from = FEATURE, values_from = `CODING (if binary: 0=no, 1=yes)`)
  # 
  # followup3 <- read_excel(excel_file, sheet = 4)
  # followup3 <- followup3 %>% select(c("FEATURE", "CODING (if binary: 0=no, 1=yes)"))
  # followup3 <- followup3 %>% pivot_wider(names_from = FEATURE, values_from = `CODING (if binary: 0=no, 1=yes)`)
  
  
  if (ind == 1){res <- list(baseline = baseline, atc = NA, procedural = procedural, followup = followup1)} else {
    res[[1]] <- rbind(res[[1]], baseline)
    res[[3]] <- rbind(res[[3]], procedural)
    res[[4]] <- rbind(res[[4]], followup1)
  }
  ind <- ind + 1
  }
  
  res$atc <- atc
  
  # Fix NA encoding  
  
  # Do sanity checks for variable encodings
  
  return(res)
  
}

#####################################
# Data harmonisation and validation #
#####################################
input_folder <- "[input folder]"

res <- CombineSeparateExcels(input_folder)

rules_baseline <- read_excel("CMD/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx", sheet = 1, trim_ws = TRUE)
rules_procedural <- read_excel("CMD/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx", sheet = 3, trim_ws = TRUE)
rules_followup <- read_excel("CMD/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx", sheet = 4, trim_ws = TRUE)

rules_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_baseline$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")
rules_procedural$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_procedural$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")
rules_followup$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_followup$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")

rules_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_baseline$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")
rules_procedural$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_procedural$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")
rules_followup$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_followup$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")

rules_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(rules_baseline$`CODING (if binary: 0=no, 1=yes)`, "LETTERNN,NN", "LETTERNN.NN")

baseline_harmonised_output <- HarmoniseDataTables(input_data = res$baseline, definition_table = rules_baseline, log_file = "[output folder]/1_baseline_error_log.txt")
procedural_harmonised_output <- HarmoniseDataTables(input_data = res$procedural, definition_table = rules_procedural, log_file = "[output folder]/3_procedural_error_log.txt")
atc_harmonised_output <- HarmoniseDataTables(input_data = res$atc, log_file = "[output folder]/2_dischargemed_error_log.txt")
followup_harmonised_output <- HarmoniseDataTables(input_data = res$followup, definition_table = rules_followup, log_file = "[output folder]/4_followup_error_log.txt")

write.table(baseline_harmonised_output$data, "[output folder]/1_baseline_harmonised.txt", sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
write.table(procedural_harmonised_output$data, "[output folder]/3_procedural_harmonised.txt", sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
write.table(atc_harmonised_output$data, "[output folder]/2_dischargemed_harmonised.txt", sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
write.table(followup_harmonised_output$data, "[output folder]/4_followup_harmonised.txt", sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)

##############################
# Second round of validation #
##############################

# Run validation rules against harmonised dataset
ValidationRules <- validator(.file = "ValidationRulesProspectiveDataExample.yaml")
harmonised_data_baseline <- fread("[output folder]/1_baseline_harmonised.txt")

# Validation
out <- confront(harmonised_data_baseline, ValidationRules)
validation_summary <- summary(out)

validation_summary