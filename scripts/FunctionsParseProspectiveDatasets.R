library(readxl)
library(data.table)
library(tidyverse)

ParseUmfcdData <- function(input, rules_baseline, rules_procedural, rules_followup) {
  # Read in UMFCD data in Excel format
  input_data <- read_excel(input, trim_ws = TRUE)
  input_data <- input_data[-1, ]

  # Remove duplicate column
  # TODO for later: add sanity check that needs to be same values between those two columns, before removing
  input_data <- input_data[, -42]
  
  # Fix column names to adhere with feature definition table
  colnames(input_data)[str_detect(colnames(input_data), "Patient Name")] <- "Patient Initials"
  input_data$`Patient Initials` <- rep("AA", times = nrow(input_data))
  colnames(input_data)[str_detect(colnames(input_data), "Date of informed consent")] <- "Date of Informed Consent"
  colnames(input_data)[str_detect(colnames(input_data), "Does the patient meet the inclusion criteria?")] <- "Does the patient meet the inclusion criteria"
  colnames(input_data)[str_detect(colnames(input_data), "Ethnicity")] <- "Ethnicity (optional)"
  colnames(input_data)[str_detect(colnames(input_data), "Heart valve defect...22")] <- "Heart valve defect"
  colnames(input_data)[str_detect(colnames(input_data), "Pax gene samples taken")] <- "Pax-Gene sample taken (gene expression)?"
  colnames(input_data)[str_detect(colnames(input_data), "Thrombocytes \\(PLT\\)")] <- "Thrombocytes"
  colnames(input_data)[str_detect(colnames(input_data), "Alcohol Drinks per Week")] <- "Alcohol Drinks per Week (Instructions for estimating number of units)"
  colnames(input_data)[str_detect(colnames(input_data), "PCI_IND")] <- "PCI_Indikaatio"
  
  # baseline
  baseline <- input_data[, colnames(input_data) %in% rules_baseline$VARIABLE]

  # Procedural
  procedural <- input_data[, colnames(input_data) %in% rules_procedural$VARIABLE]

  # TODO currently no followup provided in the file

  # Parse ATC
  atc <- input_data[, str_detect(colnames(input_data), "MED_*")]
  atc$patient <- paste0("Sample", 1:nrow(atc))

  atc <- atc %>%
    mutate(across(
      matches("DOS"),
      ~ as.numeric(na_if(as.character(.x), "N.A."))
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

  # Remove rows where ATC-10 code is NA, N.A. or N.A
  atc <- atc[!atc$ATC_CODE %in% c(NA, "N.A", "N.A."), ]
  
  return(list(baseline = baseline, atc = atc, procedural = procedural))
}

ParseImspData <- function(input_folder) {
  
  excel_files <- list.files(input_folder,
    full.names = TRUE
  )

  excel_files <- excel_files[!str_detect(excel_files, pattern = "\\~\\$")]

  # ATC data format
  atc <- tibble(
    patient = NA,
    ATC_CODE = NA,
    DAILY_DOSE = NA,
    WEEKLY_DOSE = NA,
    MONTHLY_DOSE = NA,
    OTHER_DOSE = NA
  )[-1, ]


  ind <- 1
  for (excel_file in excel_files) {
    #message(paste("Combining:", excel_file))

    # Baseline sheet
    baseline <- read_excel(excel_file, sheet = 1, col_types = "text")

    baseline <- baseline[!is.na(baseline$VARIABLE), ]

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
    temp_atc <- temp_atc[, c(1, 4)]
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

    temp_data <- tibble(
      patient = temp_atc_code$patient,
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

    if (ind == 1) {
      res <- list(baseline = baseline, atc = NA, procedural = procedural, followup = followup1)
    } else {
      res[[1]] <- rbind(res[[1]], baseline)
      res[[3]] <- rbind(res[[3]], procedural)
      res[[4]] <- rbind(res[[4]], followup1)
    }
    ind <- ind + 1
  }

  res$atc <- atc

  return(res)
}

ParseFeatureDefinitions <- function(input) {
  features_baseline <- read_excel(input, sheet = 1, trim_ws = TRUE)
  features_procedural <- read_excel(input, sheet = 3, trim_ws = TRUE)
  features_followup <- read_excel(input, sheet = 4, trim_ws = TRUE)

  features_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(features_baseline$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")
  features_procedural$`CODING (if binary: 0=no, 1=yes)` <- str_replace(features_procedural$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")
  features_followup$`CODING (if binary: 0=no, 1=yes)` <- str_replace(features_followup$`CODING (if binary: 0=no, 1=yes)`, "\\.", "\\,")

  features_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(features_baseline$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")
  features_procedural$`CODING (if binary: 0=no, 1=yes)` <- str_replace(features_procedural$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")
  features_followup$`CODING (if binary: 0=no, 1=yes)` <- str_replace(features_followup$`CODING (if binary: 0=no, 1=yes)`, "DD\\,MM", "DD\\.MM")

  features_baseline$`CODING (if binary: 0=no, 1=yes)` <- str_replace(features_baseline$`CODING (if binary: 0=no, 1=yes)`, "LETTERNN,NN", "LETTERNN.NN")

  return(list(features_baseline = features_baseline, features_procedural = features_procedural, features_followup = features_followup))
}
