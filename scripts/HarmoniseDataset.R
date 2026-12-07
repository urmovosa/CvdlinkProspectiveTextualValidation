# Program setup ----
#------------------------------------------------#
#                                                #
#                 PROGRAM SETUP                  # 
#                                                #
#------------------------------------------------#

##############
# R packages #
##############
library(validate)
library(openxlsx)
library(argparse)

# -----------------------------
# DEFINE ARGUMENTS
# -----------------------------
parser <- ArgumentParser(description = "Harmonise and validate CVDLINK data")

parser$add_argument("--workdir", required = TRUE, help = "Path to working directory")
parser$add_argument("--dataset", required = TRUE, help = "Dataset name (e.g. UMFCD, IMSP, TAUH, HYML)")
parser$add_argument("--input", required = TRUE, help = "Path to input file")
parser$add_argument("--output", required = TRUE, help = "Path to output folder")
parser$add_argument("--feature_definition_table", required = TRUE, help = "Path to feature definition Excel file")
parser$add_argument("--validation_rule_database", required = TRUE, help = "Path to validation rules YAML file")

args <- parser$parse_args()

# -----------------------------
# ASSIGN VARIABLES
# -----------------------------
workdir <- args$workdir
dataset <- args$dataset
input <- args$input
output <- args$output
feature_definition_table <- args$feature_definition_table
validation_rule_database <- args$validation_rule_database

# -----------------------------
# CREATE OUTPUT STRUCTURE
# -----------------------------
dir.create(output, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(output, "error_logs"), showWarnings = FALSE)
dir.create(file.path(output, "error_logs_excel"), showWarnings = FALSE)
dir.create(file.path(output, "harmonised_data"), showWarnings = FALSE)

# -----------------------------
# PRINT SETTINGS (optional)
# -----------------------------
# cat("Running with:\n")
# cat("Workdir:", workdir, "\n")
# cat("Dataset:", dataset, "\n")
# cat("Input:", input, "\n")
# cat("Output:", output, "\n")
# cat("Feature table:", feature_definition_table, "\n")
# cat("Validation rules:", validation_rule_database, "\n")

# Parsing and harmonisation functions
source(paste0(workdir, "/scripts/FunctionHarmoniseClinicalData.R"))
source(paste0(workdir, "/scripts/FunctionsParseProspectiveDatasets.R"))

#------------------------------------------------#
#                                                #
#                 PARSING FILES                  # 
#                                                #
#------------------------------------------------#

#####################################
# Parse the feature definition file #
#####################################

feature_definitions <- ParseFeatureDefinitions(feature_definition_table)

##############################
# Parse the prospective data##
##############################
if (dataset == "UMFCD"){
  prospective_data <- ParseUmfcdData(input = input, rules_baseline = feature_definitions$features_baseline, rules_procedural = feature_definitions$features_procedural, rules_followup = feature_definitions$features_followup)
} else if (dataset == "IMSP"){
  prospective_data <- ParseImspData(input = input)
} else if (dataset == "TAUH"){
  stop("TAUH parser not yet implemented!")
} else if (dataset == "HYMC"){
  stop("HYMC parser not yet implemented!")
} else {stop("Unknown dataset!")}


#------------------------------------------------#
#                                                #
#                 HARMONISING FILES              # 
#                                                #
#------------------------------------------------#

######################################
# Harmonise and check feature coding #
######################################

baseline_harmonised_output <- HarmoniseDataTables(input_data = prospective_data$baseline, definition_table = feature_definitions$features_baseline, log_file = paste0(output, "/error_logs/1_baseline_error_log.txt"))
atc_harmonised_output <- HarmoniseDataTables(input_data = prospective_data$atc, log_file = paste0(output, "/error_logs/2_dischargemed_error_log.txt"))
procedural_harmonised_output <- HarmoniseDataTables(input_data = prospective_data$procedural, definition_table = feature_definitions$features_procedural, log_file = paste0(output, "/error_logs/3_procedural_error_log.txt"))

missing_features <- data.frame(
  data = c("baseline", "procedural"),
  missing_features = c(
    paste(baseline_harmonised_output$missing_features, collapse = ", "),
    paste(procedural_harmonised_output$missing_features, collapse = ", ")
  ),
  stringsAsFactors = FALSE
)

fwrite(missing_features, paste0(output, "/error_logs/0_missing_features.txt"), sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
fwrite(baseline_harmonised_output$data, paste0(output, "/harmonised_data/1_baseline_harmonised.txt"), sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
fwrite(atc_harmonised_output$data, paste0(output, "/harmonised_data/2_dischargemed_harmonised.txt"), sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
fwrite(procedural_harmonised_output$data, paste0(output, "/harmonised_data/3_procedural_harmonised.txt"), sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)

#------------------------------------------------#
#                                                #
#                 VALIDATING FILES               #  
#                                                #
#------------------------------------------------#

######################################################
# Validate against external validation rule database #
######################################################

# Run external validation rules against harmonised baseline dataset
ValidationRules <- validator(.file = validation_rule_database)

# combine harmonised dataset together for validation
# TODO, later include also follow-up
comb <- cbind(baseline_harmonised_output$data, atc_harmonised_output$data[, -1], procedural_harmonised_output$data[, -1])

# Validation
validation_out <- confront(comb, ValidationRules)
validation_summary <- summary(validation_out)

# Get per-sample failure matrix
sample_overview <- as.data.frame(validation_out) %>% select(-3) 
sample_overview$sample_id <- paste0("sample", seq(from = 1, to = nrow(baseline_harmonised_output$data)))

sample_overview <- sample_overview %>% pivot_wider(names_from = name, id_cols = sample_id)

sample_overview_export <- sample_overview %>%
  mutate(across(-sample_id, ~ ifelse(.x, "OK", "FAIL")))


fwrite(as.data.frame(validation_summary), paste0(output, "/error_logs/external_validation_logs_summary.txt"), sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
fwrite(sample_overview_export, paste0(output, "/error_logs/external_validation_logs_baseline_per_sample.txt"), sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)

#####################################
# Make Excel exports for error logs #
#####################################

#################################
# Feature coding validation log #
#################################

wb <- createWorkbook()

addWorksheet(wb, "Missing features")
writeData(wb, "Missing features", missing_features)

addWorksheet(wb, "Baseline")
writeData(wb, "Baseline", baseline_harmonised_output$validation_log)

addWorksheet(wb, "Medication")
writeData(wb, "Medication", atc_harmonised_output$validation_log)

addWorksheet(wb, "Procedural")
writeData(wb, "Procedural", procedural_harmonised_output$validation_log)

failStyle1 <- createStyle(fontColour = "#9C0006", bgFill = "#FFC7CE")
failStyle2 <- createStyle(fontColour = "darkgreen", bgFill = "lightgreen")
failStyle3 <- createStyle(fontColour = "darkgreen", bgFill = "orange")
# Create bold style
headerStyle <- createStyle(textDecoration = "bold")

conditionalFormatting(
  wb,
  "Baseline",
  cols = 2:ncol(baseline_harmonised_output$validation_log),
  rows = 2:(nrow(baseline_harmonised_output$validation_log) + 1),
  rule = '=="VALUE_ERROR"',
  style = failStyle1
)

conditionalFormatting(
  wb,
  "Baseline",
  cols = 5,
  rows = 2:(nrow(baseline_harmonised_output$validation_log) + 1),
  rule = '!="VALUE_ERROR"',
  style = failStyle2
)

conditionalFormatting(
  wb,
  "Baseline",
  cols = 5,
  rows = 2:(nrow(baseline_harmonised_output$validation_log) + 1),
  rule = '$I2="Invalid value: precision inoptimal"',
  style = failStyle3
)

conditionalFormatting(
  wb,
  "Procedural",
  cols = 2:ncol(procedural_harmonised_output$validation_log),
  rows = 2:(nrow(procedural_harmonised_output$validation_log) + 1),
  rule = '=="VALUE_ERROR"',
  style = failStyle1
)

conditionalFormatting(
  wb,
  "Procedural",
  cols = 5,
  rows = 2:(nrow(procedural_harmonised_output$validation_log) + 1),
  rule = '!="VALUE_ERROR"',
  style = failStyle2
)


# Add filters
addFilter(
  wb,
  "Baseline",
  row = 1,
  cols = 1:ncol(baseline_harmonised_output$validation_log)
)


# Apply to first row

addStyle(
  wb,
  sheet = "Missing features",
  style = headerStyle,
  rows = 1,
  cols = 1:ncol(missing_features),
  gridExpand = TRUE
)

addStyle(
  wb,
  sheet = "Baseline",
  style = headerStyle,
  rows = 1,
  cols = 1:ncol(baseline_harmonised_output$validation_log),
  gridExpand = TRUE
)

addStyle(
  wb,
  sheet = "Medication",
  style = headerStyle,
  rows = 1,
  cols = 1:ncol(atc_harmonised_output$validation_log),
  gridExpand = TRUE
)

addStyle(
  wb,
  sheet = "Procedural",
  style = headerStyle,
  rows = 1,
  cols = 1:ncol(procedural_harmonised_output$validation_log),
  gridExpand = TRUE
)


saveWorkbook(
  wb,
  paste0(output, "/error_logs_excel/error_logs.xlsx"),
  overwrite = TRUE
)

############################
# External validation logs #
############################

wb <- createWorkbook()

addWorksheet(wb, "Summary")
writeData(wb, "Summary", validation_summary)

addWorksheet(wb, "Per sample")
writeData(wb, "Per sample", sample_overview_export)

failStyle1 <- createStyle(fontColour = "#9C0006", bgFill = "#FFC7CE")
failStyle2 <- createStyle(fontColour = "darkgreen", bgFill = "lightgreen")
failStyle3 <- createStyle(fontColour = "violet", bgFill = "lightblue")


conditionalFormatting(
  wb,
  "Summary",
  cols = 4,
  rows = 2:(nrow(validation_summary) + 1),
  rule = '>0',
  style = failStyle1
)

conditionalFormatting(
  wb,
  "Per sample",
  cols = 2:ncol(sample_overview_export),
  rows = 2:(nrow(sample_overview_export) + 1),
  rule = '=="FAIL"',
  style = failStyle1
)

conditionalFormatting(
  wb,
  "Per sample",
  cols = 2:ncol(sample_overview_export),
  rows = 2:(nrow(sample_overview_export) + 1),
  rule = '=="OK"',
  style = failStyle2
)

conditionalFormatting(
  wb,
  "Per sample",
  cols = 2:ncol(sample_overview_export),
  rows = 2:(nrow(sample_overview_export) + 1),
  rule = '==""',
  style = failStyle3
)
# Create bold style
headerStyle <- createStyle(textDecoration = "bold")

# Apply to first row
addStyle(
  wb,
  sheet = "Summary",
  style = headerStyle,
  rows = 1,
  cols = 1:ncol(validation_summary),
  gridExpand = TRUE
)

addStyle(
  wb,
  sheet = "Per sample",
  style = headerStyle,
  rows = 1,
  cols = 1:ncol(sample_overview),
  gridExpand = TRUE
)


# Add filters
addFilter(
  wb,
  "Per sample",
  row = 1,
  cols = 1:ncol(sample_overview)
)

# Add filters
addFilter(
  wb,
  "Summary",
  row = 1,
  cols = 1:ncol(validation_summary)
)

saveWorkbook(
  wb,
  paste0(output, "/error_logs_excel/external_validation.xlsx"),
  overwrite = TRUE
)


