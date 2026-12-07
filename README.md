# Data format harmonisation and validation setup for CVDLINK prospective datasets

This set of scripts is meant to harmonise, quality control and validate the prospective clinical data collected in the CVDLINK project.

## Purpose

Clinical data within the CVDLINK project is collected by clinical personnel using different methods, ranging from hospital IT systems to manual entry in custom Excel sheets. 

Documentation describing how the collected information should be recorded is available, however the exact formats are not always in line with the requested coding. Also, because data is inserted manually, human error is always possible.

The purpose of this setup is to:

1. Convert all prospective datasets to one harmonised format, where all collected data is recorded same way and are analysable by the same analytical tools.
2. Identify and flag potential formatting and encoding errors in the data.
3. Programmatically fix clearly identifiable and unambiguous formatting and data‑encoding errors.
4. Provide an open‑ended framework for performing systematic checks for logical errors and anomalies throughout the data life cycle.

## What does it do

The feature definitions, how the clinical data should be coded has been provided by Prof. Hernesniemi. A few minor errors were identified and corrected. The updated feature definition file is included with this setup and is used as reference for the validation scripts:

`ValidationFiles/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx`

All input data are harmonised into four files, as specified in the feature definitions:

- Baseline data
- Discharge medication data
- Procedural data
- Follow-up data (currently not available and not fully implemented)

#### Harmonisation, QC and validation:

1. The setup checks if all the features that are present in the feature definition file are also present in the input prospective data.
2. The setup verifies that all features are coded according to the specifications in the feature definition file using the following fields of the feature definition table:
    - `CODING (if binary: 0=no, 1=yes)`
    - `CODING FOR MISSING DATA`
    - `Explanation`
    
    This includes checking:
    - Allowed values
    - Coding of the missing data
    - Whether missing data is allowed for given feature
    - Required measurement precision for continuous variables (e.g. `0-1 (two digits decimal accuracy, for example 0.80)`).
    - Whether the information is collected with appropriate precision.  E.g. if reported ICD-10 code is precise enough (`Primary diagnosis in ICD-10 format (one decimals at least). Example I25.1 or I21.01`)
3. Variables are reordered to match the variable order in the feature definition file.
4. All date and date‑time fields are harmonised to a uniform format to counter Excel automatic formatting issues.
5. For problematic records, the setup attempts automatic correction where safe and unambiguous (e.g. i25,11 → I25.11).
6. All encodings of missing values are harmonised to NA.
7. Variable names are cleaned to a machine‑readable format (lowercase, snake_case, no special characters): E.g. `Global Longitudinal Strain (GLS) (%)` -> `global_longitudinal_strain_gls_percent`
8. Discharge medication ATC‑10 codes are validated against ATC‑10 naming convention format.
9. Discharge medication data are converted to wide format:
    - One patient per row
    - Alphabetically ordered ATC codes as columns
    - Daily, weekly, monthly, and other dosage columns for each ATC code
    - Chekced if dosage information is available for each medication
10. Harmonised data are written as tab‑separated .txt files. Non‑conforming values are marked as VALUE_ERROR.
11. Detailed harmonisation logs are generated, including sample IDs and original values.
12. Data are validated against an extensible external validation rule database:
    - Logical consistency checks (e.g. enrollment date after date of birth)
    - Anomaly detection (e.g. unrealistic age or height)
    - The current rule set (~3 rules) is stored in: `ValidationFiles/ValidationRulesProspectiveData.yaml`. 
    - This database is intended to be expanded over time

## Setup

This setup assumes the user has **R**, **RStudio**, **required R packages**, and **UNIX bash** installed. Containerisation and integration into the CVDLINK infrastructure may be considered in the future.

### Install R

https://cran.r-project.org/

Select the appropriate version for your operating system and follow the installation instructions.

### Install RStudio

https://posit.co/download/rstudio-desktop

### Install Required R Packages

1. Open RStudio
2. Run the following command in the R console:

```r
install.packages(c(
  "tidyverse",
  "janitor",
  "lubridate",
  "readxl",
  "data.table",
  "openxlsx",
  "argparse"
))
```

### UNIX bash terminal

If you are working on Mac OS, UNIX or Linux computer, then this should already work. You should open the Rstudio menu `Tools->Global Options-Terminal` and set `New terminals open with: Bash`.

If you are working on Windows, then you would need UNIX terminal for running the bash scripts below. It is possible to have it if you have installed git for Windows (https://gitforwindows.org/) or 
Windows Subsystem for Linux (https://learn.microsoft.com/en-us/windows/wsl/install). Then in Rstudio menu `Tools->Global Options-Terminal` needs to be configured to use UNIX commands in the Terminal.

Consult the support contact, if help is needed for setup.

## Performing data harmonisation and validation

### 1. Download the setup

### 2. In the Rstudio terminal navigate to scripts folder:

`cd data_validation_setup/scripts`

### 3. Configure harmonisation and validation script

Open the command template `run_harmonisation_template.sh` in the text editor and edit it.

```bash
#!/usr/bin/env Rscript

workdir="[Full path to your work directory: the folder resulting from unzipping the input]"
dataset_name="[Name of your dataset: IMSP/UMFCD/TAUH/HYMC]"
input_path="[Full path to your original unharmonised input file or folder with multiple input files]"

Rscript HarmoniseDataset.R \
  --workdir ${workdir} \
  --dataset ${dataset_name} \
  --input ${input_path} \
  --output "../output/" \
  --feature_definition_table "../ValidationFiles/Prospective_study_1_variable_definitions__complete_list_050625_errors_fixed_25032026.xlsx" \
  --validation_rule_database "../ValidationFiles/ValidationRulesProspectiveData.yaml"
  
```

Rename: `run_harmonisation.sh`

### 4. Run the harmonisation and validation script

```
sh run_harmonisation.sh
```

This runs harmonisation and data validation steps, and writes the results into the `output` folder under your work directory, into three sub-folders:

- `error_logs`

  This contains several files with error logs in text format:

  - `1_baseline_error_log.txt`: file with error logs, baseline data
  - `2_dischargemed_error_log.txt`: file with error logs, discharge medication data
  - `3_procedural_error_log.txt`: file with error logs, discharge medication data
  - `external_validation_logs_baseline_summary.txt`: summary file about the results of the validation against external validation rule database.
  - `external_validation_logs_baseline_per_sample.txt`: per-sample matrix of the validation against external validation rule database

- `error_logs_excel`

  This contains the same info in Excel format:

  - `error_logs.xlsx`: excel file with error logs, each data file (baseline, discharge medication, procedural) in separate sheet.
  - `external_validation_baseline.xlsx`: excel file with external validation logs for baseline data, first sheet summary, second per-sample validation matrix.

- `harmonised_data`

Folder with harmonised data files in tab-separated `.txt` format. Fields that were in incorrect format are present as `VALUE_ERROR`.  

### 5. Identify and fix problematic records, fields, and samples

1. Check `error_logs.xlsx`.

- The first sheet, `Missing features`, lists which features are missing from each data file.
- The remaining sheets highlight fields from the original data that were either:
  - Successfully harmonised into the correct format (shown in green under the harmonise_value column), or
  - In an incorrect format and replaced with `VALUE_ERROR` (shown in red).

2. Review the `Missing features` sheet to identify absent features and, where possible, add them to the original dataset. If a feature is already present, ensure that its name in your input data matches the corresponding name in the feature definition table.
3. For each subsequent sheet, review all rows where harmonisation was attempted. Compare these entries with your original data to confirm that the harmonisation was performed correctly.
4. Review all fields marked as `VALUE_ERROR`. Return to the original data and fix the values where the correct value can be confidently determined.

If fixing is not feasible, consider whether the sample should be removed or if the field should be replaced with NA. When in doubt, consult the relevant CVDLINK partners.

### 6. Re-run the harmonisation and validation script 

If you saved the fixed input data to new file(s), remember to update input name in the harmonisation script.

```
sh run_harmonisation.sh
```

### 7. Confirm fixes

Check again `error_logs.xlsx`. Repeat Steps 4–7 until no `VALUE_ERROR` entries remain.

### 8. Review external validation rules

1. Open and examine the first and second sheets of `external_validation_baseline.xlsx`.
2. Go to the Summary tab:
   - If any rows contain values other than 0 in the fails column, at least one sample has failed that validation check.
   - If any rows show TRUE under the error or warning columns, the validation rule has not been fully implemented.
   - Validation rule names are generally self-explanatory. For detailed definitions, refer to `ValidationFiles/ValidationRulesProspectiveData.yaml`.
3. To identify which samples failed specific rules:
   - Use the Per sample tab.
   - Apply Excel filters to each column to locate entries marked as FAIL (highlighted in red).
   - Trace these samples back to the original dataset to determine the cause of failure and correct it where possible.
   - If correction is not feasible, decide whether the sample should be removed or if the problematic field(s) should be replaced with NA.
   - When uncertain, consult the relevant CVDLINK partners.

### 9. Rerun the harmonisation and validation script

```
sh run_harmonisation.sh
```

### 10. Confirm fixes

Review again the first and second sheet of `external_validation_baseline.xlsx`. 

A successful validation run means:

  - fails = 0 for all rules
  - no TRUE values under error or warning

**Now you have cleaned, harmonised and validated the data for future use!**

### 11. Update the validation rule database

Consider expanding the external validation rule database (`ValidationFiles/ValidationRulesProspectiveData.yaml`) with relevant sanity checks. 
Re-run the harmonisation and data correction steps each time the source data are updated or new validation rules are introduced.

### Support

Contact: urmo.vosa at ut.ee
