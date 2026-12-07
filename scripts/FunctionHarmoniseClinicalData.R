library(dplyr)
library(stringr)
library(lubridate)
library(janitor)
library(tidyr)
library(stringr)

#' Function for harmonizing and validating CVDLINK prospective data. Takes the prospective data table in the long format, removes whitespaces, converts dates to common format, tries to fix some formatting errors, and applies data validation based on external feature description table.
#'
#' @param input_data Input data in the wide format.
#' @param definition_table Table with feature definitions and validation rules. Columns: "VARIABLE"/"FEATURE", "Explanation", "CODING (if binary: 0=no, 1=yes)", "CODING FOR MISSING DATA". Under the last column, "CANNOT BE MISSING" can define error when corresponding feature is missing.
#' @param log_file Optional path to log file, containing info about fields that were harmonised or failed validation rules.
#'
#' @returns List with two tables: 1. harmonised and validated prospective data table. Each field that fails corresponding data format validation check is replaced with "VALUE_ERROR". 2. Table with details of failed fields (row number in the original data, original value, details of validation rule)
#' @export
#'
#' @examples
HarmoniseDataTables <- function(input_data, definition_table = NULL, log_file = NULL) {
  #
  if (any(str_detect(colnames(input_data), "ATC_CODE"))) {
    message("Recognized drug usage data, checking the format...")

    atc_harmonised <- ValidateAndReshapeAtc(input_data)

    # -----------------------------
    # EXPORT LOG
    # -----------------------------

    if (!is.null(log_file)) {
      write.table(atc_harmonised$validation_log, log_file, sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
      message(paste("Validation log saved to!"))
    }


    return(list(
      data = atc_harmonised$data,
      validation_log = atc_harmonised$validation_log
    ))

    message("Recognized drug usage data, checking the format...done!")
  } else {
    # else, assume clinical data, using sample definitions file for sanity check

    message("Assuming clinical data, checking the format...")

    if (is.null(definition_table)) {
      stop("Definition rule table is missing, this is required for clinical data!")
    }

    input_cols <- colnames(input_data)

    if (colnames(definition_table)[1] == "FEATURE") {
      colnames(definition_table)[1] <- "VARIABLE"
    }
    def_cols <- definition_table$VARIABLE

    missing_in_input <- setdiff(def_cols, input_cols)
    extra_in_input <- setdiff(input_cols, def_cols)

    if (length(missing_in_input) == 0 & length(extra_in_input) == 0) {
      message("All the columns follow feature definitions")
    } else {
      message("Warning: there are differences between input data and the features in the feature definition table!")
      message(paste("Warning: features missing from the input data are:", missing_in_input))
      if (length(extra_in_input) > 0) {
        message(paste("Warning: features present in input but not in feature definition table are:", extra_in_input))
      }
    }

    if (!(all(input_cols %in% unique(def_cols)) & all(unique(def_cols) %in% input_cols))) {
      message("Warning: there are differences between columns in input data and feature definition table, subsetting!")

      # input_cols <- input_cols[input_cols %in% def_cols]
      # def_cols <- def_cols[def_cols %in% input_cols]
      def_cols <- intersect(input_cols, def_cols)

      input_data <- input_data[, colnames(input_data) %in% def_cols]
      definition_table <- definition_table[definition_table$VARIABLE %in% def_cols, ]
    }


    if (!all(input_cols == unique(def_cols))) {
      data <- input_data[, def_cols, drop = FALSE]
      message("Input data columns were reordered to match feature definition table.")
    } else {
      message("Input data columns are already in the same order as features in feature definition table.")
    }

    data <- input_data %>% mutate(across(everything(), as.character))

    validation_log <- data.frame(
      row_in_original_data = integer(),
      feature = character(),
      cleaned_feature_name = character(),
      original_value = character(),
      harmonised_value = character(),
      explanation = character(),
      allowed_coding = character(),
      missing_values_coding = character(),
      warning = character(),
      stringsAsFactors = FALSE
    )

    error_tracker <- list()

    for (i in seq_len(nrow(definition_table))) {
      var_name <- definition_table$VARIABLE[i]
      coding <- trimws(as.character(definition_table$`CODING (if binary: 0=no, 1=yes)`[i]))
      missing_code <- trimws(as.character(definition_table$`CODING FOR MISSING DATA`[i]))
      explanation <- as.character(definition_table$Explanation[i])

      # derive accuracy of continues values, if specified under explanation
      accuracy <- NA
      if (!is.na(explanation) & str_detect(explanation, pattern = "accuracy|digits|decimal|decimals")) {
        if (str_detect(explanation, pattern = "one")) {
          accuracy <- 1
        } else if (str_detect(explanation, pattern = "two")) {
          accuracy <- 2
        }
      }


      x <- trimws(data[[var_name]])
      original_x <- x

      # -----------------------------
      # HANDLE CUSTOM MISSING CODES
      # -----------------------------

      # Add additional missing value formats:

      is_invalid_na_format <- x %in% c("N.A.", "N.A")

      x[x == "N.A."] <- NA
      x[x == "N.A"] <- NA

      if (any(is_invalid_na_format)) {
        validation_log <- rbind(
          validation_log,
          data.frame(
            row_in_original_data = which(is_invalid_na_format),
            feature = var_name,
            cleaned_feature_name = make_clean_names(var_name),
            original_value = original_x[is_invalid_na_format],
            harmonised_value = NA,
            explanation = explanation,
            allowed_coding = coding,
            missing_values_coding = missing_code,
            warning = "Invalid NA format: harmonised",
            stringsAsFactors = FALSE
          )
        )
      }

      if (!is.na(missing_code) && missing_code != "" && missing_code != "CANNOT BE MISSING") {
        x[x == missing_code] <- NA
      }

      # -----------------------------
      # DATE HANDLING
      # -----------------------------

      if (!is.na(coding) && str_detect(coding, "DD\\.MM\\.YYYY")) {
        x_clean <- suppressWarnings(HarmoniseDate(x))

        is_missing_input <- is.na(x) | x == ""
        is_invalid_date <- is.na(x_clean) & !is_missing_input
        is_harmonised_date <- x != as.character(x_clean)
        is_harmonised_date[is.na(is_harmonised_date)] <- FALSE

        # Invalid date format
        if (any(is_invalid_date)) {
          validation_log <- rbind(
            validation_log,
            data.frame(
              row_in_original_data = which(is_invalid_date),
              feature = var_name,
              cleaned_feature_name = make_clean_names(var_name),
              original_value = original_x[is_invalid_date],
              harmonised_value = "VALUE_ERROR",
              explanation = explanation,
              allowed_coding = coding,
              missing_values_coding = missing_code,
              warning = "Invalid date format: replaced with VALUE_ERROR",
              stringsAsFactors = FALSE
            )
          )
        }


        # Harmonised date
        if (any(is_harmonised_date)) {
          validation_log <- rbind(
            validation_log,
            data.frame(
              row_in_original_data = which(is_harmonised_date),
              feature = var_name,
              cleaned_feature_name = make_clean_names(var_name),
              original_value = original_x[is_harmonised_date],
              harmonised_value = as.character(x_clean[is_harmonised_date]),
              explanation = explanation,
              allowed_coding = coding,
              missing_values_coding = missing_code,
              warning = "Invalid date format: harmonised",
              stringsAsFactors = FALSE
            )
          )
        }

        x[is_invalid_date] <- "VALUE_ERROR"

        # Missing not allowed
        if (!is.na(missing_code) && missing_code == "CANNOT BE MISSING") {
          if (any(is_missing_input)) {
            validation_log <- rbind(
              validation_log,
              data.frame(
                row_in_original_data = which(is_missing_input),
                feature = var_name,
                cleaned_feature_name = make_clean_names(var_name),
                original_value = original_x[is_missing_input],
                harmonised_value = "VALUE_ERROR",
                explanation = explanation,
                allowed_coding = "CANNOT BE MISSING",
                missing_values_coding = missing_code,
                warning = "Missing not allowed: replaced with VALUE_ERROR",
                stringsAsFactors = FALSE
              )
            )
          }
          x[is_missing_input] <- "VALUE_ERROR"
        }

        # Final output (preserve VALUE_ERROR, keep true NA)
        final_x <- ifelse(
          x == "VALUE_ERROR",
          "VALUE_ERROR",
          ifelse(is_missing_input, NA, as.character(x_clean))
        )

        data[[var_name]] <- final_x
        error_tracker[[var_name]] <- sum(final_x == "VALUE_ERROR", na.rm = TRUE)

        next
      }


      # -----------------------------
      # GENERAL VALIDATION
      # -----------------------------

      invalid_idx <- rep(FALSE, length(x))

      # Continuous
      if (!is.na(coding) && str_detect(coding, "^\\d+\\.?\\d*-\\d+\\.?\\d*$")) {
        bounds <- as.numeric(str_split(coding, "-", simplify = TRUE))

        # All that is already NA should be treated as NA
        # Everything that was not NA but is converted to NA is VALUE_ERROR

        num_x <- suppressWarnings(as.numeric(x))

        num_x_converted <- ifelse(
          is.na(x),
          NA,
          ifelse(
            is.na(num_x),
            "wrong_format",
            num_x
          )
        )

        # count decimals
        decimal_count <- ifelse(
          is.na(num_x_converted) | !str_detect(num_x_converted, "\\."),
          0,
          str_length(str_extract(num_x_converted, "(?<=\\.)[0-9]+"))
        )

        
     
        # Rows where contnuous value is out of range
        invalid_idx <- (!is.na(num_x) & ((as.numeric(num_x) < bounds[1] | as.numeric(num_x) > bounds[2]))) | (!is.na(num_x) & num_x_converted == "wrong_format") | (!is.na(num_x_converted) & num_x_converted == "wrong_format")
        # Flag rows where precision of continuous value is not as high as required
        precision_errors <- (!is.na(num_x) & !is.na(accuracy) & !is.na(decimal_count) & decimal_count < accuracy) & !invalid_idx

        if (any(precision_errors)) {
          validation_log <- rbind(
            validation_log,
            data.frame(
              row_in_original_data = which(precision_errors),
              feature = var_name,
              cleaned_feature_name = make_clean_names(var_name),
              original_value = x[precision_errors],
              harmonised_value = x[precision_errors],
              explanation = explanation,
              allowed_coding = coding,
              missing_values_coding = missing_code,
              warning = "Invalid value: precision inoptimal",
              stringsAsFactors = FALSE
            )
          )
        }
        
        # Categorical
      } else if (!is.na(coding) && str_detect(coding, ",")) {
        allowed <- str_trim(unlist(str_split(coding, ",")))
        invalid_idx <- !(x %in% allowed | is.na(x) | x == "")

        # Letters only
      } else if (!is.na(coding) && str_detect(tolower(coding), "letter")) {
        invalid_idx <- !str_detect(x, "^[A-Za-z]+$") & !(is.na(x) | x == "")
      } else if (!is.na(coding) && str_detect(tolower(coding), "text")) {
        # if text required, check if value is not integer or number
        invalid_idx <- (suppressWarnings(as.numeric(x)) %in% seq(from = 0, to = 1000, by = 1)) | !is.na(suppressWarnings(as.numeric(x))) & !(is.na(x) | x == "")
      }

      # ICD rules
      if (var_name == "Primary_DG") {
        # Force all character to upper and replace any commas with dots
        x_harmonised <- str_to_upper(x) %>%
          str_replace(",", ".") %>%
          str_replace_all("\\s+", "")
        is_harmonised_icd <- x != as.character(x_harmonised)
        is_harmonised_icd[is.na(is_harmonised_icd)] <- FALSE

        invalid_idx <- !str_detect(x_harmonised, "^[A-Z][0-9]{2}\\.[0-9]+$") & !(is.na(x) | x == "")

        if (any(invalid_idx)) {
          is_harmonised_icd[invalid_idx] <- FALSE
          x[invalid_idx] <- "VALUE_ERROR"
        }

        if (any(is_harmonised_icd)) {
          validation_log <- rbind(
            validation_log,
            data.frame(
              row_in_original_data = which(is_harmonised_icd),
              feature = var_name,
              cleaned_feature_name = make_clean_names(var_name),
              original_value = x[is_harmonised_icd],
              harmonised_value = as.character(x_harmonised[is_harmonised_icd]),
              explanation = explanation,
              allowed_coding = coding,
              missing_values_coding = missing_code,
              warning = "Invalid ICD-10 format: harmonised",
              stringsAsFactors = FALSE
            )
          )
          
          x[is_harmonised_icd] <- x_harmonised[is_harmonised_icd]
          
        }
      } else if (var_name %in% c("Secondary_DG", "Tertiary_DG")) {
        x_harmonised <- str_to_upper(x) %>%
          str_replace(",", ".") %>%
          str_replace_all("\\s+", "")
        is_harmonised_icd <- x != as.character(x_harmonised)
        is_harmonised_icd[is.na(is_harmonised_icd)] <- FALSE

        invalid_idx <- !(str_detect(x_harmonised, "^[A-Z][0-9]{2}$") | str_detect(x_harmonised, "^[A-Z][0-9]{2}\\.")) & !(is.na(x) | x == "")
        imprecise_idx <- !str_detect(x_harmonised, "^[A-Z][0-9]{2}\\.[0-9]{2,}$") & !(is.na(x) | x == "") & !invalid_idx

        if (any(invalid_idx)) {
          is_harmonised_icd[invalid_idx] <- FALSE
          x[invalid_idx] <- "VALUE_ERROR"
        }

        if (any(is_harmonised_icd)) {
          validation_log <- rbind(
            validation_log,
            data.frame(
              row_in_original_data = which(is_harmonised_icd),
              feature = var_name,
              cleaned_feature_name = make_clean_names(var_name),
              original_value = x[is_harmonised_icd],
              harmonised_value = as.character(x_harmonised[is_harmonised_icd]),
              explanation = explanation,
              allowed_coding = coding,
              missing_values_coding = missing_code,
              warning = "Invalid ICD-10 format: harmonised",
              stringsAsFactors = FALSE
            )
          )
          x[is_harmonised_icd] <- x_harmonised[is_harmonised_icd]
          
        }
          if (any(imprecise_idx)) {
            validation_log <- rbind(
              validation_log,
              data.frame(
                row_in_original_data = which(imprecise_idx),
                feature = var_name,
                cleaned_feature_name = make_clean_names(var_name),
                original_value = x[imprecise_idx],
                harmonised_value = as.character(x_harmonised[imprecise_idx]),
                explanation = explanation,
                allowed_coding = coding,
                missing_values_coding = missing_code,
                warning = "Invalid value: precision inoptimal",
                stringsAsFactors = FALSE
              )
            )
          }
      }

      # -----------------------------
      # LOG ERRORS
      # -----------------------------

      
      if (any(invalid_idx)) {
        validation_log <- rbind(
          validation_log,
          data.frame(
            row_in_original_data = which(invalid_idx),
            feature = var_name,
            cleaned_feature_name = make_clean_names(var_name),
            original_value = original_x[invalid_idx],
            harmonised_value = "VALUE_ERROR",
            explanation = explanation,
            allowed_coding = coding,
            missing_values_coding = missing_code,
            warning = "Invalid value: replaced with VALUE_ERROR",
            stringsAsFactors = FALSE
          )
        )
      }

      x[invalid_idx] <- "VALUE_ERROR"

      # Missing not allowed
      if (!is.na(missing_code) && missing_code == "CANNOT BE MISSING") {
        missing_idx <- is.na(x) | x == ""

        if (any(missing_idx)) {
          validation_log <- rbind(
            validation_log,
            data.frame(
              row_in_original_data = which(missing_idx),
              feature = var_name,
              cleaned_feature_name = make_clean_names(var_name),
              original_value = original_x[missing_idx],
              harmonised_value = "VALUE_ERROR",
              explanation = explanation,
              allowed_coding = "CANNOT BE MISSING",
              missing_values_coding = missing_code,
              warning = "Missing not allowed: replaced with VALUE_ERROR",
              stringsAsFactors = FALSE
            )
          )
        }

        x[missing_idx] <- "VALUE_ERROR"
      }

      data[[var_name]] <- x
      error_tracker[[var_name]] <- sum(x == "VALUE_ERROR", na.rm = TRUE)
    }

    # -----------------------------
    # SUMMARY
    # -----------------------------

    error_counts <- sort(unlist(error_tracker), decreasing = TRUE)
    total_errors <- sum(error_counts)

    message("Harmonisation complete!\n")
    message(paste("Total harmonised fields:", nrow(validation_log[validation_log$harmonised_value != "VALUE_ERROR", ])), "\n")

    message(paste("Total VALUE_ERRORs:", total_errors))

    error_counts <- error_counts[error_counts > 0]

    if (length(error_counts) > 0) {
      message("\nVALUE_ERRORs per feature:")

      max_name_length <- max(nchar(names(error_counts)))

      for (i in seq_along(error_counts)) {
        message(sprintf(
          "%-*s : %s",
          max_name_length,
          names(error_counts)[i],
          error_counts[i]
        ))
      }
    }


    message("\n")

    # -----------------------------
    # EXPORT LOG
    # -----------------------------

    # sort validation log
    validation_log <- validation_log[order(validation_log$warning), ]
    validation_log$row_in_original_data <- paste0("sample", validation_log$row_in_original_data)
    colnames(validation_log)[1] <- "sample_id"

    if (!is.null(log_file)) {
      write.table(validation_log, log_file, sep = "\t", quote = FALSE, na = "NA", row.names = FALSE)
      message(paste("Validation log saved!"))
    }

    # Fix column names
    data <- clean_names(data)

    message("\nAssuming clinical data, checking the format...done!")

    # Convert columns without any text records to numeric
    data_clean <- data %>%
      mutate(across(
        where(~ is.character(.x) &&
          !any(.x == "VALUE_ERRORS", na.rm = TRUE) &&
          all(grepl("^[-+]?[0-9]*\\.?[0-9]+$", .x[!is.na(.x)]))),
        as.numeric
      ))

    # Add generated sample ids to the output file
    data_clean$sample_id <- paste0("sample", seq(from = 1, to = nrow(data_clean)))
    data_clean <- data_clean[, c(ncol(data_clean), 1:(ncol(data_clean) - 1))]

    message(paste(nrow(data_clean), "samples in the harmonised dataset."))

    return(list(
      data = data_clean,
      missing_features = missing_in_input,
      extra_features = extra_in_input,
      validation_log = validation_log
    ))
  }
}

#' Helper function for harmonising various input date formats. Takes the input dates and tries to derive standard date format from that. Rounds all the times to one minute precision.
#'
#' @param date Vector with date and/or date-time values.
#'
#' @returns Vector with dates in harmonised date format.
#' @export
#'
#' @examples
HarmoniseDate <- function(date) {
  date[date %in% c(0:3)] <- NA

  temp_date <- parse_date_time(date, orders = c("dmy HM", "dmy"))
  temp_date2 <- as.Date(as.numeric(date[is.na(temp_date)]), origin = "1899-12-30")

  cleaned_date <- temp_date
  cleaned_date[is.na(temp_date)] <- temp_date2

  cleaned_date <- round_date(cleaned_date, "minute")

  return(cleaned_date)
}

#' Helper function for converting long-format medication data to analysable wide format.
#'
#' @param df Medication data.frame in long format.
#'
#' @returns Medication data.frame in wide format.
#' @export
#'
#' @examples
ValidateAndReshapeAtc <- function(df) {
  # -----------------------------
  # INIT LOG
  # -----------------------------
  validation_log <- data.frame(
    sample_id = character(),
    patient = character(),
    ATC_CODE = character(),
    issue = character(),
    action = character(),
    stringsAsFactors = FALSE
  )

  # -----------------------------
  # 1. COLUMN NAME CHECK
  # -----------------------------
  required_cols <- c("patient", "ATC_CODE", "DAILY_DOSE", "WEEKLY_DOSE", "MONTHLY_DOSE", "OTHER_DOSE")

  missing_cols <- setdiff(required_cols, colnames(df))
  extra_cols <- setdiff(colnames(df), required_cols)

  if (length(missing_cols) > 0) {
    stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
  }

  if (length(extra_cols) > 0) {
    warning(paste("Extra columns detected:", paste(extra_cols, collapse = ", ")))
  }

  # -----------------------------
  # 2. ATC FORMAT CHECK
  # -----------------------------
  atc_pattern <- "^[A-Z][0-9]{2}[A-Z]{2}[0-9]{2}$"

  invalid_atc_idx <- !str_detect(df$ATC_CODE, atc_pattern) & !is.na(df$ATC_CODE)
  valid_atc_idx <- str_detect(df$ATC_CODE, atc_pattern)

  if (any(invalid_atc_idx)) {
    validation_log <- rbind(
      validation_log,
      data.frame(
        sample_id = paste0("sample", which(invalid_atc_idx)),
        patient = df$patient[invalid_atc_idx],
        ATC_CODE = df$ATC_CODE[invalid_atc_idx],
        issue = "INVALID_ATC_CODE",
        action = "Removed from data",
        stringsAsFactors = FALSE
      )
    )
  }

  # -----------------------------
  # 3. DOSE NUMERIC CHECK
  # -----------------------------
  dose_cols <- c("DAILY_DOSE", "WEEKLY_DOSE", "MONTHLY_DOSE", "OTHER_DOSE")

  for (col in dose_cols) {
    values <- df[[col]]
    invalid_idx <- !is.na(values) & !suppressWarnings(!is.na(as.numeric(values)))

    if (any(invalid_idx)) {
      validation_log <- rbind(
        validation_log,
        data.frame(
          sample_id = paste0("sample", which(invalid_idx)),
          patient = df$patient[invalid_idx],
          ATC_CODE = df$ATC_CODE[invalid_idx],
          issue = paste0("INVALID_NUMERIC_", col),
          action = "Replaced with VALUE_ERROR",
          stringsAsFactors = FALSE
        )
      )

      # Replace invalid values
      df[[col]][invalid_idx] <- "VALUE_ERROR"
    }
  }

  # -----------------------------
  # 4. DOSE PRESENCE CHECK
  # -----------------------------

  total_dose <- rowSums(df[, c("DAILY_DOSE", "WEEKLY_DOSE", "MONTHLY_DOSE", "OTHER_DOSE")], na.rm = TRUE)

  failing <- df[total_dose == 0, ]



  if (length(total_dose[total_dose == 0]) > 0) {
    
    # Replace invalid values
    df$DAILY_DOSE <- as.character(df$DAILY_DOSE)
    df$WEEKLY_DOSE <- as.character(df$WEEKLY_DOSE)
    df$MONTHLY_DOSE <- as.character(df$MONTHLY_DOSE)
    df$OTHER_DOSE <- as.character(df$OTHER_DOSE)

    df[total_dose == 0, 3:6] <- "VALUE_ERROR"
    
    failing$sample_id <- paste0("sample", str_remove(failing$patient, "Sample"))
    
    # Write to validation log
    validation_log <- rbind(
      validation_log,
      data.frame(
        sample_id = failing$sample_id,
        patient = failing$patient,
        ATC_CODE = failing$ATC_CODE,
        issue = "No dosage data",
        action = "Replaced with VALUE_ERROR",
        stringsAsFactors = FALSE
      )
    )
  }
  # -----------------------------
  # 5. DUPLICATE CHECK
  # -----------------------------
  df <- df %>% mutate(row_nr = row_number())

  dup_rows <- df %>%
    group_by(patient, ATC_CODE) %>%
    filter(n() > 1)

  if (nrow(dup_rows) > 0) {
    validation_log <- rbind(
      validation_log,
      data.frame(
        sample_id = paste0("sample", dup_rows$row_nr),
        patient = dup_rows$patient,
        ATC_CODE = dup_rows$ATC_CODE,
        issue = "DUPLICATE_ATC_CODE",
        action = "Removed aside from first occurence",
        stringsAsFactors = FALSE
      )
    )

    # Keep first occurrence only
    df <- df %>%
      distinct(patient, ATC_CODE, .keep_all = TRUE)
  }

  # Remove helper column
  df <- df %>% select(-row_nr)

  # -----------------------------
  # 6. RESHAPE TO WIDE
  # -----------------------------

  # ATC indicators
  atc_ind <- df %>%
    transmute(patient, atc = ATC_CODE, ind = 1) %>%
    pivot_wider(
      names_from = atc,
      values_from = ind,
      values_fill = 0
    )

  # Dose columns
  dose_wide <- df %>%
    pivot_longer(
      cols = all_of(dose_cols),
      names_to = "dose_type",
      values_to = "value"
    ) %>%
    mutate(colname = paste0(ATC_CODE, "_", dose_type)) %>%
    select(patient, colname, value) %>%
    pivot_wider(
      names_from = colname,
      values_from = value,
      values_fn = function(x) {
        ux <- unique(na.omit(x))
        if (length(ux) == 1) ux else NA
      }
    )

  result <- atc_ind %>%
    left_join(dose_wide, by = "patient")

  # -----------------------------
  # 7. ORDER COLUMNS
  # -----------------------------
  all_cols <- colnames(result)

  atc_pattern <- "^[A-Z][0-9]{2}[A-Z]{2}[0-9]{2}"
  atc_cols <- all_cols[str_detect(all_cols, atc_pattern)]

  base_codes <- atc_cols %>%
    str_extract(atc_pattern) %>%
    unique() %>%
    sort()


  suffix_order <- c("", "_DAILY_DOSE", "_WEEKLY_DOSE", "_MONTHLY_DOSE", "_OTHER_DOSE")

  ordered_cols <- c("patient")

  for (code in base_codes) {
    expected <- paste0(code, suffix_order)
    existing <- expected[expected %in% all_cols]
    ordered_cols <- c(ordered_cols, existing)
  }

  remaining <- setdiff(all_cols, ordered_cols)
  final_cols <- c(ordered_cols, remaining)

  result <- result[, final_cols, drop = FALSE]

  # Remove patient column
  result <- result[, setdiff(colnames(result), "patient"), drop = FALSE]
  validation_log <- validation_log[, setdiff(colnames(validation_log), "patient"), drop = FALSE]

  # Remove columns that do not adhere to ATC pattern
  result <- result[, str_detect(colnames(result), atc_pattern)]

  # Adjust colnames to lowercase letters
  colnames(result) <- colnames(result) %>%
    str_replace("_DAILY_DOSE", "_daily_dose") %>%
    str_replace("_WEEKLY_DOSE", "_weekly_dose") %>%
    str_replace("_MONTHLY_DOSE", "_monthly_dose") %>%
    str_replace("_OTHER_DOSE", "_other_dose")

  # Add generated sample ids to the output file
  result$sample_id <- paste0("sample", seq(from = 1, to = nrow(result)))
  result <- result[, c(ncol(result), 1:(ncol(result) - 1))]

  # -----------------------------
  # OUTPUT
  # -----------------------------
  return(list(
    data = result,
    validation_log = validation_log
  ))
}
