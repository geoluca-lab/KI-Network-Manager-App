# ===================================================
# INPUT VALIDATION FUNCTIONS
# ===================================================
# Purpose:
# This file contains all validation checks required before running
# the KI pipeline. The goal is to ensure that:
#
# - required datasets are present
# - required variables exist
# - configuration parameters are valid
# - common data problems are detected early
#
# These checks prevent the main pipeline from failing halfway
# through execution and provide clear messages to the user.
# ===================================================


library(dplyr)


# ---------------------------------------------------
# 1. Check that an object is a valid data frame
# ---------------------------------------------------
# This function ensures that an input object exists
# and is a data frame.
#
# Unlike other inputs, the Master List is allowed to
# have zero rows, as long as it still has the required
# column structure.

assert_data_frame_ML <- function(x, object_name) {

  if (is.null(x) || !is.data.frame(x)) {
    stop(
      sprintf("'%s' must be a data frame.", object_name),
      call. = FALSE
    )
  }
}


# ---------------------------------------------------
# 2. Check that an object is a non-empty data frame
# ---------------------------------------------------
# This function is used for inputs that must contain
# at least one row, such as KI profile datasets or
# dictionaries.

assert_data_frame <- function(x, object_name) {

  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0) {
    stop(
      sprintf("'%s' must be a non-empty data frame.", object_name),
      call. = FALSE
    )
  }
}


# ---------------------------------------------------
# 3. Check that required columns exist
# ---------------------------------------------------
# Many parts of the pipeline rely on specific variable names.
# This function verifies that the required variables are present.
#
# If any variable is missing, the pipeline stops immediately.

assert_required_columns <- function(df, required_cols, object_name) {

  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "Missing required column(s) in ", object_name, ":\n\n",
        paste(missing_cols, collapse = "\n"),
        "\n\nPlease check the input file structure."
      ),
      call. = FALSE
    )
  }
}


# ---------------------------------------------------
# 4. Check minimum Master List structure
# ---------------------------------------------------
# An empty Master List is allowed, but it must still
# contain the columns needed by the pipeline.
#
# This prevents later failures when the pipeline tries
# to filter, update, summarise, or export the ML.

assert_minimum_ml_structure <- function(ML) {

  required_ml_cols <- c(
    "ki_id",
    "ki_phone_1",
    "ki_sector_info",
    "ki_last_contact",
    "ki_history",
    "ki_assessment_enu"
  )

  missing_cols <- setdiff(required_ml_cols, names(ML))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "The KI Database is missing required column(s):\n\n",
        paste(missing_cols, collapse = "\n"),
        "\n\nIf this is the first time you use the system, please use the empty KI Database template provided in the Starting Package."
      ),
      call. = FALSE
    )
  }
}


# ---------------------------------------------------
# 5. Validate workflow type
# ---------------------------------------------------
# The pipeline supports two workflows:
#
# - "template"       : KI dataset already using the standard structure
# - "unharmonised"   : external dataset that must first be mapped
#
# This function ensures that the selected workflow is valid.

assert_valid_workflow <- function(workflow) {

  valid_workflows <- c("template", "unharmonised")

  if (length(workflow) != 1 || !workflow %in% valid_workflows) {
    stop(
      paste0(
        "'workflow' must be one of: ",
        paste(valid_workflows, collapse = ", ")
      ),
      call. = FALSE
    )
  }
}


# ---------------------------------------------------
# 6. Validate data collection cycle
# ---------------------------------------------------
# The pipeline requires the current data collection cycle.
# This value is used to initialise KI history and should
# always be provided by the user through the app.
#
# This function ensures that the value exists and is not empty.

assert_data_collection_cycle <- function(data_collection_cycle) {

  if (
    length(data_collection_cycle) == 0 ||
    all(is.na(data_collection_cycle)) ||
    all(trimws(data_collection_cycle) == "")
  ) {
    stop(
      "DATA COLLECTION CYCLE has to be filled with the current cycle of data collection.",
      call. = FALSE
    )
  }
}


# ---------------------------------------------------
# 7. Detect UUID-like column
# ---------------------------------------------------
# Search for a UUID-like column using a priority list
# of expected names.
#
# Returns:
# - the detected column name if found
# - NA_character_ if no UUID-like column exists

detect_uuid_column <- function(df) {

  uuid_priority <- c("_uuid", "X_uuid", "uuid", "_index", "index")

  uuid_column <- uuid_priority[
    uuid_priority %in% names(df)
  ][1]

  if (length(uuid_column) == 0) {
    return(NA_character_)
  }

  uuid_column
}


# ---------------------------------------------------
# 8. Check duplicate KI identifiers
# ---------------------------------------------------
# Duplicate KI IDs are not necessarily fatal but should
# be flagged because they may indicate a data issue.
#
# This function generates a warning listing duplicate IDs.

check_duplicate_ki_id <- function(df, object_name) {

  if (!"ki_id" %in% names(df)) return(NULL)

  dup_ids <- df$ki_id[duplicated(df$ki_id) & !is.na(df$ki_id)]
  dup_ids <- unique(dup_ids)

  if (length(dup_ids) > 0) {
    warning(
      paste0(
        "Duplicate ki_id values found in ", object_name, ":\n\n",
        paste(head(dup_ids, 10), collapse = "\n"),
        if (length(dup_ids) > 10) "\n..." else ""
      ),
      call. = FALSE
    )
  }
}





# ---------------------------------------------------
# 10. Validate sector values in ki_sector_info
# ---------------------------------------------------
# This function checks whether values found in ki_sector_info
# match the controlled list of expected sectors.
#
# Because one KI can belong to multiple sectors, the field is
# treated as a multi-value text field. Values are split using
# common separators.
#
# Returns:
# - NULL if no issue is found
# - a character vector of unknown sector values otherwise

validate_sector_values <- function(df, sector_vector = app_sectors) {

  if (!"ki_sector_info" %in% names(df)) {
    return(NULL)
  }

  sector_values <- df$ki_sector_info
  sector_values <- sector_values[!is.na(sector_values) & trimws(sector_values) != ""]

  if (length(sector_values) == 0) {
    return(NULL)
  }

  split_values <- unlist(
    strsplit(
      sector_values,
      "\\s*[,;+|/]\\s*"
    )
  )

  split_values <- trimws(tolower(split_values))
  split_values <- split_values[split_values != ""]
  split_values <- unique(split_values)

  unknown_values <- setdiff(split_values, tolower(sector_vector))

  if (length(unknown_values) == 0) {
    return(NULL)
  }

  sort(unknown_values)
}
# ---------------------------------------------------
# 10. Main validation function
# ---------------------------------------------------
# This function orchestrates all validation checks before running
# the pipeline. It verifies that inputs match the selected workflow.
#
# It returns a list containing validation messages, warnings,
# and metadata that can be displayed in the application.

validate_inputs <- function(
    ML,
    ki_profile = NULL,
    dictionary = NULL,
    workflow,
    data_collection_cycle = NULL
) {

  messages <- character()
  warnings <- character()
  uuid_column <- NA_character_

  # -----------------------------------------------
  # General checks
  # -----------------------------------------------

  assert_valid_workflow(workflow)
  assert_data_frame_ML(ML, "ML")
  assert_minimum_ml_structure(ML)
  assert_data_collection_cycle(data_collection_cycle)

  messages <- c(
    messages,
    paste0("[V1] Workflow selected: ", workflow),
    paste0("[V2] Master List loaded successfully (", nrow(ML), " rows)."),
    paste0("[V3] Data collection cycle provided: ", data_collection_cycle)
  )


  # -----------------------------------------------
  # Validation for TEMPLATE workflow
  # -----------------------------------------------

  if (workflow == "template") {

    assert_data_frame(ki_profile, "ki_profile")

    assert_required_columns(
      ki_profile,
      c("ki_id", "ki_phone_1", "ki_last_contact"),
      "ki_profile"
    )

    check_duplicate_ki_id(ki_profile, "ki_profile")

    uuid_column <- detect_uuid_column(ki_profile)

    if (is.na(uuid_column)) {
      stop(
        paste0(
          "No UUID column found in ki_profile.\n\n",
          "Expected one of the following columns:\n",
          "_uuid, X_uuid, uuid, _index, index"
        ),
        call. = FALSE
      )
    }

    messages <- c(
      messages,
      paste0("[V4] Template dataset loaded successfully (", nrow(ki_profile), " rows)."),
      paste0("[V5] UUID column detected in ki_profile: ", uuid_column)
    )
  }


  # -----------------------------------------------
  # Validation for UNHARMONISED workflow
  # -----------------------------------------------

  if (workflow == "unharmonised") {

    assert_data_frame(ki_profile, "df_to_harmonise")
    assert_data_frame(dictionary, "dictionary")

    assert_required_columns(
      dictionary,
      c("Standard_column_name", "Equivalent1"),
      "dictionary"
    )

    uuid_column <- detect_uuid_column(ki_profile)

    if (is.na(uuid_column)) {
      stop(
        paste0(
          "No UUID column found in the uploaded unharmonised dataset.\n\n",
          "Expected one of the following columns:\n",
          "_uuid, X_uuid, uuid, _index, index"
        ),
        call. = FALSE
      )
    }

    messages <- c(
      messages,
      paste0("[V4] Unharmonised dataset loaded successfully (", nrow(ki_profile), " rows)."),
      paste0("[V5] Dictionary loaded successfully (", nrow(dictionary), " rows)."),
      paste0("[V6] UUID column detected in unharmonised dataset: ", uuid_column)
    )
  }


  # -----------------------------------------------
  # Check duplicates in Master List
  # -----------------------------------------------

  check_duplicate_ki_id(ML, "ML")


  # -----------------------------------------------
  # Validate sector values in incoming dataset
  # -----------------------------------------------

  if (!is.null(ki_profile) && is.data.frame(ki_profile)) {

    unknown_sector_values <- validate_sector_values(ki_profile, app_sectors)

    if (!is.null(unknown_sector_values) && length(unknown_sector_values) > 0) {
      warnings <- c(
        warnings,
        paste0(
          "[W2] The following values found in ki_sector_info do not match the expected sector list:\n",
          paste(unknown_sector_values, collapse = "\n")
        )
      )
    }
  }
  # -----------------------------------------------
  # Return validation results
  # -----------------------------------------------

  return(
    list(
      ok = TRUE,
      messages = messages,
      warnings = warnings,
      uuid_column = uuid_column
    )
  )
}
