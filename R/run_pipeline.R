# ===================================================
# KI PIPELINE ORCHESTRATOR
# ===================================================
# Purpose:
# This file contains the main pipeline function used to run
# the KI Master List workflow end-to-end.
#
# It:
# - validates inputs
# - selects the correct workflow
# - harmonises external datasets when required
# - updates the Master List
# - builds operational outputs (history, sectors, recall)
# - returns outputs, messages, and warnings
# ===================================================


library(dplyr)


# ---------------------------------------------------
# 1. Main pipeline function
# ---------------------------------------------------
# Arguments:
# - ML                    : current Master List
# - input_data            : KI profile dataset or raw external dataset
# - workflow              : "template" or "unharmonised"
# - dictionary            : required only for unharmonised workflow
# - data_collection_cycle : current cycle label entered by user
# - history_dir           : optional folder containing previous KI history CSV files
# - sectors               : sector prefixes used in updates
#
# Returns:
# - validation results
# - harmonised ki_profile
# - updated Master List
# - tracking Master List
# - KI history outputs
# - sector tables
# - recall list
# - KI records added
# - KI records updated
# - process messages
# - process warnings

run_pipeline <- function(
    ML,
    input_data,
    workflow,
    dictionary = NULL,
    data_collection_cycle = NULL,
    history_data = NULL,
    sectors = app_sectors
) {

  messages <- character()
  warnings <- character()

  # -----------------------------------------------
  # 1. Validate inputs
  # -----------------------------------------------

  validation <- validate_inputs(
    ML = ML,
    ki_profile = input_data,
    dictionary = dictionary,
    workflow = workflow,
    data_collection_cycle = data_collection_cycle
  )

  messages <- c(messages, validation$messages)
  warnings <- c(warnings, validation$warnings)


  # -----------------------------------------------
  # 2. Build harmonised KI profile
  # -----------------------------------------------
  # If the input dataset already follows the KI template,
  # use it directly.
  #
  # If the input dataset is unharmonised, harmonise it first
  # using the dictionary before updating the Master List.

  if (workflow == "template") {

    ki_profile <- input_data

    messages <- c(
      messages,
      "[M5] Template workflow selected: input dataset will be used directly as KI profile."
    )
  }

  if (workflow == "unharmonised") {

    harmonise_result <- harmonise_dataset(
      df_to_harmonise = input_data,
      dictionary_raw = dictionary,
      ML = ML,
      data_collection_cycle = data_collection_cycle
    )

    ki_profile <- harmonise_result$ki_profile
    messages <- c(messages, harmonise_result$messages)

    messages <- c(
      messages,
      paste0(
        "[M5] Unharmonised workflow selected: dataset harmonised successfully (",
        nrow(ki_profile),
        " records)."
      )
    )
  }


  # -----------------------------------------------
  # 3. Update Master List
  # -----------------------------------------------

  update_result <- update_masterlist_from_profile(
    ML = ML,
    ki_profile = ki_profile,
    data_collection_cycle = data_collection_cycle,
    sectors = sectors
  )

  messages <- c(messages, update_result$messages)


  # -----------------------------------------------
  # 4. Build operational outputs
  # -----------------------------------------------
  # Use the history-ready KI profile copy returned by the
  # update function to generate:
  # - cumulative KI history
  # - sector-specific KI tables
  # - recall list

  operational_result <- build_operational_outputs(
    ML = update_result$ML,
    ki_profile_his = update_result$ki_profile_his,
    ki_profile_recall = update_result$ki_profile_his,
    history_data = history_data ,
    sectors = sectors,
    data_collection_cycle = data_collection_cycle
  )

  messages <- c(messages, operational_result$messages)


  # -----------------------------------------------
  # 5. Return pipeline outputs
  # -----------------------------------------------

  return(
    list(
      ok = TRUE,
      workflow = workflow,
      validation = validation,
      ki_profile = ki_profile,
      ML = update_result$ML,
      ML_track = update_result$ML_track,
      ki_profile_his = update_result$ki_profile_his,
      ki_history = operational_result$ki_history,

      ki_history_extract = operational_result$ki_history_extract,
      sector_list = operational_result$sector_list,
      recall_list = operational_result$recall_list,
      ki_added = update_result$ki_added,
      ki_updated = update_result$ki_updated,
      messages = messages,
      warnings = warnings
    )
  )
}
