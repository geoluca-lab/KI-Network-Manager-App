# ===================================================
# HISTORY, SECTOR, AND RECALL FUNCTIONS
# ===================================================
# Purpose:
# This file contains functions used to generate operational outputs
# after the Master List has been updated.
#
# These outputs include:
# - cumulative KI contact history
# - sector-specific KI tables
# - recall lists for KIs requiring follow-up
#
# These functions return objects and messages, but do not export files.
# ===================================================


library(dplyr)
library(readr)
library(stringr)

build_ki_history_extract <- function(ki_profile_his, ML, data_collection_cycle) {

  messages <- character()

  # Ensure required columns exist
  if (!"uuid_col" %in% names(ki_profile_his)) {
    ki_profile_his$uuid_col <- NA_character_
  }

  if (!"ki_history" %in% names(ki_profile_his)) {
    ki_profile_his$ki_history <- data_collection_cycle
  }

  # Identify ML and extra columns
  ml_cols <- names(ML)
  extra_cols <- setdiff(names(ki_profile_his), c(ml_cols, "uuid_col"))
#let's exclude selct multiple binary columns
  extra_cols <- extra_cols[!grepl("[./]", extra_cols)]

  ml_keep <- c("uuid_col", setdiff(ml_cols, "ki_id"))
  ml_keep <- ml_keep[ml_keep %in% names(ki_profile_his)]

  # Add message about extra columns
  messages <- c(
    messages,
    paste0("[H1] Number of extra (non-ML) columns detected: ", length(extra_cols))
  )

  # If dataset empty
  if (nrow(ki_profile_his) == 0) {

    empty_out <- tibble(
      header_or_value = character(),
      ki_id = character(),
      ki_history = character()
    )

    for (nm in ml_keep) {
      empty_out[[nm]] <- character()
    }

    for (nm in paste0("column_", seq_along(extra_cols))) {
      empty_out[[nm]] <- character()
    }

    messages <- c(messages, "[H2] No KI history records to process.")

    return(list(
      ki_history_extract = empty_out,
      messages = messages
    ))
  }

  # Build history
  out_list <- lapply(seq_len(nrow(ki_profile_his)), function(i) {

    x <- ki_profile_his[i, , drop = FALSE]

    if (length(extra_cols) == 0) {

      out <- bind_rows(
        tibble(ki_id = x$ki_id, header_or_value = "headers"),
        tibble(ki_id = x$ki_id, header_or_value = "values")
      )

    } else {

      header_vals <- as.list(extra_cols)
      names(header_vals) <- paste0("column_", seq_along(extra_cols))

      value_vals <- as.list(as.character(unlist(x[extra_cols], use.names = FALSE)))
      names(value_vals) <- paste0("column_", seq_along(extra_cols))

      out <- bind_rows(
        tibble(ki_id = x$ki_id, header_or_value = "headers", !!!header_vals),
        tibble(ki_id = x$ki_id, header_or_value = "values",  !!!value_vals)
      )
    }

    bind_cols(
      out,
      x %>%
        select(any_of(ml_keep)) %>%
        slice(rep(1, 2))
    )
  })

  ki_history_extract <- bind_rows(out_list)

  messages <- c(
    messages,
    paste0("[H3] KI history rows created: ", nrow(ki_history_extract)),
    paste0("[H4] Number of KI interviews processed: ", nrow(ki_profile_his))
  )

  return(list(
    ki_history_extract = ki_history_extract,
    messages = messages
  ))
}

# ---------------------------------------------------
# 3. Append new KI history records
# ---------------------------------------------------
# Combine the existing history archive with the new KI history extract.
# The final dataset is ordered by KI ID and key tracking variables
# are placed first.

append_ki_history <- function(ki_history, ki_history_extract) {

  bind_rows(
    ki_history_extract,
    ki_history
  ) %>%
    arrange(ki_id)
}


# ---------------------------------------------------
# 4. Build sector-specific KI tables
# ---------------------------------------------------
# For each sector:
# - keep only KIs who reported information for that sector
# - retain core KI variables
# - retain the variables related to that sector
#
# If ki_sector_info is not present, return an empty list.

build_sector_tables <- function(
    ML,
    sectors = app_sectors,
    variables_to_keep = c(
      "ki_id",
      "ki_occupation",
      "ki_place_of_work",
      "ki_admin1",
      "ki_admin2",
      "ki_admin3",
      "ki_history",
      "ki_assessment_enu"
    )
) {

  if (!"ki_sector_info" %in% names(ML)) {
    return(list())
  }

  if (nrow(ML) == 0) {
    return(setNames(vector("list", length(sectors)), sectors))
  }

  sector_list <- list()

  for (sector in sectors) {
    sector_list[[sector]] <- ML %>%
      filter(str_detect(ki_sector_info, sector)) %>%
      select(
        any_of(variables_to_keep),
        contains(sector)
      )
  }

  sector_list
}


# ---------------------------------------------------
# 5. Build KI recall list
# ---------------------------------------------------
# Generate a recall list for KIs who require follow-up.
#
# Recall is triggered when at least one of the following applies:
# - available == "no"
# - response == "no"
#
# The function works if one or both of these variables exist.
# If neither exists, it returns an empty data frame.

build_recall_list <- function(
    ki_profile_recall,
    variables_to_keep = c(
      "ki_id",
      "ki_occupation",
      "ki_place_of_work",
      "ki_admin1",
      "ki_admin2",
      "ki_admin3",
      "ki_history",
      "ki_assessment_enu"
    )
) {

  has_available <- "available" %in% names(ki_profile_recall)
  has_response  <- "response" %in% names(ki_profile_recall)

  if (!has_available && !has_response) {
    return(data.frame())
  }

  recall_list <- ki_profile_recall %>%
    filter(
      (has_available & available == "no") |
        (has_response & response == "no")
    ) %>%
    mutate(
      status_note = case_when(
        has_response & response == "no" ~
          paste0("KI could not be reached: ", coalesce(reason_no_answer_call, "No reason provided")),
        has_available & available == "no" ~
          paste0("Contacted but not at a good time, recall at: ", coalesce(available_when, "Time not specified")),
        TRUE ~ NA_character_
      )
    ) %>%
    select(
      any_of(c("ki_id", "ki_last_contact", "enumerator_id")),
      status_note,
      any_of(variables_to_keep)
    )

  if ("enumerator_id" %in% names(recall_list)) {
    recall_list <- recall_list %>%
      rename(contacted_by = enumerator_id)
  }

  if ("ki_last_contact" %in% names(recall_list)) {
    recall_list <- recall_list %>%
      rename(contacted_on = ki_last_contact)
  }

  recall_list
}


# ---------------------------------------------------
# 6. Main post-update output builder
# ---------------------------------------------------
# This function orchestrates the creation of:
# - cumulative KI history
# - sector-specific KI tables
# - KI recall list
#
# It returns all outputs plus process messages.

build_operational_outputs <- function(
    ML,
    ki_profile_his,
    ki_profile_recall = ki_profile_his,
    history_data = NULL,
    sectors = sectors,
    data_collection_cycle = NULL
) {

  messages <- character()


  # -----------------------------------------------
  # Build KI history extract
  # -----------------------------------------------

  history_result <- build_ki_history_extract(
    ki_profile_his,
    ML,
    data_collection_cycle
  )

  ki_history_extract <- history_result$ki_history_extract
  messages <- c(messages, history_result$messages)


  # -----------------------------------------------
  # Load and append existing KI history
  # -----------------------------------------------

  if (!is.null(history_data) && is.data.frame(history_data) && nrow(history_data) > 0) {

    ki_history_existing <- standardise_dataset(history_data)
    ki_history <- append_ki_history(ki_history_existing, ki_history_extract)

    messages <- c(
      messages,
      paste0("[M2] Existing KI history file loaded and updated successfully (", nrow(ki_history), " total records).")
    )

  } else {

    ki_history <- ki_history_extract

    messages <- c(
      messages,
      "[M2] No existing KI history file uploaded: returning current KI history extract only."
    )
  }

#let's order history
  ki_history <- ki_history %>%
    select(
      header_or_value,
      ki_id,
      ki_history,
      ki_assessment_enu,
      any_of("uuid_col"),
      everything()
    )%>%
    dplyr::relocate(starts_with("column_"), .after = last_col())

  # -----------------------------------------------
  # Build sector tables
  # -----------------------------------------------

  sector_list <- build_sector_tables(
    ML = ML,
    sectors = sectors
  )

  messages <- c(
    messages,
    paste0("[M3] ", length(sector_list), " sector table(s) created.")
  )


  # -----------------------------------------------
  # Build recall list
  # -----------------------------------------------

  recall_list <- build_recall_list(ki_profile_recall)

  messages <- c(
    messages,
    paste0("[M4] Recall list created successfully (", nrow(recall_list), " record(s)).")
  )


  # -----------------------------------------------
  # Return outputs
  # -----------------------------------------------

  list(
    ki_history = ki_history,
    ki_history_extract = ki_history_extract,
    sector_list = sector_list,
    recall_list = recall_list,
    messages = messages
  )
}
