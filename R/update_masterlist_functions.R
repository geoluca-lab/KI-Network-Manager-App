# ===================================================
# MASTER LIST UPDATE FUNCTIONS
# ===================================================
# Purpose:
# This file contains the functions used to update the
# KI Master List from a harmonised KI profile dataset.
#
# The workflow includes:
# - standardising datasets
# - initialising tracking fields
# - identifying records to add vs update
# - merging outreach data into the Master List
# - preserving historical fields
# - building export-ready outputs
# ===================================================


library(dplyr)


# ---------------------------------------------------
# 9. Identify KI columns that cannot be updated
# ---------------------------------------------------
# This function compares KI-related variables in the Master List
# with those present in the incoming dataset.
#
# It identifies:
# - columns missing from the incoming dataset
# - columns present but containing only NA or blank values
#
# These variables cannot be updated during the pipeline.

check_non_updatable_ki_columns <- function(ML, ki_profile) {

  ki_cols <- names(ML)[grepl("^ki_", names(ML))]

  missing_cols <- setdiff(ki_cols, names(ki_profile))

  present_ki_cols <- intersect(ki_cols, names(ki_profile))

  all_na_cols <- present_ki_cols[
    sapply(
      ki_profile[present_ki_cols],
      function(x) all(is.na(x) | trimws(as.character(x)) == "")
    )
  ]

  unique(c(missing_cols, all_na_cols))
}



# ---------------------------------------------------
# 3. Initialise ki_history in the outreach dataset
# ---------------------------------------------------
# If consent was not given, the KI history starts with "no_consent".
# Otherwise, it starts with the user-provided data collection cycle.
#
# If the consent column does not exist, the function falls back to
# assigning the data collection cycle to all records.

initialise_ki_history <- function(ki_profile, data_collection_cycle) {

    ki_profile <- ki_profile %>%
      mutate(ki_history = data_collection_cycle)


  # Step 2 — Ensure ki_assessment_enu exists
  if (!"ki_assessment_enu" %in% names(ki_profile)) {
    ki_profile$ki_assessment_enu <- "U"
  }

    # Step 2 — Ensure ki_assessment_enu exists
    if (!"ki_referred_by" %in% names(ki_profile)) {
      ki_profile$ki_referred_by <- NA
    }

  # Step 3 — Replace NA with "U"
  ki_profile <- ki_profile %>%
    mutate(
      ki_assessment_enu = case_when(
        is.na(ki_assessment_enu) ~ "U",
        TRUE ~ ki_assessment_enu
      )
    )

  return(ki_profile)
}
# ---------------------------------------------------
# 4. Remove duplicate KI IDs
# ---------------------------------------------------
# Keep one row per KI ID.
# If duplicates exist, keep the last occurrence.

deduplicate_ki_profile <- function(ki_profile) {

  if (!"ki_id" %in% names(ki_profile)) {
    return(ki_profile)
  }

  ki_profile %>%
    distinct(ki_id, .keep_all = TRUE, .fromLast = TRUE)
}


# ---------------------------------------------------
# 5. Split records into "to add" and "to update"
# ---------------------------------------------------
# Records not already in the Master List are treated as additions.
# Records already present in the Master List are treated as updates.

split_add_update_records <- function(ML, ki_profile) {

  ki_to_add <- ki_profile %>%
    filter(!ki_id %in% ML$ki_id)

  ki_to_update <- ki_profile %>%
    filter(ki_id %in% ML$ki_id)

  list(
    ki_to_add = ki_to_add,
    ki_to_update = ki_to_update
  )
}


# ---------------------------------------------------
# 6. Identify variables eligible for update
# ---------------------------------------------------
# Variables are selected if they:
# - start with "ki_"
# - or belong to one of the configured sectors
# Only variables present in both datasets are retained.
# ki_id is excluded because it is the join key.

get_vars_to_update <- function(ML, ki_profile, sectors) {

  prefix <- "ki_"

  vars_to_update <- names(ki_profile)[
    grepl(paste0("^", prefix), names(ki_profile)) |
      grepl(paste0("^(", paste(sectors, collapse = "|"), ")"), names(ki_profile))
  ]

  # vars_to_update <- setdiff(intersect(vars_to_update, names(ML)), "ki_id")
  #let's keep columns that start by sector_, so they will be stored in the new masterlist_full
  # and in the sector page
  vars_to_update <- setdiff(vars_to_update, "ki_id")
# but exclude select multiples, otherwise it is just too much
   vars_to_update <- vars_to_update[!grepl("[./]", vars_to_update)]
  vars_to_update
}


# ---------------------------------------------------
# 7. Prepare outreach update dataset for merging
# ---------------------------------------------------
# Keep only ki_id and variables to update, then rename them with
# a "new_" prefix so they can coexist with Master List variables.

prepare_update_dataset <- function(ki_profile, vars_to_update) {

  ki_profile %>%
    select(ki_id, all_of(vars_to_update)) %>%
    rename_with(~ paste0("new_", .x), all_of(vars_to_update))
}


# ---------------------------------------------------
# 8. Join outreach updates to the Master List
# ---------------------------------------------------
# Merge the prepared outreach variables into the Master List
# using ki_id as the unique identifier.

join_updates_to_masterlist <- function(ML, ki_profile_update) {

  ML %>%
    left_join(ki_profile_update, by = "ki_id")
}


# ---------------------------------------------------
# 9. Build completed new_ variables
# ---------------------------------------------------
# For each variable selected for update:
# - use the outreach value when available
# - otherwise keep the existing Master List value
#
# This produces a complete set of new_ fields representing
# the updated version of the Master List.

build_new_variables <- function(ML, vars_to_update) {

  for (v in vars_to_update) {

    new_v <- paste0("new_", v)

    if (new_v %in% names(ML)) {
      ML[[new_v]] <- coalesce(ML[[new_v]], ML[[v]])
    } else {
      ML[[new_v]] <- ML[[v]]
    }
  }

  ML
}


# ---------------------------------------------------
# 10. Append historical fields instead of overwriting
# ---------------------------------------------------
# Some fields should preserve tracking history rather than being
# replaced directly.
#
# Rules:
# - if the relevant columns are missing, do nothing
# - if last contact has not changed, keep the existing value
# - otherwise append the new value to the previous value

append_historical_fields <- function(ML) {

  # Update ki_history only if all required columns exist
  if (all(c("new_ki_last_contact", "ki_last_contact", "ki_history", "new_ki_history") %in% names(ML))) {

    ML <- ML %>%
      mutate(
        new_ki_history = case_when(
          new_ki_last_contact == ki_last_contact ~ ki_history,
          TRUE ~ paste0(ki_history, " + ", new_ki_history)
        )
      )
  }

  # Update ki_assessment_enu only if all required columns exist
  if (all(c("new_ki_last_contact", "ki_last_contact", "ki_assessment_enu", "new_ki_assessment_enu") %in% names(ML))) {

    ML <- ML %>%
      mutate(
        new_ki_assessment_enu = case_when(
          new_ki_last_contact == ki_last_contact ~ ki_assessment_enu,
          TRUE ~ paste0(ki_assessment_enu, " + ", new_ki_assessment_enu)
        )
      )
  }

  ML
}


# ---------------------------------------------------
# 11. Finalise export-ready Master List
# ---------------------------------------------------
# Keep only ki_id and updated new_ fields, then remove the "new_"
# prefix so the final output matches the standard Master List schema.

finalise_masterlist <- function(ML) {

  ML %>%
    select(ki_id, starts_with("new_")) %>%
    rename_with(~ sub("^new_", "", .x))
}

move_columns_first <- function(df) {

  first_cols <- c(
    "ki_id",
    "ki_consent",
    "ki_name",
    "ki_last_contact",
    "ki_history",
    "ki_assessment_enu",
    "ki_admin1",
    "ki_admin2",
    "ki_admin3",
    "ki_gps",
    "ki_sector_info"
  )

  df %>%
    select(any_of(first_cols), everything())%>%
   mutate (
     ki_last_contact = case_when(
        ki_history == "referred" ~ "-",
        TRUE ~ ki_last_contact
      ),
     ki_consent = case_when(
       ki_history == "referred" ~ "-",
       TRUE ~ ki_consent
     ),
     ki_history = case_when(
       ki_consent == "no" ~ "no_consent",
       TRUE ~ ki_history
     ),
    )


}
# ---------------------------------------------------
# 12. Main Master List update function
# ---------------------------------------------------
# This function orchestrates the full Master List update process
# using a harmonised KI profile dataset.
#
# It returns:
# - updated Master List
# - tracking version with original + new_ fields
# - history-ready KI profile copy
# - records added
# - records updated
# - process messages

update_masterlist_from_profile <- function(
    ML,
    ki_profile,
    data_collection_cycle,
    sectors = app_sectors
) {

  messages <- character()

  # -----------------------------------------------
  # Standardise datasets
  # -----------------------------------------------
  # -----------------------------------------------
  # Identify KI columns that cannot be updated
  # -----------------------------------------------

  not_updated_cols <- NULL

  if (!is.null(ki_profile) && is.data.frame(ki_profile)) {
    not_updated_cols <- check_non_updatable_ki_columns(ML, ki_profile)

    if (length(not_updated_cols) > 0) {
      warnings <- c(
        warnings,
        paste0(
          "[W1] The following Master List variables are either missing from the incoming dataset ",
          "or contain only blank/NA values and will therefore not be updated:\n",
          paste(not_updated_cols, collapse = "\n")
        )
      )
    }
  }

  ML <- standardise_dataset(ML)
  ki_profile <- standardise_dataset(ki_profile)


  ki_profile <- initialise_ki_history(ki_profile, data_collection_cycle)
  ki_profile <- deduplicate_ki_profile(ki_profile)

  uuid_column <- detect_uuid_column(ki_profile)

  if (!is.na(uuid_column)) {
    ki_profile$uuid_col <- as.character(ki_profile[[uuid_column]])
  }

  ki_profile_his <- ki_profile

  ki_profile<- ki_profile%>%

    select(
      starts_with("ki_"),
      matches(paste0("^(", paste(sectors, collapse = "|"), ")"))
    )


  messages <- c(
    messages,
    paste0("[M1] Master List standardised (", nrow(ML), " rows)."),
    paste0("[M2] KI profile standardised (", nrow(ki_profile), " records)."),
    paste0("[M3] KI history initialised using data collection cycle: ", data_collection_cycle)
  )

  # -----------------------------------------------
  # Special case: empty Master List
  # -----------------------------------------------
  # If the Master List has zero rows, all incoming records
  # are treated as new KI entries. No update/matching against
  # existing records is needed.

  if (nrow(ML) == 0) {

    ML <- ki_profile
    ML_track <- ML

    ki_to_add <- ki_profile
    ki_to_update <- ki_profile[0, , drop = FALSE]

    if ("ki_id" %in% names(ML)) {
      ML <- ML %>% arrange(ki_id)
      ML_track <- ML_track %>% arrange(ki_id)
    }

    messages <- c(
      messages,
      paste0(
        "[M4] Empty Master List detected: all ",
        nrow(ki_to_add),
        " KI record(s) were added as new entries."
      ),
      "[M5] No update step was required because the original Master List was empty."
    )

    return(
      list(
        ML = ML,
        ML_track = ML_track,
        ki_profile_his = ki_profile_his,
        ki_added = ki_to_add,
        ki_updated = ki_to_update,
        messages = messages
      )
    )
  }

  # -----------------------------------------------
  # Split add vs update
  # -----------------------------------------------

  split_records <- split_add_update_records(ML, ki_profile)

  ki_to_add <- split_records$ki_to_add
  ki_to_update <- split_records$ki_to_update

  if (nrow(ki_to_add) > 0) {
    ML <- bind_rows(ML, ki_to_add)
    messages <- c(
      messages,
      paste0("[M4] ", nrow(ki_to_add), " KI(s) will be added to the Master List.")
    )
  } else {
    messages <- c(
      messages,
      "[M4] No new KI records detected for addition."
    )
  }

  if (nrow(ki_to_update) > 0) {
    messages <- c(
      messages,
      paste0("[M5] ", nrow(ki_to_update), " KI(s) will be updated in the Master List.")
    )
  } else {
    messages <- c(
      messages,
      "[M5] No existing KI records detected for update."
    )
  }

  # -----------------------------------------------
  # Update existing records
  # -----------------------------------------------

  if (nrow(ki_to_update) > 0) {

    vars_to_update <- get_vars_to_update(ML, ki_to_update, sectors)

    messages <- c(
      messages,
      paste0("[M6] ", length(vars_to_update), " variable(s) identified for update.")
    )

    ki_profile_update <- prepare_update_dataset(ki_to_update, vars_to_update)

    ML <- join_updates_to_masterlist(ML, ki_profile_update)
    ML <- build_new_variables(ML, vars_to_update)
    ML <- append_historical_fields(ML)

    ML_track <- ML
    ML <- finalise_masterlist(ML)

  } else {

    # If there are no records to update, keep the current ML as both
    # tracking and final output to preserve a consistent return structure.
    ML_track <- ML
  }

  # -----------------------------------------------
  # Final ordering
  # -----------------------------------------------

  ML<-move_columns_first(ML)

  # -----------------------------------------------
  # Return outputs
  # -----------------------------------------------

  list(
    ML = ML,
    ML_track = ML_track,
    ki_profile_his = ki_profile_his,
    ki_added = ki_to_add,
    ki_updated = ki_to_update,
    messages = messages
  )
}
