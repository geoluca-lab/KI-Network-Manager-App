# ===================================================
# HARMONISATION FUNCTIONS
# ===================================================
# Purpose:
# This file contains the functions used to harmonise an
# external dataset to the standard KI profile structure
# expected by the Master List update workflow.
#
# The workflow includes:
# - preparing the dictionary
# - standardising datasets
# - mapping source variables to target variables
# - preserving legacy KI IDs when present
# - excluding duplicates for referral datasets
# - assigning new KI IDs
# ===================================================


library(dplyr)
library(stringr)



# ---------------------------------------------------
# 2. Prepare dictionary structure
# ---------------------------------------------------


prepare_dictionary <- function(dictionary_raw) {


  dictionary_raw %>%
    mutate(across(everything(), as.character)) %>%
    mutate(across(everything(), ~ na_if(., "")))
}


# ---------------------------------------------------
# 3. Create empty harmonised dataset
# ---------------------------------------------------
# Build an empty data frame with one row per source record
# and one column per target variable listed in the dictionary.

create_empty_harmonised_dataset <- function(df_to_harmonise, dictionary) {

  target_cols <- dictionary$Standard_column_name
  target_cols <- target_cols[!is.na(target_cols) & target_cols != ""]
  target_cols <- unique(target_cols)

  df_harmonised <- as.data.frame(
    matrix(
      NA_character_,
      nrow = nrow(df_to_harmonise),
      ncol = length(target_cols)
    ),
    stringsAsFactors = FALSE
  )

  names(df_harmonised) <- target_cols
  df_harmonised
}

# ---------------------------------------------------
# 4. Map source variables to target variables
# ---------------------------------------------------
# For each row in the dictionary:
# - copy the source variable directly if only one mapping exists
# - concatenate non-missing values if multiple source variables exist

populate_harmonised_dataset <- function(df_to_harmonise, dictionary, df_harmonised) {

  # ---------------------------------------------------
  # STEP 1 — Populate mapped standard columns
  # ---------------------------------------------------
  for (i in seq_len(nrow(dictionary))) {

    target <- dictionary$Standard_column_name[i]

    sources <- c(
      dictionary$Equivalent1[i],
      dictionary$Equivalent2[i],
      dictionary$Equivalent3[i]
    )

    sources <- sources[!is.na(sources) & sources != ""]
    sources <- sources[sources %in% names(df_to_harmonise)]

    if (is.na(target) || target == "" || length(sources) == 0) next

    if (length(sources) == 1) {
      df_harmonised[[target]] <- as.character(df_to_harmonise[[sources[1]]])
    } else {
      df_harmonised[[target]] <- apply(
        df_to_harmonise[, sources, drop = FALSE],
        1,
        function(x) {
          x <- as.character(x)
          x <- x[!is.na(x) & x != ""]

          if (length(x) == 0) {
            NA_character_
          } else {
            paste(x, collapse = " ")
          }
        }
      )
    }
  }

  # ---------------------------------------------------
  # STEP 2 — Identify all source columns used in mapping
  # ---------------------------------------------------
  mapped_source_cols <- unique(c(
    dictionary$Equivalent1,
    dictionary$Equivalent2,
    dictionary$Equivalent3
  ))

  mapped_source_cols <- mapped_source_cols[
    !is.na(mapped_source_cols) & mapped_source_cols != ""
  ]

  mapped_source_cols <- mapped_source_cols[
    mapped_source_cols %in% names(df_to_harmonise)
  ]

  # ---------------------------------------------------
  # STEP 3 — Keep all unmapped source columns as well
  # ---------------------------------------------------
  # These are useful for history, even if they are not
  # part of the standard ML structure.
  unmapped_source_cols <- setdiff(
    names(df_to_harmonise),
    c(mapped_source_cols, names(df_harmonised))
  )

  if (length(unmapped_source_cols) > 0) {
    df_harmonised[unmapped_source_cols] <- lapply(
      df_to_harmonise[unmapped_source_cols],
      as.character
    )
  }

  df_harmonised
}

# ---------------------------------------------------
# 5. Preserve matched existing KI records
# ---------------------------------------------------
# If the source dataset already contains valid KI IDs and matching
# phone numbers from the Master List, keep those rows separately so
# they retain their existing KI IDs.

split_existing_vs_new_records <- function(df_harmonised, dictionary, ML) {

  # If the harmonised dataset does not contain the expected matching fields,
  # no record can be matched against the ML.
  if (!all(c("ki_id", "ki_phone_1", "ki_phone_2") %in% names(df_harmonised))) {
    return(list(
      harmonised_existing = df_harmonised[0, , drop = FALSE],
      harmonised_new = df_harmonised
    ))
  }

  # If the Master List is empty, all harmonised records are new.
  if (nrow(ML) == 0) {
    return(list(
      harmonised_existing = df_harmonised[0, , drop = FALSE],
      harmonised_new = df_harmonised
    ))
  }

  harmonised_existing <- df_harmonised %>%
    filter(
      ki_id %in% ML$ki_id &
        (
          ki_phone_1 %in% c(ML$ki_phone_1, ML$ki_phone_2) |
            ki_phone_2 %in% c(ML$ki_phone_1, ML$ki_phone_2)
        )
    )

  harmonised_new <- df_harmonised %>%
    filter(
      !(
        ki_id %in% ML$ki_id &
          (
            ki_phone_1 %in% c(ML$ki_phone_1, ML$ki_phone_2) |
              ki_phone_2 %in% c(ML$ki_phone_1, ML$ki_phone_2)
          )
      )
    )

  list(
    harmonised_existing = harmonised_existing,
    harmonised_new = harmonised_new
  )
}


exclude_referral_duplicates <- function(df_harmonised, ML, data_collection_cycle) {

  if (nrow(ML) == 0) {
    return(df_harmonised)
  }

  if (data_collection_cycle %in% c("referred")) {

    if ("ki_phone_1" %in% names(df_harmonised)) {
      df_harmonised <- df_harmonised %>%
        filter(
          is.na(ki_phone_1) | (
            !ki_phone_1 %in% na.omit(ML$ki_phone_1) &
              !ki_phone_1 %in% na.omit(ML$ki_phone_2)
          )
        )
    }

    if ("ki_phone_2" %in% names(df_harmonised)) {
      df_harmonised <- df_harmonised %>%
        filter(
          is.na(ki_phone_2) | (
            !ki_phone_2 %in% na.omit(ML$ki_phone_1) &
              !ki_phone_2 %in% na.omit(ML$ki_phone_2)
          )
        )
    }
  }

  df_harmonised
}
# ---------------------------------------------------
# 6. Preserve original KI ID in notes before reset
# ---------------------------------------------------
# If the source dataset contains a KI ID, store the old ID
# in ki_last_notes_2 before resetting ki_id for new assignment.

preserve_old_ki_id <- function(df_harmonised) {

  if (!"ki_id" %in% names(df_harmonised)) return(df_harmonised)
  if (nrow(df_harmonised) == 0) return(df_harmonised)

  if ("ki_last_notes_2" %in% names(df_harmonised)) {

    df_harmonised$ki_last_notes_2 <- ifelse(
      is.na(df_harmonised$ki_last_notes_2) | df_harmonised$ki_last_notes_2 == "",
      paste("Old ID:", df_harmonised$ki_id),
      paste("Old ID:", df_harmonised$ki_id, "|", df_harmonised$ki_last_notes_2)
    )

  } else {

    df_harmonised$ki_last_notes_2 <- paste("Old ID:", df_harmonised$ki_id)
  }

  df_harmonised$ki_id <- rep(NA_character_, nrow(df_harmonised))
  df_harmonised
}

# ---------------------------------------------------
# 7. Exclude existing phone numbers for referral datasets
# ---------------------------------------------------
# When the data collection cycle is "referred", exclude source rows
# whose phone numbers already exist in the Master List.

split_existing_vs_new_records <- function(df_harmonised, dictionary, ML) {

  # If the harmonised dataset does not contain the expected matching fields,
  # no record can be matched against the ML.
  if (!all(c("ki_id", "ki_phone_1", "ki_phone_2") %in% names(df_harmonised))) {
    return(list(
      harmonised_existing = df_harmonised[0, , drop = FALSE],
      harmonised_new = df_harmonised
    ))
  }

  # If the Master List is empty, all harmonised records are new.
  if (nrow(ML) == 0) {
    return(list(
      harmonised_existing = df_harmonised[0, , drop = FALSE],
      harmonised_new = df_harmonised
    ))
  }

  harmonised_existing <- df_harmonised %>%
    filter(
      ki_id %in% ML$ki_id &
        (
          ki_phone_1 %in% c(ML$ki_phone_1, ML$ki_phone_2) |
            ki_phone_2 %in% c(ML$ki_phone_1, ML$ki_phone_2)
        )
    )

  harmonised_new <- df_harmonised %>%
    filter(
      !(
        ki_id %in% ML$ki_id &
          (
            ki_phone_1 %in% c(ML$ki_phone_1, ML$ki_phone_2) |
              ki_phone_2 %in% c(ML$ki_phone_1, ML$ki_phone_2)
          )
      )
    )

  list(
    harmonised_existing = harmonised_existing,
    harmonised_new = harmonised_new
  )
}

# ---------------------------------------------------
# 8. Assign new KI IDs
# ---------------------------------------------------
# Generate sequential KI IDs starting after the highest numeric
# suffix currently present in the Master List.

assign_new_ki_ids <- function(df_harmonised, ML) {

  if (nrow(df_harmonised) == 0) {
    return(df_harmonised)
  }

  max_existing_id <- suppressWarnings(
    max(
      as.numeric(str_extract(ML$ki_id, "\\d+$")),
      na.rm = TRUE
    )
  )

  if (is.infinite(max_existing_id)) {
    max_existing_id <- 0
  }

  df_harmonised %>%
    mutate(
      ki_id = paste0("KI_ID_", row_number() + max_existing_id)
    )
}

# ---------------------------------------------------
# 9. Main harmonisation function
# ---------------------------------------------------
# This function orchestrates the full harmonisation workflow and
# returns a standard KI profile dataset ready for ML updating.

harmonise_dataset <- function(
    df_to_harmonise,
    dictionary_raw,
    ML,
    data_collection_cycle
) {

  messages <- character()

  dictionary <- prepare_dictionary(dictionary_raw)

  df_to_harmonise <- standardise_dataset(df_to_harmonise)
  ML <- standardise_dataset(ML)

  if (nrow(ML) == 0) {
    messages <- c(
      messages,
      "[M0] Empty Master List detected: all harmonised KI records will be treated as new entries."
    )
  }

  df_harmonised <- create_empty_harmonised_dataset(df_to_harmonise, dictionary)
  df_harmonised <- populate_harmonised_dataset(df_to_harmonise, dictionary, df_harmonised)

  uuid_column <- detect_uuid_column(df_to_harmonise)

  if (!is.na(uuid_column)) {
    df_harmonised$uuid_col <- as.character(df_to_harmonise[[uuid_column]])
  }
  # Store the user-provided data collection cycle in KI history
  if ("ki_history" %in% names(df_harmonised)) {
    df_harmonised$ki_history <- data_collection_cycle
  }


  split_records <- split_existing_vs_new_records(df_harmonised, dictionary, ML)

  harmonised_existing <- split_records$harmonised_existing
  harmonised_new <- split_records$harmonised_new

  harmonised_new <- preserve_old_ki_id(harmonised_new)
  harmonised_new <- exclude_referral_duplicates(harmonised_new, ML, data_collection_cycle)
  harmonised_new <- assign_new_ki_ids(harmonised_new, ML)

  ki_profile <- bind_rows(harmonised_existing, harmonised_new)

  messages <- c(
    messages,
    paste0("[M1] Data collection cycle set to: ", data_collection_cycle),
    paste0("[M2] Dictionary prepared successfully (", nrow(dictionary), " mapping rows)."),
    paste0("[M3] Source dataset harmonised successfully (", nrow(ki_profile), " records).")
  )

  if (!"ki_consent" %in% names(ki_profile) & data_collection_cycle == "referred") {
    ki_profile$ki_consent <- "-"
  }

  if (!"ki_last_contact" %in% names(ki_profile) & data_collection_cycle == "referred") {
    ki_profile$ki_last_contact <- "-"
  }

  list(
    ki_profile = ki_profile,
    dictionary = dictionary,
    harmonised_existing = harmonised_existing,
    harmonised_new = harmonised_new,
    messages = messages
  )
}
