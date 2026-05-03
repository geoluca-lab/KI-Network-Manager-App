# ===================================================
# UTILITY FUNCTIONS
# ===================================================
# Purpose:
# This file contains small reusable helper functions shared across
# multiple parts of the KI pipeline.
#
# Utilities are generic tools used by several modules, such as:
# - standardising datasets
# - formatting KI IDs consistently
#
# These functions are not specific to one workflow and help avoid
# code duplication across scripts.
# ===================================================


library(dplyr)


# ---------------------------------------------------
# 1. Standardise a dataset
# ---------------------------------------------------
# Convert all columns to character and replace blank strings with NA.
# This ensures consistent joins, comparisons, coalescing, and exports
# across all pipeline modules.

standardise_dataset <- function(df) {

  df %>%
    mutate(across(everything(), as.character)) %>%
    mutate(across(everything(), ~ na_if(., "")))
}


# ---------------------------------------------------
# 2. Standardise KI ID format
# ---------------------------------------------------
# Replace "-" with "_" in ki_id to reduce false mismatches
# during joins and comparisons.
#
# If the dataset does not contain a ki_id column, it is returned unchanged.

standardise_ki_id <- function(df) {

  if ("ki_id" %in% names(df)) {
    df <- df %>%
      mutate(ki_id = gsub("-", "_", ki_id))
  }

  df
}

# ---------------------------------------------------
# Global sector list used across the application
# ---------------------------------------------------
# This list is used for:
# - Sector filtering in the app
# - Sector summary tables
# - Sector export tables
# - Validation and harmonisation
# - Plots and summaries

app_sectors <- c(
  "health",
  "nutrition",
  "wash",
  "fs",
  "shelter",
  "cccm",
  "markets",
  "protection",
  "child_protection",
  "gbv",
  "education",
  "logistics",
  "emergency_telecom",
  "early_recovery",
  "mine_action",
  "hlp",
  "aap",
  "cva",
  "livelihoods",
  "agriculture",
  "coordination",
  "im",
  "assessment",
  "m_and_e",
  "urban_program",
  "population",
  "refugee_response",
  "return_reintegration",
  "peacebuilding",
  "governance",
  "social_cohesion",
  "infrastructure",
  "energy",
  "environment",
  "mhpss",
  "disability_inclusion",
  "a_d_inclusion",
  "gender_equality",
  "digital_humanit",
  "innovation",
  "supply_chain",
  "procurement",
  "transportation",
  "security",
  "access",
  "community_engag",
  "drr",
  "cca"
)

# country_list <- rgeoboundaries::geoboundaries()$shapeName
# print(country_list)


country_list <- sort(c(
  "Afghanistan",
  # "United Kingdom","Albania","Algeria","United States","Antarctica",
  # "Antigua & Barbuda","Argentina","Andorra","Angola","Armenia","Netherlands",
  # "Australia","Austria",
  "Azerbaijan",
  # "Bahamas, The","Barbados","Belarus","Belgium",
  # "Belize","Bhutan","Bolivia","Bosnia & Herzegovina","Botswana","Norway",
  "Colombia",
  # "Comoros","Brazil","France",
  "Congo, Dem Rep of the","Congo, Rep of the",
  # "New Zealand","Brunei","Bulgaria",
  "Burkina Faso",
  # "Burundi","Cabo Verde","Cambodia",
  "Cameroon",
  # "Canada","Costa Rica",
  "Cote d'Ivoire",
  # "Croatia","Cuba",
  "Central African Rep","Chad",
  # "Chile","China","Cyprus","Czechia","Denmark","Djibouti","Dominica",
  "Dominican Republic",
  # "Ecuador","Egypt","El Salvador","Equatorial Guinea",
  "Eritrea",
  # "Estonia",
  "Ethiopia",
  # "Fiji","Finland","Gabon","Gambia, The","Morocco",
  "Mozambique",
  # "Namibia",
  "Georgia",
  # "Germany","Ghana","Greece","Greenland","Grenada","Nauru","Guatemala","Nepal","Guinea",
  # "Guinea-Bissau","Guyana",
  "Haiti","Jordan",
  # "Honduras","Hungary","Iceland","Indonesia",
  # "Iran",
  "Iraq",
  "Ireland",
  "Kazakhstan","Kenya",
  # "Kiribati","Korea, North","Korea, South",
  # "Kosovo","Serbia","Seychelles","Sierra Leone","Singapore",
  "Italy",
  # "Jamaica","Japan",
  "Kyrgyzstan","Laos",
  # "Latvia",
  "Lebanon",
  # "Lesotho","Liberia",
  "Libya",
  # "Liechtenstein","Lithuania","Luxembourg","Monaco","Mongolia","Montenegro","Macedonia","Madagascar",
  # "Malawi","Malaysia","Maldives",
  "Mali",
  # "Malta","Marshall Is",
  "Mauritania",
  # "Mauritius",
  # "Mexico","Micronesia, Fed States of",
  "Moldova",
  # "Nicaragua","Oman","Pakistan","Palau",
  # "Panama","Papua New Guinea","Paraguay","Peru","Philippines","Poland","Portugal",
  # "Romania","Russia","Rwanda","Samoa","San Marino","Tonga","Trinidad & Tobago",
  "Tunisia","Turkmenistan",
  # "Sao Tome & Principe","Saudi Arabia",
  "Senegal",
  # "Slovakia","Slovenia","Solomon Is",
  "Somalia",
  # "South Africa",
  "South Sudan",
  # "Spain",
  "Sri Lanka",
  # "St Kitts & Nevis","St Lucia","St Vincent & the Grenadines",
  "Sudan",
  # "Suriname",
  # "Swaziland","Sweden",
  "Switzerland","Syria",
  # "Taiwan",
  "Tajikistan","Tanzania",
  "Thailand",
  # "Timor-Leste","Togo","Tuvalu",
  "Uganda",
  # "Uruguay",
  "Uzbekistan",
  # "Vanuatu",
  # "Vatican City",
  "Venezuela",
  "Vietnam","Zambia","Zimbabwe",
  "Yemen","Ukraine",
  # "Bahrain",
  # "Kuwait","Qatar","United Arab Emirates","Turkey","Israel",
  "Bangladesh",
  # "Burma","India",
  "Benin","Niger","Nigeria",
  # "Abyei","Aksai Chin","CH-IN","Demchok","Dragonja",
  # "Dramana-Shakatoe","Falkland Islands (UK)",
  "Gaza Strip",
  # "Kalapani","Isla Brasilera",
  # "Siachen-Saltoro","Koualou","Liancourt Rocks","No Man's Land","Paracel Is",
  # "Sanafir & Tiran Is.","Senkakus","Spratly Is",
  "West Bank","Western Sahara"
))


read_uploaded_file <- function(path) {

  ext <- tolower(tools::file_ext(path))

  if (ext == "csv") {
    return(
      readr::read_csv(
        path,
        col_types = readr::cols(.default = "c")
      )
    )
  }

  if (ext %in% c("xlsx", "xls")) {
    return(
      readxl::read_excel(path) %>%
        dplyr::mutate(dplyr::across(dplyr::everything(), as.character))
    )
  }

  stop("Unsupported file type. Please upload a CSV or Excel file.")
}

get_download_filename <- function(password, base_filename, ext_no_password = ".csv") {

  password <- trimws(ifelse(is.null(password), "", password))

  if (identical(password, "")) {
    paste0(base_filename, ext_no_password)
  } else {
    paste0(base_filename, ".zip")
  }
}

save_xlsx_with_optional_zip <- function(x, file, password = NULL, base_filename = "data") {

  password <- trimws(ifelse(is.null(password), "", password))

  tmp_dir   <- tempdir()
  xlsx_name <- paste0(base_filename, ".xlsx")
  temp_xlsx <- file.path(tmp_dir, xlsx_name)

  # Always try to create Excel first
  writexl::write_xlsx(x = x, path = temp_xlsx)

  if (!file.exists(temp_xlsx) || file.info(temp_xlsx)$size <= 0) {
    stop("Excel file could not be created.")
  }

  # If no password -> return Excel
  if (identical(password, "")) {

    ok <- file.copy(temp_xlsx, file, overwrite = TRUE)

    if (!ok || !file.exists(file) || file.info(file)$size <= 0) {
      stop("Excel file could not be delivered for download.")
    }

    unlink(temp_xlsx)
    return(invisible(TRUE))
  }

  # If password -> zip Excel
  zip_bin  <- Sys.which("zip")
  zip_name <- paste0(base_filename, ".zip")
  temp_zip <- file.path(tmp_dir, zip_name)

  if (zip_bin == "") {
    stop("System zip command is not available.")
  }

  old_wd <- getwd()
  setwd(tmp_dir)
  on.exit(setwd(old_wd), add = TRUE)

  if (file.exists(temp_zip)) unlink(temp_zip)

  status <- system2(
    command = zip_bin,
    args = c("-j", "-P", password, zip_name, xlsx_name),
    stdout = TRUE,
    stderr = TRUE
  )

  if (!file.exists(temp_zip) || file.info(temp_zip)$size <= 0) {
    stop(
      paste(
        "Could not create protected ZIP.",
        "zip output:",
        paste(status, collapse = " | ")
      )
    )
  }

  ok <- file.copy(temp_zip, file, overwrite = TRUE)

  if (!ok || !file.exists(file) || file.info(file)$size <= 0) {
    stop("ZIP file could not be delivered for download.")
  }

  unlink(temp_xlsx)
  unlink(temp_zip)

  invisible(TRUE)
}

build_sector_outputs_from_ml <- function(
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

  sector_list <- list()

  for (sector in sectors) {
    sector_list[[sector]] <- ML %>%
      dplyr::filter(
        stringr::str_detect(
          dplyr::coalesce(ki_sector_info, ""),
          stringr::regex(paste0("\\b", sector, "\\b"), ignore_case = TRUE)
        )
      ) %>%
      dplyr::select(
        dplyr::any_of(variables_to_keep),
        dplyr::contains(sector)
      )
  }

  sector_list
}




get_download_filename <- function(password, base_filename, ext_no_password = ".csv") {
  password <- trimws(ifelse(is.null(password), "", password))

  if (identical(password, "")) {
    paste0(base_filename, ext_no_password)
  } else {
    paste0(base_filename, ".zip")
  }
}


save_csv_with_optional_zip <- function(data, file, password = NULL, base_filename = "data") {

  password <- trimws(ifelse(is.null(password), "", password))

  # no password -> direct csv
  if (identical(password, "")) {
    readr::write_excel_csv(data, file, na = "")

    if (!file.exists(file) || file.info(file)$size <= 0) {
      stop("CSV export failed.")
    }

    return(invisible(TRUE))
  }

  # temp files
  tmp_dir  <- tempdir()
  csv_name <- paste0(base_filename, ".csv")
  zip_name <- paste0(base_filename, ".zip")

  temp_csv <- file.path(tmp_dir, csv_name)
  temp_zip <- file.path(tmp_dir, zip_name)

  on.exit({
    if (file.exists(temp_csv)) unlink(temp_csv)
    if (file.exists(temp_zip)) unlink(temp_zip)
  }, add = TRUE)

  # write csv first
  readr::write_excel_csv(data, temp_csv, na = "")

  if (!file.exists(temp_csv) || file.info(temp_csv)$size <= 0) {
    stop("Temporary CSV could not be created.")
  }

  zip_bin <- Sys.which("zip")
  if (zip_bin == "") {
    stop("System zip command is not available.")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(tmp_dir)

  if (file.exists(temp_zip)) unlink(temp_zip)

  status <- system2(
    command = zip_bin,
    args = c("-j", "-P", password, zip_name, csv_name),
    stdout = TRUE,
    stderr = TRUE
  )

  if (!file.exists(temp_zip) || file.info(temp_zip)$size <= 0) {
    stop(
      paste(
        "It was not possible to create the password-protected ZIP.",
        "zip output:",
        paste(status, collapse = " | ")
      )
    )
  }

  ok <- file.copy(temp_zip, file, overwrite = TRUE)

  if (!ok || !file.exists(file) || file.info(file)$size <= 0) {
    stop("Protected ZIP was created but could not be copied to the download path.")
  }

  invisible(TRUE)
}

alphabet_vec <- c(
  " ", "0","1","2","3","4","5","6","7","8","9",
  letters,
  LETTERS,
  "ا","ب","ت","ث","ج","ح","خ","د","ذ","ر","ز","س","ش","ص","ض","ط","ظ",
  "ع","غ","ف","ق","ك","ل","م","ن","ه","و","ي",
  "أ","إ","آ","ى","ة","ؤ","ئ",
  "_","-",".",",",";","!","?","(",")","[","]","{","}","/","\\",":","@","#"
)


encrypt_text <- function(text, key = 0, alphabet = alphabet_vec) {
  if (is.null(text) || is.na(text)) return(NA_character_)

  chars <- strsplit(enc2utf8(as.character(text)), "")[[1]]
  n <- length(alphabet)

  encrypted <- sapply(chars, function(ch) {
    idx <- match(ch, alphabet)
    if (is.na(idx)) {
      ch
    } else {
      alphabet[((idx - 1 + key) %% n) + 1]
    }
  })

  paste(encrypted, collapse = "")
}

decrypt_text <- function(text, key = 7, alphabet = alphabet_vec) {
  if (is.null(text) || is.na(text)) return(NA_character_)

  chars <- strsplit(enc2utf8(as.character(text)), "")[[1]]
  n <- length(alphabet)

  decrypted <- sapply(chars, function(ch) {
    idx <- match(ch, alphabet)
    if (is.na(idx)) {
      ch
    } else {
      alphabet[((idx - 1 - key) %% n) + 1]
    }
  })

  paste(decrypted, collapse = "")
}

obfuscate_full_ml_export <- function(df, key = NULL) {

  # If key is NULL or NA -> no obfuscation
  if (is.null(key) || is.na(key)) {
    return(df)
  }

  key_num <- suppressWarnings(as.integer(key))

  if (is.na(key_num) || key_num < 1 || key_num > 999) {
    stop("Obfuscation key must be a number between 1 and 999.")
  }

  # -----------------------------
  # Identify sensitive columns
  # -----------------------------

  # Fixed sensitive columns
  fixed_cols <- c(
    "ki_name",
    "ki_phone_1",
    "ki_phone_2",
    "ki_place_of_work"
  )
  fixed_cols <- intersect(fixed_cols, names(df))

  # Columns containing 'notes'
  notes_cols <- names(df)[grepl("notes", names(df), ignore.case = TRUE)]

  # Columns ending with _daily
  daily_cols <- names(df)[grepl("_daily$", names(df), ignore.case = TRUE)]

  # Columns starting with column_
  column_cols <- names(df)[grepl("^column_", names(df), ignore.case = TRUE)]

  cols_to_obfuscate <- unique(c(
    fixed_cols,
    notes_cols,
    daily_cols,
    column_cols
  ))

  # If no sensitive columns found -> return df unchanged
  if (length(cols_to_obfuscate) == 0) {
    return(df)
  }

  # -----------------------------
  # Obfuscate values
  # -----------------------------

  df_out <- df

  for (col in cols_to_obfuscate) {

    new_col <- paste0("crypto_", col)

    df_out[[new_col]] <- vapply(
      df_out[[col]],
      FUN = function(x) {
        if (is.na(x) || identical(x, "")) {
          return(x)
        } else {
          return(encrypt_text(as.character(x), key = key_num))
        }
      },
      FUN.VALUE = character(1)
    )
  }

  # -----------------------------
  # Remove original sensitive columns
  # -----------------------------

  df_out <- df_out[, setdiff(names(df_out), cols_to_obfuscate), drop = FALSE]

  return(df_out)
}

show_download_security_warning <- function() {
  showNotification(
    "Data protection reminder: after downloading, move the file from your Downloads folder to a safer location, such as a SharePoint folder with controlled access.",
    type = "warning",
    duration = 8
  )
}

process_import_by_user_type <- function(df, user_type, decrypt_key = NULL) {

  if (is.null(df)) {
    return(df)
  }

  # Move fixed sensitive columns before the 4th column
  move_fixed_cols_before_4th <- function(df) {

    fixed_cols <- c(
      "ki_name",
      "ki_phone_1",
      "ki_phone_2",
      "ki_place_of_work"
    )

    fixed_cols <- intersect(fixed_cols, names(df))

    if (length(fixed_cols) == 0) {
      return(df)
    }

    other_cols <- setdiff(names(df), fixed_cols)

    if (length(other_cols) < 3) {
      return(df[, c(other_cols, fixed_cols), drop = FALSE])
    }

    new_order <- c(
      other_cols[1:3],
      fixed_cols,
      other_cols[-(1:3)]
    )

    df[, new_order, drop = FALSE]
  }

  crypto_cols <- names(df)[startsWith(names(df), "crypto_")]

  if (identical(user_type, "explorer")) {

    fixed_cols <- c(
      "ki_name",
      "ki_phone_1",
      "ki_phone_2",
      "ki_place_of_work"
    )
    fixed_cols <- intersect(fixed_cols, names(df))

    notes_cols  <- names(df)[grepl("notes", names(df), ignore.case = TRUE)]
    daily_cols  <- names(df)[grepl("_daily$", names(df), ignore.case = TRUE)]
    column_cols <- names(df)[grepl("^column_", names(df), ignore.case = TRUE)]

    cols_to_blank <- unique(c(
      crypto_cols,
      fixed_cols,
      notes_cols,
      daily_cols,
      column_cols
    ))

    if (length(cols_to_blank) > 0) {
      df[cols_to_blank] <- NA_character_
    }

    if (length(crypto_cols) > 0) {
      names(df) <- sub("^crypto_", "", names(df))
    }

    return(move_fixed_cols_before_4th(df))
  }

  if (identical(user_type, "manager")) {

    df <- decrypt_full_ml_import(
      df = df,
      key = decrypt_key,
      alphabet = alphabet_vec
    )

    return(move_fixed_cols_before_4th(df))
  }

  move_fixed_cols_before_4th(df)
}

decrypt_full_ml_import <- function(df, key = 0, alphabet = alphabet_vec) {

  if (is.null(df) || !is.data.frame(df)) {
    stop("df must be a data frame.")
  }

  # Empty key = 0
  if (is.null(key) || is.na(key) || trimws(as.character(key)) == "") {
    key <- 0
  }

  key <- suppressWarnings(as.integer(key))

  if (is.na(key)) {
    stop("Key must be a valid integer.")
  }

  crypto_cols <- names(df)[grepl("^crypto_", names(df))]

  if (length(crypto_cols) == 0) {
    return(df)
  }

  # Decrypt
  if (key != 0) {
    df <- df %>%
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(crypto_cols),
          ~ vapply(
            .x,
            FUN = function(val) decrypt_text(val, key = key, alphabet = alphabet),
            FUN.VALUE = character(1)
          )
        )
      )
  }

  # Rename crypto_ columns safely
  new_names <- sub("^crypto_", "", crypto_cols)

  for (i in seq_along(crypto_cols)) {
    old <- crypto_cols[i]
    new <- new_names[i]

    # If original column already exists, remove it first
    if (new %in% names(df)) {
      df[[new]] <- NULL
    }

    names(df)[names(df) == old] <- new
  }

  return(df)
}

save_shapefile_with_optional_zip <- function(sf_object, file, password = NULL, base_filename = "layer") {

  password <- trimws(ifelse(is.null(password), "", password))

  tmp_dir <- tempfile(pattern = paste0(base_filename, "_"))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  layer_dir <- file.path(tmp_dir, base_filename)
  dir.create(layer_dir, recursive = TRUE, showWarnings = FALSE)

  shp_path <- file.path(layer_dir, paste0(base_filename, ".shp"))

  on.exit({
    if (dir.exists(tmp_dir)) unlink(tmp_dir, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  sf::st_write(
    sf_object,
    shp_path,
    delete_layer = TRUE,
    quiet = TRUE
  )

  shp_files <- list.files(layer_dir, full.names = TRUE)

  if (length(shp_files) == 0) {
    stop("Shapefile export failed.")
  }

  # No password -> normal ZIP
  if (identical(password, "")) {
    zip::zipr(
      zipfile = file,
      files = shp_files
    )

    if (!file.exists(file) || file.info(file)$size <= 0) {
      stop("ZIP export failed.")
    }

    return(invisible(TRUE))
  }

  # Password-protected ZIP using system zip
  zip_bin <- Sys.which("zip")
  if (zip_bin == "") {
    stop("System zip command is not available.")
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(layer_dir)

  zip_name <- paste0(base_filename, ".zip")
  temp_zip <- file.path(layer_dir, zip_name)

  if (file.exists(temp_zip)) unlink(temp_zip)

  status <- system2(
    command = zip_bin,
    args = c(
      "-j",
      "-P", password,
      zip_name,
      basename(shp_files)
    ),
    stdout = TRUE,
    stderr = TRUE
  )

  if (!file.exists(temp_zip) || file.info(temp_zip)$size <= 0) {
    stop(
      paste(
        "It was not possible to create the password-protected ZIP.",
        "zip output:",
        paste(status, collapse = " | ")
      )
    )
  }

  ok <- file.copy(temp_zip, file, overwrite = TRUE)

  if (!ok || !file.exists(file) || file.info(file)$size <= 0) {
    stop("Protected ZIP was created but could not be copied to the download path.")
  }

  invisible(TRUE)
}

write_kobo_media_file <- function(df, filename = "Masterlist.csv") {
  tmp_dir <- tempdir()
  out_path <- file.path(tmp_dir, filename)

  readr::write_excel_csv(
    df,
    out_path,
    na = ""
  )

  out_path
}

`%||%` <- function(a, b) if (!is.null(a)) a else b

upload_replace_kobo_media <- function(token,
                                      asset_uid,
                                      media_path,
                                      kobo_base = "https://kobo.impact-initiatives.org",
                                      file_type = "form_media",
                                      description = "default",
                                      verbose = TRUE) {
  requireNamespace("httr2", quietly = TRUE)
  requireNamespace("jsonlite", quietly = TRUE)
  requireNamespace("curl", quietly = TRUE)

  stopifnot(is.character(token), length(token) == 1, nzchar(token))
  stopifnot(is.character(asset_uid), length(asset_uid) == 1, nzchar(asset_uid))
  stopifnot(is.character(media_path), length(media_path) == 1, file.exists(media_path))
  stopifnot(is.character(kobo_base), length(kobo_base) == 1, nzchar(kobo_base))

  kobo_base <- sub("/+$", "", trimws(kobo_base))
  target_name <- basename(media_path)
  files_url <- paste0(kobo_base, "/api/v2/assets/", asset_uid, "/files/")
  auth_header <- paste("Token", token)

  file_info <- file.info(media_path)
  if (is.na(file_info$size) || file_info$size == 0) {
    stop("The media file exists but is empty: ", media_path)
  }

  if (verbose) {
    message("Kobo base: ", kobo_base)
    message("Asset UID: ", asset_uid)
    message("Files URL: ", files_url)
    message("Target filename: ", target_name)
  }

  stage <- "initializing"

  tryCatch({

    # ---- List current files
    stage <- "listing existing files"

    files_resp <- httr2::request(files_url) |>
      httr2::req_headers(Authorization = auth_header) |>
      httr2::req_timeout(seconds = 60) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()

    if (httr2::resp_status(files_resp) != 200) {
      stop(
        "Failed to list files. Status: ", httr2::resp_status(files_resp),
        "\nBody:\n", httr2::resp_body_string(files_resp)
      )
    }

    files <- httr2::resp_body_json(files_resp)
    results <- if (!is.null(files$results)) files$results else files

    # ---- Delete existing file(s) with same filename
    stage <- "deleting existing matching files"

    matches <- Filter(function(x) {
      !is.null(x$metadata$filename) && identical(x$metadata$filename, target_name)
    }, results)

    deleted <- character(0)

    if (length(matches) == 0) {
      if (verbose) message("No existing file found with name: ", target_name)
    } else {
      for (m in matches) {
        del_resp <- httr2::request(m$url) |>
          httr2::req_headers(Authorization = auth_header) |>
          httr2::req_method("DELETE") |>
          httr2::req_timeout(seconds = 60) |>
          httr2::req_error(is_error = function(resp) FALSE) |>
          httr2::req_perform()

        del_status <- httr2::resp_status(del_resp)

        if (!del_status %in% c(200, 202, 204)) {
          stop(
            "Failed to delete existing file.\n",
            "Delete URL: ", m$url, "\n",
            "Status: ", del_status, "\n",
            "Body:\n", httr2::resp_body_string(del_resp)
          )
        }

        if (verbose) message("Deleted ", target_name, " status: ", del_status)
        deleted <- c(deleted, m$uid %||% m$url)
      }
    }

    # ---- Upload new media file
    stage <- "uploading new media file"

    meta_json <- jsonlite::toJSON(list(filename = target_name), auto_unbox = TRUE)

    upload_resp <- httr2::request(files_url) |>
      httr2::req_headers(Authorization = auth_header) |>
      httr2::req_method("POST") |>
      httr2::req_timeout(seconds = 60) |>
      httr2::req_body_multipart(
        content = curl::form_file(media_path),
        file_type = file_type,
        description = description,
        metadata = meta_json
      ) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()

    upload_status <- httr2::resp_status(upload_resp)
    upload_body_txt <- httr2::resp_body_string(upload_resp)

    if (verbose) {
      message("Upload status: ", upload_status)
      message(upload_body_txt)
    }

    if (!upload_status %in% c(200, 201)) {
      stop(
        "Upload failed. Status: ", upload_status,
        "\nBody:\n", upload_body_txt
      )
    }

    # ---- Verify upload exists now
    stage <- "verifying uploaded media file"

    files_resp2 <- httr2::request(files_url) |>
      httr2::req_headers(Authorization = auth_header) |>
      httr2::req_timeout(seconds = 60) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()

    if (httr2::resp_status(files_resp2) != 200) {
      stop(
        "Failed to verify upload. Status: ", httr2::resp_status(files_resp2),
        "\nBody:\n", httr2::resp_body_string(files_resp2)
      )
    }

    files2 <- httr2::resp_body_json(files_resp2)
    results2 <- if (!is.null(files2$results)) files2$results else files2

    matches2 <- Filter(function(x) {
      !is.null(x$metadata$filename) && identical(x$metadata$filename, target_name)
    }, results2)

    if (length(matches2) == 0) {
      stop("Upload appeared to succeed, but the file was not found during verification.")
    }

    if (verbose) {
      message("After upload, found ", length(matches2), " file(s) named ", target_name)
      if (length(matches2) > 1) {
        message("Warning: more than one file found with the same filename after upload.")
      }
      message("UID:     ", matches2[[1]]$uid)
      message("Hash:    ", matches2[[1]]$metadata$hash)
      message("Created: ", matches2[[1]]$date_created)
    }

    list(
      kobo_base = kobo_base,
      asset_uid = asset_uid,
      media_path = media_path,
      target_name = target_name,
      deleted = deleted,
      upload_status = upload_status,
      upload_response = httr2::resp_body_json(upload_resp),
      verified_matches = matches2,
      verified_count = length(matches2),
      files_next = files2[["next"]] %||% NULL
    )

  }, error = function(e) {
    stop(
      paste0(
        "Kobo media update failed.\n",
        "Stage: ", stage, "\n",
        "Kobo base: ", kobo_base, "\n",
        "Asset UID: ", asset_uid, "\n",
        "Filename: ", target_name, "\n",
        "Error: ", conditionMessage(e)
      )
    )
  })
}
