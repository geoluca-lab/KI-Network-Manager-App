######## functions  ########  ######## ######## ######## ######## ######## ######## ######## ######## ########
make_curve <- function(x1, y1, x2, y2, curvature = 0.2, n = 50) {

  # Midpoint
  mx <- (x1 + x2) / 2
  my <- (y1 + y2) / 2

  # Perpendicular offset for curve
  dx <- x2 - x1
  dy <- y2 - y1

  cx <- mx - curvature * dy
  cy <- my + curvature * dx

  # Create curve points
  t <- seq(0, 1, length.out = n)

  x <- (1 - t)^2 * x1 + 2 * (1 - t) * t * cx + t^2 * x2
  y <- (1 - t)^2 * y1 + 2 * (1 - t) * t * cy + t^2 * y2

  st_linestring(cbind(x, y))
}

#### make referral lines ####
make_referral_lines <- function(ML_with_valid_coordinates) {

  result <- tryCatch({

    # -------------------------
    # Checks
    # -------------------------
    if (!"ki_referred_by" %in% names(ML_with_valid_coordinates) ||
        length(ML_with_valid_coordinates$ki_referred_by) == 0) {

      msg <- "No referral information available for mapping at all."

      return(list(
        lines_sf = NULL,
        data = NULL,
        summary = data.frame(
          total_rows = nrow(ML_with_valid_coordinates),
          total_referral_values = 0,
          valid_referring_kis = 0,
          traced_lines = 0
        ),
        messages = list(
          global_message = msg,
          lines_message = "0 referral lines traced.",
          error_message = NULL
        )
      ))
    }

    # -------------------------
    # Drop geometry
    # -------------------------
    ML_with_valid_coordinates <- ML_with_valid_coordinates %>%
      sf::st_drop_geometry()

    # -------------------------
    # Extract referring KIs
    # -------------------------
    kis_that_referred <- data.frame(
      referring_ki = ML_with_valid_coordinates$ki_referred_by
    )

    total_referral_values <- nrow(kis_that_referred)

    kis_that_referred <- kis_that_referred %>%
      dplyr::left_join(
        ML_with_valid_coordinates %>%
          dplyr::select(ki_id, lon, lat, parse_status, within_country_buffer),
        by = c("referring_ki" = "ki_id")
      )

    # -------------------------
    # Keep only valid referrers
    # -------------------------
    valid_gps_kis_that_referred <- kis_that_referred %>%
      dplyr::filter(parse_status == "ok", within_country_buffer == TRUE)

    valid_referring_kis <- nrow(valid_gps_kis_that_referred)

    if (valid_referring_kis == 0) {
      msg <- "No KIs that referred with valid GPS coordinates."

      return(list(
        lines_sf = NULL,
        data = valid_gps_kis_that_referred,
        summary = data.frame(
          total_rows = nrow(ML_with_valid_coordinates),
          total_referral_values = total_referral_values,
          valid_referring_kis = 0,
          traced_lines = 0
        ),
        messages = list(
          global_message = msg,
          lines_message = "0 referral lines traced.",
          error_message = NULL
        )
      ))
    }

    # -------------------------
    # Join referred KI coords
    # -------------------------
    valid_gps_kis_that_referred <- valid_gps_kis_that_referred %>%
      dplyr::select(referring_ki, lon, lat) %>%
      dplyr::rename(lat_ref = lat, lon_ref = lon) %>%
      dplyr::left_join(
        ML_with_valid_coordinates %>%
          dplyr::select(ki_referred_by, lon, lat, ki_id),
        by = c("referring_ki" = "ki_referred_by")
      ) %>%
      dplyr::mutate(
        info = paste0(referring_ki, " referred us to ", ki_id)
      )

    # Optional safety: keep only complete coordinate pairs
    valid_gps_kis_that_referred <- valid_gps_kis_that_referred %>%
      dplyr::filter(
        !is.na(lon_ref), !is.na(lat_ref),
        !is.na(lon), !is.na(lat)
      )

    traced_lines <- nrow(valid_gps_kis_that_referred)

    if (traced_lines == 0) {
      msg <- "Referral information exists, but no complete coordinate pairs were found to trace lines."

      return(list(
        lines_sf = NULL,
        data = valid_gps_kis_that_referred,
        summary = data.frame(
          total_rows = nrow(ML_with_valid_coordinates),
          total_referral_values = total_referral_values,
          valid_referring_kis = valid_referring_kis,
          traced_lines = 0
        ),
        messages = list(
          global_message = msg,
          lines_message = "0 referral lines traced.",
          error_message = NULL
        )
      ))
    }

    # -------------------------
    # Create curved lines
    # -------------------------
    lines_sf <- valid_gps_kis_that_referred %>%
      dplyr::mutate(
        geometry = purrr::pmap(
          list(lon_ref, lat_ref, lon, lat),
          \(x1, y1, x2, y2) {
            make_curve(
              x1, y1, x2, y2,
              curvature = runif(1, -0.25, 0.25)
            )
          }
        )
      ) %>%
      sf::st_as_sf(crs = 4326)

    list(
      lines_sf = lines_sf,
      data = valid_gps_kis_that_referred,
      summary = data.frame(
        total_rows = nrow(ML_with_valid_coordinates),
        total_referral_values = total_referral_values,
        valid_referring_kis = valid_referring_kis,
        traced_lines = traced_lines
      ),
      messages = list(
        global_message = "Referral line processing completed successfully.",
        lines_message = paste0(traced_lines, " referral lines traced."),
        error_message = NULL
      )
    )

  }, error = function(e) {

    list(
      lines_sf = NULL,
      data = NULL,
      summary = NULL,
      messages = list(
        global_message = "Referral lines could not be created.",
        lines_message = "0 referral lines traced.",
        error_message = e$message
      )
    )
  })

  return(result)
}


### validate gps
### -----------------------------------------------------------
### FUNCTION: validate_ki_gps
### -----------------------------------------------------------
# Purpose:
# This function validates, parses, and spatially checks GPS coordinates
# contained in a dataset of Key Informants (KI).
#
# It supports multiple coordinate formats (decimal and DMS), identifies
# invalid or empty entries, and optionally verifies whether coordinates
# fall within a specified country boundary (with a configurable buffer).
#
# Outputs:
# - Cleaned dataset with valid coordinates
# - sf object for mapping
# - Lists of invalid and out-of-country points
# - Summary statistics
# - Structured messages for user feedback
#
# Inputs:
# - df: input dataframe
# - gps_col: column containing GPS coordinates
# - id_col: unique identifier column
# - country_name: optional country/territory name for spatial validation
# - buffer_km: buffer distance (km) applied around country boundary
#
# Notes:
# - Strict validation is applied: invalid or out-of-country points are excluded
# - Designed for operational use in mapping workflows (e.g. Shiny app)
### -----------------------------------------------------------

validate_ki_gps <- function(df,
                            gps_col = "ki_gps",
                            id_col = "ki_id",
                            country_name = country_name,
                            buffer_km = 10) {

  library(dplyr)
  library(stringr)
  library(tidyr)
  library(sf)

  # -------------------------
  # 1. Input validation
  # Ensure required columns exist
  # -------------------------
  if (!gps_col %in% names(df)) {
    stop(sprintf("Column '%s' not found in dataframe.", gps_col))
  }

  if (!id_col %in% names(df)) {
    stop(sprintf("Column '%s' not found in dataframe.", id_col))
  }

  # -------------------------
  # 2. GPS parsing function
  # Handles:
  # - Empty values
  # - Decimal coordinates (lat, lon)
  # - DMS format (degrees, minutes, seconds)
  # Also:
  # - Detects and fixes swapped coordinates
  # - Validates coordinate ranges
  # -------------------------
  parse_gps_sf <- function(x) {

    # Empty or missing values
    if (length(x) == 0 || is.na(x) || str_trim(x) == "") {
      return(data.frame(lat = NA_real_, lon = NA_real_, parse_status = "empty"))
    }

    x <- str_trim(as.character(x))

    # ---- DMS format ----
    if (isTRUE(str_detect(x, "°"))) {

      parts <- str_extract_all(
        x,
        "\\d+°\\s*\\d+'\\s*\\d+(?:\\.\\d+)?\"\\s*[NSEW]"
      )[[1]]

      if (length(parts) < 2) {
        return(data.frame(lat = NA_real_, lon = NA_real_, parse_status = "invalid"))
      }

      dms_to_dec <- function(dms) {
        nums <- as.numeric(str_extract_all(dms, "\\d+(?:\\.\\d+)?")[[1]])
        if (length(nums) < 3) return(NA_real_)

        dec <- nums[1] + nums[2] / 60 + nums[3] / 3600
        if (str_detect(dms, "[SW]")) dec <- -dec

        dec
      }

      lat <- dms_to_dec(parts[1])
      lon <- dms_to_dec(parts[2])

    } else {

      # ---- Decimal format ----
      nums <- str_extract_all(x, "-?\\d+(?:\\.\\d+)?")[[1]]
      nums <- as.numeric(nums)

      if (length(nums) < 2) {
        return(data.frame(lat = NA_real_, lon = NA_real_, parse_status = "invalid"))
      }

      lat <- nums[1]
      lon <- nums[2]
    }

    # ---- Fix swapped coordinates ----
    if (!is.na(lat) && !is.na(lon) && abs(lat) > 90 && abs(lon) <= 90) {
      tmp <- lat
      lat <- lon
      lon <- tmp
    }

    # ---- Final validation ----
    if (is.na(lat) || is.na(lon) || abs(lat) > 90 || abs(lon) > 180) {
      return(data.frame(lat = NA_real_, lon = NA_real_, parse_status = "invalid"))
    }

    data.frame(lat = lat, lon = lon, parse_status = "ok")
  }

  # -------------------------
  # 3. Apply parsing to dataset
  # -------------------------
  out <- df %>%
    mutate(.gps_raw = .data[[gps_col]]) %>%
    mutate(.parsed = lapply(.gps_raw, parse_gps_sf)) %>%
    unnest(.parsed)

  # -------------------------
  # 4. Summary statistics (pre-spatial)
  # -------------------------
  summary_tbl <- out %>%
    summarise(
      total_rows = n(),
      empty_gps = sum(parse_status == "empty", na.rm = TRUE),
      non_empty_gps = sum(parse_status != "empty", na.rm = TRUE),
      valid_format_coords = sum(parse_status == "ok", na.rm = TRUE),
      invalid_coords = sum(parse_status == "invalid", na.rm = TRUE)
    )

  invalid <- out %>%
    filter(parse_status == "invalid") %>%
    select(all_of(id_col), all_of(gps_col))

  # -------------------------
  # 5. STOP conditions
  # -------------------------
  if (summary_tbl$non_empty_gps == 0) {
    stop("All coordinate fields are empty. No spatial data can be created.")
  }

  if (summary_tbl$valid_format_coords == 0) {
    stop(
      paste0(
        "All provided coordinates are invalid. Invalid KI_IDs: ",
        paste(invalid[[id_col]], collapse = ", ")
      )
    )
  }

  # -------------------------
  # 6. Keep only valid coordinates
  # -------------------------
  valid_data <- out %>%
    filter(parse_status == "ok")

  sf_data <- valid_data %>%
    st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)

  # -------------------------
  # 7. Optional country validation
  # - Applies buffer around country boundary
  # - Flags and removes points outside buffer
  # -------------------------
  outside_country <- NULL

  if (!is.null(country_name)) {

    country_poly <- rgeoboundaries::geoboundaries(country_name, type = "simplified")

    # Determine appropriate UTM projection for buffering
    mean_lon <- mean(sf_data$lon, na.rm = TRUE)
    mean_lat <- mean(sf_data$lat, na.rm = TRUE)

    utm_zone <- floor((mean_lon + 180) / 6) + 1
    utm_crs <- ifelse(mean_lat >= 0, 32600 + utm_zone, 32700 + utm_zone)

    country_poly_utm <- st_transform(country_poly, utm_crs)
    country_buffer_utm <- st_buffer(country_poly_utm, dist = buffer_km * 1000)
    country_buffer <- st_transform(country_buffer_utm, 4326)

    inside_buffer <- st_intersects(sf_data, country_buffer, sparse = FALSE)[, 1]

    sf_data <- sf_data %>%
      mutate(within_country_buffer = inside_buffer)

    outside_country <- sf_data %>%
      filter(!within_country_buffer) %>%
      st_drop_geometry() %>%
      select(all_of(id_col), all_of(gps_col), lat, lon)

    summary_tbl <- summary_tbl %>%
      mutate(
        inside_country_buffer = sum(inside_buffer),
        outside_country_buffer = sum(!inside_buffer)
      )

    # Strict approach: remove points outside buffer
    sf_data <- sf_data %>%
      filter(within_country_buffer == TRUE)
  }

  # -------------------------
  # 8. Prepare outputs
  # -------------------------
  valid_data <- sf_data %>% st_drop_geometry()

  # -------------------------
  # 9. Generate user messages
  # -------------------------
  msg_invalid <- if (nrow(invalid) > 0) {
    paste0(
      nrow(invalid),
      " invalid coordinates detected. KI_IDs: ",
      paste(invalid[[id_col]], collapse = ", ")
    )
  } else {
    "No invalid coordinates detected."
  }

  msg_valid <- paste0(nrow(valid_data), " coordinates correctly registered.")
  msg_empty <- paste0(summary_tbl$empty_gps, " empty coordinate fields skipped.")

  if (!is.null(country_name) && !is.null(outside_country) && nrow(outside_country) > 0) {
    msg_country <- paste0(
      nrow(outside_country),
      " points fall outside the ", country_name,
      " boundary buffer (", buffer_km, " km). KI_IDs: ",
      paste(outside_country[[id_col]], collapse = ", ")
    )
  } else if (!is.null(country_name)) {
    msg_country <- paste0(
      "All valid points fall within the ", country_name,
      " boundary buffer (", buffer_km, " km)."
    )
  } else {
    msg_country <- "No country boundary check applied."
  }

  msg_global <- "Coordinate processing completed successfully."

  messages <- list(
    invalid_message = msg_invalid,
    valid_message = msg_valid,
    empty_message = msg_empty,
    country_message = msg_country,
    global_message = msg_global
  )

  # -------------------------
  # 10. Return structured output
  # -------------------------
  return(list(
    data = valid_data,
    sf = sf_data,
    invalid = invalid,
    outside_country = outside_country,
    summary = summary_tbl,
    messages = messages
  ))
}


prepare_map_data <- function(
    df,
    country_name = NULL,
    map_yes_no = TRUE,
    gps_col = "ki_gps",
    id_col = "ki_id",
    buffer_km = 10
) {

  messages <- character()

  if (!isTRUE(map_yes_no)) {
    messages <- c(messages, "[MAP0] Map creation skipped by user option.")

    return(list(
      points_sf = NULL,
      referral_lines_sf = NULL,
      gps_check = NULL,
      referral_summary = NULL,
      messages = messages
    ))
  }

  gps_check <- validate_ki_gps(
    df = df,
    gps_col = gps_col,
    id_col = id_col,
    country_name = country_name,
    buffer_km = buffer_km
  )

  messages <- c(
    messages,
    paste0("[MAP1] ", gps_check$messages$global_message),
    paste0("[MAP2] ", gps_check$messages$valid_message),
    paste0("[MAP3] ", gps_check$messages$empty_message),
    paste0("[MAP4] ", gps_check$messages$invalid_message),
    paste0("[MAP5] ", gps_check$messages$country_message)
  )

  referral_check <- make_referral_lines(gps_check$sf)

  if (!is.null(referral_check$messages$global_message)) {
    messages <- c(messages, paste0("[MAP6] ", referral_check$messages$global_message))
  }

  if (!is.null(referral_check$messages$lines_message)) {
    messages <- c(messages, paste0("[MAP7] ", referral_check$messages$lines_message))
  }

  if (!is.null(referral_check$messages$error_message)) {
    messages <- c(messages, paste0("[MAP8] ", referral_check$messages$error_message))
  }

  messages <- c(messages, "[MAP9] Administrative boundaries are loaded only if selected in the Map tab.")

  list(
    points_sf = gps_check$sf,
    referral_lines_sf = referral_check$lines_sf,
    gps_check = gps_check,
    referral_summary = referral_check$summary,
    messages = messages
  )
}
