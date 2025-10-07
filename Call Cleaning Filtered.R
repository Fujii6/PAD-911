# ====================================================
# Title:       Analysis on 911 Calls
# Author:      Yui Fujii
# Date:        2025-04-17
# Update:      2025-08-31
# Description: We want to make a comparison between 911 and
#              311 calls. This is our first process to clean
#              911 data.
# ====================================================

pacman::p_load(
  rio,                                     # to import data
  here,                                    # to locate files
  skimr,                                   # Provides summary statistics, Data type info, visual summaries
  dplyr,                                   # Data manipulation > Filtering, Transformation, Joining, etc.
  tidyverse,                               # to clean, handle, and plot the data (includes ggplot2 package)
  hms,                                     # Converts variables into time
  stringr,
  purrr,
  readxl,
  httr,
  jsonlite,
  writexl,
  tidyr,
  progress,
  tidygeocoder,
  esri2sf,
  sf,
  lubridate
)

#***************IMPORTANT NOTE*********************
#  Please be aware that this is only a one time run and will not have to be ran again UNLESS you need to change how to clean the 2022-2025 911 Call Data.

# ===========================================
# Import, Clean, and Save PAD 911 Call Data
# ===========================================

# --------------
# File Paths
# --------------
    # Define the Excel file path using here()
    file_path <- file.path(Sys.getenv("USERPROFILE"),
                              "Policing Alternatives & Diversion Initiative",
                              "Atlanta-Fulton Co. Pre-Arrest Diversion Initiative Team Site - Documents",
                              "Monthly Reporting Data", "Data","911", "Raw", "2022_2025 PAD Data.xlsx" )

    save_path <- file.path(Sys.getenv("USERPROFILE"),
                           "Policing Alternatives & Diversion Initiative",
                           "Atlanta-Fulton Co. Pre-Arrest Diversion Initiative Team Site - Documents",
                           "Monthly Reporting Data", "Data","911", "Clean", "ALLpolicecalls.csv" )


# -----------------------
# Import Excel Sheets
# -----------------------

    # Get the sheet names
    sheet_names <- excel_sheets(file_path)

    # Read and combine all sheets into one data frame
    calls <- map_dfr(
      sheet_names,
      ~ read_excel(file_path, sheet = .x)
      #,
      #.id = "sheet_name"
    )

# ---------------------
# Cleaning Pipeline
# ---------------------

  calls_clean <- calls %>%


    # Step 1: Replace "NULL" strings with NA in all character columns
      mutate(across(where(is.character), ~ na_if(.x, "NULL"))) %>%


    # Step 2: Convert time in days to minutes, create clean columns & Convert Incident Date to Date
      mutate(
        Pending_min_clean = as.numeric(`Pending Time`) * 1440,
        Enroute_min_clean = as.numeric(`Enroute Time`) * 1440,
        Scene_min_clean   = as.numeric(`On Scene Time`) * 1440,
        Date              = as.Date(`Incident Date`, format = "%m/%d/%Y"),
        `Area Name` = as.character(`Area Name`)
      ) %>%


    # Step 3: Replace "-" with NA in time columns
      mutate(
        Pending_min_clean = ifelse(str_detect(as.character(Pending_min_clean), "-"), NA_real_, Pending_min_clean),
        Enroute_min_clean = ifelse(str_detect(as.character(Enroute_min_clean), "-"), NA_real_, Enroute_min_clean),
        Scene_min_clean = ifelse(str_detect(as.character(Scene_min_clean), "-"), NA_real_, Scene_min_clean)
      ) %>%


    # Step 4: Replace entries with invalid hours (>= 24) with NA
      mutate(
        Pending_min = case_when(
          !is.na(Pending_min_clean) & as.numeric(substr(as.character(Pending_min_clean), 1, 2)) >= 3600 ~ NA_real_,
          TRUE ~ Pending_min_clean
        ),
        Enroute_min = case_when(
          !is.na(Enroute_min_clean) & as.numeric(substr(as.character(Enroute_min_clean), 1, 2)) >= 3600 ~ NA_real_,
          TRUE ~ Enroute_min_clean
        ),
        Scene_min = case_when(
          !is.na(Scene_min_clean) & as.numeric(substr(as.character(Scene_min_clean), 1, 2)) >= 3600 ~ NA_real_,
          TRUE ~ Scene_min_clean
        )
      ) %>%


    # Step 5: Replace 0 values with NA in Enroute_mins if that column exists
      mutate(
        Enroute_min = ifelse(Enroute_min == 0, NA_real_, Enroute_min)
      ) %>%


    # Step 6: Set Pending_min_clean to NA if Enroute and Scene are both NA
      mutate(
        Pending_min = ifelse(
          is.na(Enroute_min) & is.na(Scene_min),
          NA_real_,
          Pending_min
        )
      ) %>%


    #Step 7: Create a call to arrival column to show total True Enroute time
      # Add Pending and Enroute time
      mutate(
        call_to_arrival = rowSums(cbind(Pending_min, Enroute_min), na.rm = TRUE),
        call_to_arrival = ifelse(call_to_arrival == 0, NA, call_to_arrival)
      ) %>%


    #Step 8: Create a call to arrival column to show total True Officer time
      # Add Enroute and On-Scene time
      mutate(
        officer_min = rowSums(cbind(Enroute_min, Scene_min), na.rm = TRUE),
        officer_min = ifelse(officer_min == 0, NA, officer_min)
      ) %>%


    # Step 9: Add total_mins column (assuming Call_mins is already numeric)
      mutate(
        total_min = rowSums(cbind(Pending_min, Enroute_min, Scene_min), na.rm = TRUE),
        total_min = ifelse(
          is.na(Pending_min) & is.na(Enroute_min) & is.na(Scene_min),
          NA_real_, total_min
        ),
        total_min = ifelse(total_min == 0, NA_real_, total_min)
      ) %>%


    # Step 10: Simplify Column names
      rename(Priority          = `Final Incident Priority`,
             Area              = `Area Name`,
            `Type Description` = `Final Incident Type Description`)


# -------------------
# Column Pruning
# -------------------
    calls_clean <- calls_clean %>%
      select(#-`sheet_name`,
        -`Pending Time`, -`Enroute Time`, -`On Scene Time`, -Pending_min_clean, -Enroute_min_clean,
             -Scene_min_clean)


# -----------------------------------------------------------------------------
# Save Cleaned Data
# -----------------------------------------------------------------------------


    all_calls <- write_csv(calls_clean, save_path)


### 1. Filtering Calls -----------------------------------------------------


    # Step 1: Define Incident Types and Sources
    incident_types <- c(
    "CRIMINAL TRESPASS / PANHANDLING",
    "SUSPICIOUS PERSON",
    "DEMENTED PERSON",
    "DRUNK/DISORDERLY PERSON",
    "ILLEGAL DRUGS",
    "ILLEGAL ALCOHOL",
    "ILLEGAL DRUGS/ALCOHOL",
    "LARCENY (SHOPLIFTER)",
    "PUBLIC INDECENCY",
    "SOLICITING FOR SEX"
  )

  call_sources <- c("911", "PHONE", "TEXT")



  # Step 2: Filter incidents by type and source
  allcalls_selected <- all_calls %>%
    filter(`Type Description` %in% incident_types)

  allcalls_selected <- allcalls_selected %>%
    filter(`Call Source` %in% call_sources)

  # Step 3: Classify dispositions
  allcalls_selected <- allcalls_selected %>%
    mutate(
      `Disposition Type` = case_when(
        str_detect(`Disposition Description`, regex("PERSON GONE", ignore_case = TRUE)) ~ "Person Gone",
        str_detect(`Disposition Description`, regex("CANT LOCATE ADDRESS", ignore_case = TRUE)) ~ "Person Gone",
        str_detect(`Disposition Description`, regex("NO ARREST/ NO REPORT", ignore_case = TRUE)) ~ "No Report",
        str_detect(`Disposition Description`, regex("CANCEL CALL", ignore_case = TRUE)) ~ "Canceled Call",
        str_detect(`Disposition Description`, regex("ARREST|CITATION", ignore_case = TRUE)) ~ "Arrest",
        str_detect(`Disposition Description`, regex("REPORT MADE", ignore_case = TRUE)) ~ "Report Made",
        str_detect(`Disposition Description`, regex("TRANSFER RESPONSIBILITY ", ignore_case = TRUE)) ~ "Ambulance/Fire Dept",

        TRUE ~ "Miscellaneous"
      )
    )

  # Step 4: Remove weekends (Sat/Sun) and closed hours (< 7 AM)
  allcalls_selected <- allcalls_selected %>%
    mutate(
      # assume Incident Date is already Eastern time, just set tz
      local_time   = force_tz(`Incident Date`, "America/New_York"),
      hour_local   = hour(local_time),
      weekday      = wday(local_time, label = TRUE, abbr = FALSE),
      `Office Hours` = case_when(
        wday(local_time) %in% c(1, 7) ~ "Outside",                 # weekends
        hour_local < 7 | hour_local >= 24 ~ "Outside",             # outside hours
        TRUE ~ "During"
      )
    ) %>%
    select(-local_time, -weekday, -hour_local)

### 2. Cleaning Addresses --------------------------------------------------

  allcalls_selected <- allcalls_selected %>%
    mutate(CleanedAddress = tolower(Location)) %>%
    mutate(CleanedAddress = gsub("/", " & ", CleanedAddress)) %>%  # Handle slashes first
    mutate(CleanedAddress = gsub("[[:punct:]&&[^&]]", "", CleanedAddress)) %>%
    mutate(CleanedAddress = gsub("po\\s*box", "", CleanedAddress, ignore.case = TRUE)) %>%
    mutate(CleanedAddress = gsub("(\\d+)(th|rd|nd|st)\\b", "\\1", CleanedAddress)) %>%
    mutate(CleanedAddress = gsub("([[:alpha:]])([[:digit:]])", "\\1 \\2", CleanedAddress)) %>%
    mutate(CleanedAddress = gsub("([[:digit:]])([[:alpha:]])", "\\1 \\2", CleanedAddress)) %>%
    mutate(CleanedAddress = str_squish(CleanedAddress))



### 3. Geocoding Addresses -------------------------------------------------


  # Step 1: Get valid addresses
  #address_sample <- allcalls_selected$CleanedAddress %>%
  #  na.omit() %>%
  #  trimws()
#
  ## Step 2: Progress bar
  #pb <- progress_bar$new(
  #  format = "  Geocoding [:bar] :current/:total :percent in :elapsed",
  #  total = length(address_sample),
  #  clear = FALSE, width = 60
  #)
#
  ## Step 3: Define ArcGIS geocoding function
  #geocode_address <- function(address) {
  #  res <- GET(
  #    url = "https://arcgis.atlantaregional.com/arcgis/rest/services/AddressLocator_2024_WGS84/GeocodeServer/findAddressCandidates",
  #    query = list(
  #      SingleLine = address,
  #      f = "json",
  #      outFields = "*"
  #    )
  #  )
#
  #  pb$tick()
#
  #  content_data <- fromJSON(content(res, "text", encoding = "UTF-8"))
  #  if (length(content_data$candidates) > 0) {
  #    best <- content_data$candidates[1, ]
  #    tibble(
  #      input_address = address,
  #      matched_address = best$address,
  #      score = best$score,
  #      lon = best$location$x,
  #      lat = best$location$y
  #    )
  #  } else {
  #    tibble(
  #      input_address = address,
  #      matched_address = NA,
  #      score = NA,
  #      lon = NA,
  #      lat = NA
  #    )
  #  }
  #}
#
  ## Step 4: Run ArcGIS geocoding
  #geocoded_results <- address_sample %>%
  #  map_dfr(geocode_address)
#
  ## Add ID to the row to prevent duplication
  #geocoded_results <- geocoded_results %>%
  #  mutate(row_id = row_number())
#
  ## Step 5: Retry failed lookups using OSM
  #failed_df <- geocoded_results %>%
  #  filter(is.na(lat)) %>%
  #  select(row_id, input_address)
#
  ## Run OSM Geocoder
  #failed_osm <- failed_df %>%
  #  geocode(address = input_address, method = "osm", lat = lat, long = lon, verbose = TRUE)
#
  ## Step 6: Merge OSM results
  #geocoded_results_updated <- geocoded_results %>%
  #  left_join(failed_osm %>% select(row_id, lat_osm = lat, lon_osm = lon), by = "row_id") %>%
  #  mutate(
  #    lat = coalesce(lat, lat_osm),
  #    lon = coalesce(lon, lon_osm)
  #  ) %>%
  #  select(-lat_osm, -lon_osm)  # remove temp column
#
#
  ## Step 7: Create address lookup
  #geocoded_lookup <- geocoded_results_updated %>%
  #  distinct(input_address, lat, lon)
#
  ## Step 8: Attach lat/lon back to dataset
  #allcalls_selected$lat <- geocoded_lookup$lat[match(allcalls_selected$CleanedAddress,
  #                                                   geocoded_lookup$input_address)]
  #allcalls_selected$lon <- geocoded_lookup$lon[match(allcalls_selected$CleanedAddress,
  #                                                   geocoded_lookup$input_address)]
#
#
  #sum(is.na(allcalls_selected$lat))
#

  # Step 1: Get valid addresses
  address_sample <- allcalls_selected$CleanedAddress %>%
    na.omit() %>%
    trimws()

  # Step 2: Resume if progress exists
  progress_file <- "geocode_progress.csv"
  if (file.exists(progress_file)) {
    geocoded_results <- read_csv(progress_file, show_col_types = FALSE)
    done_addresses <- geocoded_results$input_address
    address_sample <- setdiff(address_sample, done_addresses)
    message("Resuming from previous run: ", nrow(geocoded_results), " already done.")
  } else {
    geocoded_results <- tibble()
    done_addresses <- character()
  }

  # Step 3: Retry-safe ArcGIS geocoding function
  geocode_address <- function(address, max_retries = 5) {
    for (i in 1:max_retries) {
      Sys.sleep(0.1)  # throttle requests a little
      res <- tryCatch(
        GET(
          url = "https://arcgis.atlantaregional.com/arcgis/rest/services/AddressLocator_2024_WGS84/GeocodeServer/findAddressCandidates",
          query = list(SingleLine = address, f = "json", outFields = "*"),
          timeout(30)
        ),
        error = function(e) NULL
      )

      if (!is.null(res)) {
        content_data <- fromJSON(content(res, "text", encoding = "UTF-8"))
        if (length(content_data$candidates) > 0) {
          best <- content_data$candidates[1, ]
          return(tibble(
            input_address = address,
            matched_address = best$address,
            score = best$score,
            lon = best$location$x,
            lat = best$location$y
          ))
        } else {
          return(tibble(
            input_address = address,
            matched_address = NA, score = NA, lon = NA, lat = NA
          ))
        }
      }

      Sys.sleep(2 ^ i) # exponential backoff
    }

    # If all retries fail
    tibble(input_address = address,
           matched_address = NA, score = NA, lon = NA, lat = NA)
  }

  # Step 4: Chunked processing
  chunk_size <- 5000
  n_chunks <- ceiling(length(address_sample) / chunk_size)
  pb <- progress_bar$new(
    format = "  Geocoding [:bar] :current/:total :percent in :elapsed",
    total = length(address_sample), clear = FALSE, width = 60
  )

  for (i in 1:n_chunks) {
    start <- (i - 1) * chunk_size + 1
    end <- min(i * chunk_size, length(address_sample))
    chunk <- address_sample[start:end]

    result <- map_dfr(chunk, function(addr) {
      pb$tick()
      geocode_address(addr)
    })

    # Append and save
    geocoded_results <- bind_rows(geocoded_results, result)
    write_csv(geocoded_results, progress_file)
    message("Chunk ", i, "/", n_chunks, " saved. Total rows: ", nrow(geocoded_results))
  }

  # Step 5: Add ID to prevent duplication
  geocoded_results <- geocoded_results %>%
    mutate(row_id = row_number())

  # Step 6: Retry failed lookups using OSM
  failed_df <- geocoded_results %>%
    filter(is.na(lat)) %>%
    select(row_id, input_address)

  failed_osm <- failed_df %>%
    geocode(address = input_address, method = "osm", lat = lat, long = lon, verbose = TRUE)

  # Step 7: Merge OSM results
  geocoded_results_updated <- geocoded_results %>%
    left_join(failed_osm %>% select(row_id, lat_osm = lat, lon_osm = lon), by = "row_id") %>%
    mutate(
      lat = coalesce(lat, lat_osm),
      lon = coalesce(lon, lon_osm)
    ) %>%
    select(-lat_osm, -lon_osm)

  # Step 8: Create lookup and re-attach to dataset
  geocoded_lookup <- geocoded_results_updated %>%
    distinct(input_address, lat, lon)

  allcalls_selected$lat <- geocoded_lookup$lat[match(allcalls_selected$CleanedAddress,
                                                     geocoded_lookup$input_address)]
  allcalls_selected$lon <- geocoded_lookup$lon[match(allcalls_selected$CleanedAddress,
                                                     geocoded_lookup$input_address)]

  message("❗ Missing coordinates: ", sum(is.na(allcalls_selected$lat)))
### 4. Spatial Join (NPU, Council, Zone) -----------------------------------

  # Step 1: Load GIS layers
  base_url <- "https://gis.atlantaga.gov/dpcd/rest/services/AdministrativeArea/GeopoliticalArea/MapServer"
  npu_sf <- esri2sf(paste0(base_url, "/2"))
  counci_sf          <- esri2sf(paste0(base_url, "/4"))

  zone_url <- "https://services5.arcgis.com/5RxyIIJ9boPdptdo/ArcGIS/rest/services/APD_BeatJan2020/FeatureServer/4"
  zone_sf <- esri2sf(zone_url)


  # Step 2: Convert calls to sf object
  calls_with_coords <- allcalls_selected %>%
    filter(!is.na(lat), !is.na(lon)) %>%
    st_as_sf(coords = c("lon", "lat"), crs = 4326)

  # Step 3: Perform spatial joins
  calls_with_coords <- st_join(calls_with_coords, npu_sf %>% select(NPU = NAME), left = TRUE)
  calls_with_coords <- st_join(calls_with_coords, counci_sf %>% select(Council = NAME), left = TRUE)
  calls_with_coords <- st_join(calls_with_coords, zone_sf %>% select(Zone = ZONE), left = TRUE)


  # Step 4: Drop geometry and re-merge
  calls_enriched <- calls_with_coords %>%
    st_drop_geometry() %>%
    select("Incident Number", NPU, Council, Zone)


  allcalls_selected <- allcalls_selected %>%
    mutate(
      NPU     = calls_enriched$NPU[match(`Incident Number`, calls_enriched$`Incident Number`)],
      Council = calls_enriched$Council[match(`Incident Number`, calls_enriched$`Incident Number`)],
      Zone    = calls_enriched$Zone[match(`Incident Number`, calls_enriched$`Incident Number`)]
    ) %>%
    mutate(across(c(NPU, Council, Zone), as.character)
    )

    names(allcalls_selected) <- gsub("\\.", " ", names(allcalls_selected))

    allcalls_selected <- allcalls_selected %>%
      mutate(
        call_file_id   = "2022-2025-04",
        `Incident Date` = ymd_hms(`Incident Date`, tz = "UTC")
      )    # just the date


### 5. Final Steps ---------------------------------------------------------

  # allcalls_selected_final <- allcalls_selected_final %>%
  #   mutate(call_file_id = "2022-2025-04")


#------------------------------------------------------
  #Save filtered 911 calls in the dashboard

  save_path <- file.path(Sys.getenv("USERPROFILE"),
                         "Policing Alternatives & Diversion Initiative",
                         "Atlanta-Fulton Co. Pre-Arrest Diversion Initiative Team Site - Documents",
                         "Monthly Reporting Data", "Data","911", "Clean", "Dashboard","ALLpolicecalls_filtered.xlsx" )


  write_xlsx(allcalls_selected, save_path)
#-----------------------------------------------------

  #allcalls_selected <- test












