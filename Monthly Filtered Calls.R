
#=================================
# Name: Yui Fujii
# Date 7/14/2025
# Title: Monthly 911 Data Cleaning
# Description: This script cleans monthly 911 calls and adds it to 911 call data set to be added to the dashboard.
# Last Updated: 8/06/2025
#=================================


# ----------------------------
# Load Required Libraries
# ----------------------------

  library(tidyverse)
  library(readxl)
  library(writexl)
  library(lubridate)
  library(fs)
  library(here)
  library(tools)
  library(sf)
  library(esri2sf)
  library(progress)
  library(httr)
  library(jsonlite)
  library(ggmap)


# ----------------------------
# Set File Paths
# ----------------------------
  raw_folder <- file.path(Sys.getenv("USERPROFILE"),
                          "Policing Alternatives & Diversion Initiative",
                          "Atlanta-Fulton Co. Pre-Arrest Diversion Initiative Team Site - Documents",
                          "Monthly Reporting Data", "Data", "911", "Raw")

 existing_filtered_path <- file.path(Sys.getenv("USERPROFILE"),
                                     "Policing Alternatives & Diversion Initiative",
                                     "Atlanta-Fulton Co. Pre-Arrest Diversion Initiative Team Site - Documents",
                                     "Monthly Reporting Data", "Data", "911", "Clean",
                                     "ALLpolicecalls_filtered.csv")

 dash_save_path <- file.path(Sys.getenv("USERPROFILE"),
                             "Policing Alternatives & Diversion Initiative",
                             "Atlanta-Fulton Co. Pre-Arrest Diversion Initiative Team Site - Documents",
                             "Monthly Reporting Data", "Data","911", "Clean", "Dashboard" )


# ----------------------------
# Load Existing Dataset
# ----------------------------
# allcalls_existing <- read_csv(existing_filtered_path, show_col_types = FALSE)
# existing_file_ids <- unique(allcalls_existing$call_file_id)

# allcalls_existing <- allcalls_existing %>%
#   mutate(across(c(NPU, Council, Zone), as.character))


# ----------------------------
# List Raw Files
# ----------------------------

  raw_files <- list.files(
    path = raw_folder,
    pattern = "\\.csv?$",
    full.names = TRUE,
    recursive = FALSE
  )





# ----------------------------
# Standard Headers
# ----------------------------
  standard_headers <- c(
    "Incident Date", "Incident Number", "Location", "Area Name",
    "Call Source", "Initial Incident Type", "Initial Incident Description",
    "Initial Incident Priority", "Final Incident Type",
    "Final Incident Type Description", "Final Incident Priority",
    "Disposition", "Disposition Description", "Comments",
    "Pending Time", "Enroute Time", "On Scene Time"
  )

# ----------------------------
#  Clean Files Missing Headers
# ----------------------------
  for (file_path in raw_files) {
    # Read just the first row to preview headers
    df_preview <- read_csv(file_path, n_max = 1, col_names = TRUE, show_col_types = FALSE)

    # Check whether the standard headers are present
    has_header <- all(standard_headers %in% colnames(df_preview))

    if (!has_header) {
      # Read entire file with no header
      df <- read_csv(file_path, col_names = FALSE, show_col_types = FALSE)

      # Assign standard headers
      colnames(df) <- standard_headers

      # Add file ID column
      df <- df %>% mutate(call_file_id = file_path_sans_ext(basename(file_path)))

      # Define XLSX file path (same folder, new extension)
      new_xlsx_path <- file.path(dirname(file_path), paste0(file_path_sans_ext(basename(file_path)), ".xlsx"))

      # Save as XLSX
      write_xlsx(df, new_xlsx_path)

      # Save as csv
      write_csv(df, file_path)

      message(paste("Saved XLSX with headers and file_id:", basename(new_xlsx_path)))
    }
  }



  raw_files <- raw_files[!grepl("^~\\$", basename(raw_files))]


# ----------------------------
# Identify New Files
# ----------------------------

  new_files <- raw_files[!basename(raw_files) %in% existing_file_ids]

# ----------------------------
# Define Processing Function
# ----------------------------

  process_file <- function(file_path) {
    calls <- read_xlsx(new_xlsx_path)

    # Step 2: Define function to clean and convert
    convert_hms_to_minutes <- function(x) {
      x <- ifelse(x == "NULL", NA, x)       # Replace "NULL" with NA
      x <- ifelse(str_detect(x, "^\\d{2,}:") & as.numeric(str_extract(x, "^\\d{2,}")) >= 24, NA, x)  # Remove hours >= 24
      x <- ifelse(!str_detect(x, "^\\d{1,2}:\\d{2}:\\d{2}$"), NA, x)  # Remove strings not in HH:MM:SS
      hms_parts <- str_match(x, "^(\\d{1,2}):(\\d{2}):(\\d{2})")
      mins <- as.numeric(hms_parts[,2]) * 60 + as.numeric(hms_parts[,3]) + as.numeric(hms_parts[,4])/60
      return(mins)
    }

    # Step 3: Apply function to relevant columns
    time_cols <- c("Pending Time", "Enroute Time", "On Scene Time")

    # Create new columns for the minutes
    calls_clean <- calls %>%
      mutate(across(all_of(time_cols), ~ ifelse(.x == "NULL", NA, .x))) %>%  # Extra safeguard for "NULL"
      mutate(
        Pending_min_clean = convert_hms_to_minutes(`Pending Time`),
        Enroute_min_clean = convert_hms_to_minutes(`Enroute Time`),
        Scene_min_clean   = convert_hms_to_minutes(`On Scene Time`)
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

      # Step 9: Simplify Column names
      rename(Priority          = `Final Incident Priority`,
             Area              = `Area Name`,
             `Type Description` = `Final Incident Type Description`)


    # Step 10: Remove unecessary columns from the table
    # Keep this step separate just incase furhter investigation of columns is required
    calls_clean <- calls_clean %>%
      select(-`Pending Time`, -`Enroute Time`, -`On Scene Time`, -Pending_min_clean, -Enroute_min_clean,
             -Scene_min_clean)




# ----------------------------
# Step 1: Define incident types and call sources
# ----------------------------

    incident_types <-  c(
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

# ----------------------------
# Step 2: Filter and categorize calls
# ----------------------------

    allcalls_selected <- calls_clean %>%
      filter(`Type Description` %in% incident_types,
             `Call Source` %in% call_sources) %>%

      mutate(
        `Disposition Type` = case_when(
          str_detect(`Disposition Description`, regex("PERSON GONE", ignore_case = TRUE)) ~ "Person Gone",
          str_detect(`Disposition Description`, regex("CANT LOCATE ADDRESS", ignore_case = TRUE)) ~ "Person Gone",
          str_detect(`Disposition Description`, regex("NO ARREST/ NO REPORT", ignore_case = TRUE)) ~ "No Report",
          str_detect(`Disposition Description`, regex("CANCEL CALL", ignore_case = TRUE)) ~ "Canceled Call",
          str_detect(`Disposition Description`, regex("ARREST|CITATION", ignore_case = TRUE)) ~ "Arrest",
          str_detect(`Disposition Description`, regex("REPORT MADE", ignore_case = TRUE)) ~ "Report Made",
          str_detect(`Disposition Description`, regex("TRANSFER RESPONSIBILITY", ignore_case = TRUE)) ~ "Ambulance/Fire Dept",
          TRUE ~ "Miscellaneous"
        )
      )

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
# ----------------------------
# Step 3: Clean addresses for geocoding
# ----------------------------
    allcalls_selected <- allcalls_selected %>%
      mutate(CleanedAddress = tolower(Location)) %>%
      mutate(CleanedAddress = gsub("/", " & ", CleanedAddress)) %>%
      mutate(CleanedAddress = gsub("[[:punct:]&&[^&]]", "", CleanedAddress)) %>%
      mutate(CleanedAddress = gsub("po\\s*box", "", CleanedAddress, ignore.case = TRUE)) %>%
      mutate(CleanedAddress = gsub("(\\d+)(th|rd|nd|st)\\b", "\\1", CleanedAddress)) %>%
      mutate(CleanedAddress = gsub("([[:alpha:]])([[:digit:]])", "\\1 \\2", CleanedAddress)) %>%
      mutate(CleanedAddress = gsub("([[:digit:]])([[:alpha:]])", "\\1 \\2", CleanedAddress)) %>%
      mutate(CleanedAddress = str_squish(CleanedAddress))

    address_sample <- allcalls_selected$CleanedAddress %>% na.omit() %>% trimws()
    pb <- progress_bar$new(format = "  Geocoding [:bar] :current/:total :percent in :elapsed", total = length(address_sample), clear = FALSE, width = 60)

# ----------------------------
# Step 4: Geocode addresses
# ----------------------------

    geocode_address <- function(address) {
      res <- GET(
        url = "https://arcgis.atlantaregional.com/arcgis/rest/services/AddressLocator_2024_WGS84/GeocodeServer/findAddressCandidates",
        query = list(SingleLine = address, f = "json", outFields = "*")
      )
      pb$tick()
      content_data <- fromJSON(content(res, "text", encoding = "UTF-8"))
      if (length(content_data$candidates) > 0) {
        best <- content_data$candidates[1, ]
        tibble(input_address = address, matched_address = best$address, score = best$score, lon = best$location$x, lat = best$location$y)
      } else {
        tibble(input_address = address, matched_address = NA, score = NA, lon = NA, lat = NA)
      }
    }

    geocoded_results <- address_sample %>% map_dfr(geocode_address) %>% mutate(row_id = row_number())

    # Handle failed geocodes with OSM
    failed_df <- geocoded_results %>% filter(is.na(lat)) %>% select(row_id, input_address)
    failed_osm <- failed_df %>%
      mutate(input_address = as.character(input_address)) %>%
      tidygeocoder::geocode(address = input_address, method = "osm", lat = lat, long = lon, verbose = TRUE)


    # Merge results and update main dataframe
    geocoded_results_updated <- geocoded_results %>%
      left_join(failed_osm %>% select(row_id, lat_osm = lat, lon_osm = lon), by = "row_id") %>%
      mutate(lat = coalesce(lat, lat_osm), lon = coalesce(lon, lon_osm)) %>%
      select(-lat_osm, -lon_osm)

    geocoded_lookup <- geocoded_results_updated %>% distinct(input_address, lat, lon)
    allcalls_selected$lat <- geocoded_lookup$lat[match(allcalls_selected$CleanedAddress, geocoded_lookup$input_address)]
    allcalls_selected$lon <- geocoded_lookup$lon[match(allcalls_selected$CleanedAddress, geocoded_lookup$input_address)]

    return(allcalls_selected)
  }



#=======================================
  # Geometry Step
  # Assign Zone, Council District, and Neighborhood Planning Units
#=======================================


  base_url <- "https://gis.atlantaga.gov/dpcd/rest/services/AdministrativeArea/GeopoliticalArea/MapServer"
  npu_sf <- esri2sf(paste0(base_url, "/2"))
  counci_sf          <- esri2sf(paste0(base_url, "/4"))

  zone_url <- "https://services5.arcgis.com/5RxyIIJ9boPdptdo/ArcGIS/rest/services/APD_BeatJan2020/FeatureServer/4"
  zone_sf <- esri2sf(zone_url)



# ============================
# Step: Save and Enrich Cleaned Files
# ============================

# Define dashboard save path
dash_save_path <- file.path(Sys.getenv("USERPROFILE"),
                       "Policing Alternatives & Diversion Initiative",
                       "Atlanta-Fulton Co. Pre-Arrest Diversion Initiative Team Site - Documents",
                       "Monthly Reporting Data", "Data","911", "Clean", "Dashboard" )



  for (file_path in new_xlsx_path) {
    # 1️⃣ Process raw file (make sure process_file reads from file_path)
    cleaned_data <- process_file(new_xlsx_path)

    # 2️⃣ Enrich spatial data (NPU, Council, Zone)
    calls_with_coords <- cleaned_data %>%
      filter(!is.na(lat), !is.na(lon)) %>%
      st_as_sf(coords = c("lon", "lat"), crs = 4326)

    calls_with_coords <- st_join(calls_with_coords, npu_sf %>% select(NPU = NAME), left = TRUE)
    calls_with_coords <- st_join(calls_with_coords, counci_sf %>% select(Council = NAME), left = TRUE)
    calls_with_coords <- st_join(calls_with_coords, zone_sf %>% select(Zone = ZONE), left = TRUE)

    calls_enriched <- calls_with_coords %>%
      st_drop_geometry() %>%
      select(`Incident Number`, NPU, Council, Zone)

    cleaned_data <- cleaned_data %>%
      mutate(
        NPU = calls_enriched$NPU[match(`Incident Number`, calls_enriched$`Incident Number`)],
        Council = calls_enriched$Council[match(`Incident Number`, calls_enriched$`Incident Number`)],
        Zone = calls_enriched$Zone[match(`Incident Number`, calls_enriched$`Incident Number`)]
      ) %>%
      mutate(across(c(NPU, Council, Zone), as.character))

    # 3️⃣ Save each cleaned file individually, named like "2025-6_cleaned.xlsx"
    cleaned_xlsx_path <- file.path(
      dash_save_path,
      paste0(file_path_sans_ext(basename(file_path)), "_cleaned.xlsx")
    )
    dir.create(dirname(cleaned_xlsx_path), recursive = TRUE, showWarnings = FALSE)
    write_xlsx(cleaned_data, cleaned_xlsx_path)

    message(paste("Saved individual cleaned file:", cleaned_xlsx_path))
  }




