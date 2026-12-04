# Load libraries ---------------------------------------------------------------
# Load all required packages once at the top of the script.
library(googledrive) # Download files directly from Google Drive
library(here)        # Build file paths relative to your R project folder
library(ggplot2)     # Create data visualizations (plots)
library(ggpmisc)     # Add regression equations and R-squared labels to ggplot2
library(dplyr)       # Manipulate tables (select, filter, mutate, join, summarize)
library(tidyr)       # Reshape tables (pivot wider/longer, split text, uncount rows)
library(janitor)     # Clean messy column names into lowercase_with_underscores
library(maps)        # Provide map coastline data for ggplot2::map_data()

# Project folders --------------------------------------------------------------
# Create "data" and "output" folders once if they do not already exist
dir.create(here::here("data"), showWarnings = FALSE)
dir.create(here::here("output"), showWarnings = FALSE)

# Load data --------------------------------------------------------------------
# Define the local file path where the downloaded Excel file will be saved
loc <- here::here("data", "entered_data.xlsx")

# Download the Google Sheet as an Excel file to the path stored in 'loc'
googledrive::drive_download(
  file = googledrive::as_id("https://docs.google.com/spreadsheets/d/1TyI34aX7gvGaSt9rTFOrvyHPioeIgYRRE_l4wc3yAaY/edit?gid=0#gid=0"), # Google Sheet URL
  path = loc,      # Destination file path on your computer
  overwrite = TRUE # Replace the local file if it already exists
)

# Get a vector of all sheet (tab) names inside the Excel workbook
tbls <- readxl::excel_sheets(path = loc)

# Loop through each sheet name one by one
for (i in tbls) {
  # Read the current sheet into a temporary data frame
  temp <- readxl::read_xlsx(
    path = loc,      # Path to the Excel file
    sheet = i,       # Name of the current tab
    col_names = TRUE # Treat the first row as column headers
  ) |>
    # Standardize column names (lowercase, spaces replaced with underscores)
    janitor::clean_names()
  
  # Save 'temp' as a new object in R named after the lowercase sheet name
  assign(value = temp, x = tolower(i))
}

# Wrangle data -----------------------------------------------------------------
# Build one master analysis table ('dat') by cleaning and joining the raw sheets
dat <- countdata |>
  # Keep only the needed columns and rename two of them for clarity
  dplyr::select(event = atsaid_number, common_name, count = count_inside50m) |>
  # Convert the count column from text to numbers (non-numeric text becomes NA)
  dplyr::mutate(count = as.numeric(count)) |>
  # Remove rows with missing counts so uncount() does not throw an error
  dplyr::filter(!is.na(count)) |>
  # Expand each row so a count of 5 becomes 5 separate rows (1 row = 1 bird)
  tidyr::uncount(count, .remove = FALSE) |>
  # Join bird trait information (forage, depth, diet, etc.) using shared column names
  dplyr::left_join(
    birdgroups |>
      # Replace missing 'time' values with "daytime"; keep existing values unchanged
      dplyr::mutate(time = ifelse(is.na(time), "daytime", time)) |>
      # Add a unique row ID so each species stays distinct during pivoting
      dplyr::mutate(row_id = dplyr::row_number()) |>
      # Split comma-separated food items into separate rows
      tidyr::separate_longer_delim(food, delim = ",") |>
      dplyr::mutate(
        food = trimws(food), # Remove extra leading/trailing spaces around food names
        present = TRUE       # Mark each listed food item as TRUE (present)
      ) |>
      # Turn each unique food item into its own TRUE/FALSE column
      tidyr::pivot_wider(
        names_from = food,     # New column names come from the 'food' values
        values_from = present, # Cell values come from the 'present' column (TRUE)
        values_fill = FALSE    # Fill absent food items with FALSE
      ) |>
      # Drop the helper row_id column and any "NA" food column if one was created
      dplyr::select(-row_id, -dplyr::any_of("NA"))
  ) |>
  # Join environmental and survey metadata by the shared 'event' column
  dplyr::left_join(
    seabirdsurveydata |>
      # Keep and rename environmental columns of interest
      dplyr::select(
        event = atsaid_number, project, month, year, time_obs,
        start_lat, start_long, swell, wind_dir, sea_state,
        sst = surface_temperature_degrees_celsius,
        bt = bottom_temperature_degrees_celsius
      )
  ) |>
  # Convert all numeric environmental columns from character text into numbers
  dplyr::mutate(
    dplyr::across(
      .cols = c(year, month, time_obs, start_lat, start_long, swell, sea_state, sst, bt), # Columns to convert
      .fns = as.numeric # Function to apply to each selected column
    ) |> 
      dplyr::mutate(
        # Extract the hour from 24-hour HHMM format (e.g., 933 -> 9, 1636 -> 16)
        hour_obs = time_obs %/% 100
      )
  )
