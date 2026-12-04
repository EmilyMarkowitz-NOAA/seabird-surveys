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

# Regression Figures -----------------------------------------------------------
# Define a reusable function that plots bird counts vs. environmental variables
# Arguments:
#   data  = the wrangled dataset (e.g., dat)
#   var00 = the name of the grouping column to color by (as a text string)
plot_reg <- function(data, var00 = "species_group") {
  
  # Find which groups have more than 10 total bird observations in the dataset
  keep_groups <- data |>
    dplyr::rename(var00 = dplyr::all_of(var00)) |> # Temporarily rename chosen column to 'var00'
    dplyr::count(var00) |>                         # Count total rows (birds) per group
    dplyr::filter(!is.na(var00), n > 10)           # Keep only non-missing groups with > 10 birds
  
  # Summarize bird counts per survey event and reshape environmental columns for faceting
  plot_dat <- data |>
    dplyr::rename(var00 = dplyr::all_of(var00)) |> # Rename the chosen grouping column to 'var00'
    dplyr::semi_join(keep_groups, by = "var00") |> # Keep only rows belonging to 'keep_groups'
    # Group by survey event, bird group, and the environmental measurements
    dplyr::group_by(event, var00, bt, sst, hour_obs, start_lat, swell, start_long) |>
    # Count how many birds (rows) were seen in each event-group combination
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    # Stack the 6 environmental columns into two columns ('variable' and 'value') for facet_wrap()
    tidyr::pivot_longer(
      cols = c(bt, sst, hour_obs, start_lat, swell, start_long), # Columns to stack
      names_to = "variable", # Column storing the environmental variable name
      values_to = "value"    # Column storing the numeric measurement
    ) |>
    # Replace short column codes with readable axis/panel titles
    dplyr::mutate(
      variable = dplyr::case_when(
        variable == "bt" ~ "Bottom Temperature (°C)",
        variable == "sst" ~ "Surface Temperature (°C)",
        variable == "hour_obs" ~ "Hour Observed (24hr)",
        variable == "swell" ~ "Swell (m)",
        variable == "start_long" ~ "Start Longitude (decimal degrees)",
        variable == "start_lat" ~ "Start Latitude (decimal degrees)"
      )
    )
  
  # Build the multi-panel scatter and linear regression plot
  pp1 <- ggplot(
    data = plot_dat,
    mapping = aes(
      x = value,     # Environmental measurement on the x-axis
      y = n,         # Bird count per event on the y-axis
      color = var00, # Color points, lines, and equation text by group
      fill = var00   # Color the shaded error bands by group
    )
  ) +
    # Plot individual survey observations as semi-transparent dots
    geom_point(alpha = 0.6) +
    # Fit a linear regression line (lm) per group with shaded 95% confidence error bands (se = TRUE)
    geom_smooth(method = "lm", se = TRUE, alpha = 0.2) +
    # Print the regression equation and R-squared for each group inside each panel
    ggpmisc::stat_poly_eq(
      mapping = ggpmisc::use_label("eq", "R2"), # Display both the equation and R-squared
      size = 2.5                                # Shrink font size so multiple group labels fit cleanly
    ) +
    # Create one subplot (facet) per environmental variable with independent x-axis ranges
    facet_wrap(~ variable, scales = "free_x") +
    # Set axis and legend titles (matching color and fill merges them into one legend)
    labs(
      x = NULL,      # Hide shared x-axis title since each facet has its own label
      y = "Bird Count",
      color = "", #var00   #  Label the legend with the chosen grouping variable
      fill = "", # var00   # Match the fill legend title so ggplot does not draw two legends
    ) +
    # Apply a clean black-and-white theme with a white background
    theme_bw() +
    # Move the legend below the panels to leave more room for the plots
    ggplot2::theme(
      legend.position = "bottom"
    )
  
  # Save the plot as a PNG file named after the grouping variable
  ggsave(
    filename = here::here("output", paste0("reg_", var00, ".png")), # Output file path
    plot = pp1,  # Plot object to save
    height = 7,  # Image height in inches
    width = 9    # Image width in inches
  )
  
  # Return the plot object so it can also be viewed directly in RStudio
  return(pp1)
}

# Run the plotting function for four different grouping variables --------------
pp_species <- plot_reg(dat, var00 = "species_group") # Plot grouped by species_group
pp_forage  <- plot_reg(dat, var00 = "forage")        # Plot grouped by foraging strategy
pp_time    <- plot_reg(dat, var00 = "time")          # Plot grouped by day vs. nocturnal
pp_depth   <- plot_reg(dat, var00 = "depth")         # Plot grouped by feeding depth

# Distribution Maps ------------------------------------------------------------
# Prepare the mapping dataset once so both maps use the exact same filtered birds
map_dat <- dat |>
  # Keep only rows with known species, known species_group, and valid GPS coordinates
  dplyr::filter(
    !is.na(common_name),
    !is.na(species_group),
    !is.na(start_lat),
    !is.na(start_long),
    # Exclude any common_name containing "unidentified" or "unknown" (case-insensitive)
    !grepl("unidentified|unknown", common_name, ignore.case = TRUE)
  ) |>
  # Group by survey event, species, and location to collapse individual birds into counts
  dplyr::group_by(event, species_group, common_name, start_lat, start_long) |>
  # Count total birds (rows) per species at each survey event
  dplyr::summarise(n = dplyr::n(), .groups = "drop")

# Load world coastline coordinates once to use as the basemap for both maps
world_map <- ggplot2::map_data("world")

# Map 1: All birds combined on a single map ------------------------------------
p_map_all <- ggplot() +
  # Draw land polygons from the world basemap
  geom_polygon(
    data = world_map,
    aes(x = long, y = lat, group = group), # 'group' keeps separate islands/continents connected properly
    fill = "grey85",  # Light grey fill for land
    color = "grey50", # Darker grey outline for coastlines
    linewidth = 0.2   # Thin coastline border
  ) +
  # Overlay bird observations sized by count and colored by species
  geom_point(
    data = map_dat,
    aes(x = start_long, y = start_lat, color = common_name, size = n),
    alpha = 0.7 # Semi-transparent points so overlapping sightings stay visible
  ) +
  # Zoom the map to the survey area with a 1-degree buffer on all sides, keeping map proportions accurate
  coord_quickmap(
    xlim = range(map_dat$start_long) + c(-1, 1),
    ylim = range(map_dat$start_lat) + c(-1, 1)
  ) +
  # Add clean axis and legend titles
  labs(
    x = "Longitude",
    y = "Latitude",
    color = "", # Common Name
    size = "Bird Count"
  ) +
  # Apply a clean black-and-white theme
  theme_bw() + 
  ggplot2::theme(
    legend.title.position = "left", 
    legend.box = "vertical")

# Display Map 1 in RStudio
p_map_all

# Save Map 1 as a PNG file in the "output" folder
ggsave(
  filename = here::here("output", "map_all_birds.png"), # Output file path
  plot = p_map_all, # Plot object to save
  height = 7,       # Image height in inches
  width = 9         # Image width in inches
)

# Map 2: Same map faceted by species_group -------------------------------------
# Reuse 'p_map_all' and simply add faceting and a bottom legend instead of rewriting the map code
p_map_facet <- p_map_all +
  facet_wrap(~ species_group) +       # Split the map into one panel per species_group
  theme(legend.position = "bottom")   # Move the legend below the panels to give facets more width

# Display Map 2 in RStudio
p_map_facet

# Save Map 2 as a PNG file in the "output" folder
ggsave(
  filename = here::here("output", "map_facetby_species_group.png"), # Output file path
  plot = p_map_facet, # Plot object to save
  height = 7,         # Image height in inches
  width = 9           # Image width in inches
)

