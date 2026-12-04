
source(here::here("code", "data_wrangle.r"))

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


# Histogram Figures ------------------------------------------------------------

# Define a reusable function that plots histograms of bird counts across environmental variables
# Arguments:
#   data  = the wrangled dataset where 1 row = 1 bird (e.g., dat)
#   var00 = the name of the grouping column to fill bars by (as a text string)
plot_hist <- function(data, type = "hist", var00 = "species_group") {

  # Find which groups have more than 10 total bird observations in the dataset
  keep_groups <- data |>
    dplyr::rename(var00 = dplyr::all_of(var00)) |> # Temporarily rename chosen column to 'var00'
    dplyr::count(var00) |>                         # Count total rows (birds) per group
    dplyr::filter(!is.na(var00), n > 10)           # Keep only non-missing groups with > 10 birds

  # Filter to valid groups and reshape environmental columns for faceting
  # (No summarise needed: since 1 row = 1 bird, geom_histogram() counts birds directly)
  plot_dat <- data |>
    dplyr::rename(var00 = dplyr::all_of(var00)) |> # Rename the chosen grouping column to 'var00'
    dplyr::semi_join(keep_groups, by = "var00") |> # Keep only rows belonging to 'keep_groups'
    # Stack the 6 environmental columns into two columns ('variable' and 'value') for facet_wrap()
    tidyr::pivot_longer(
      cols = c(bt, sst, hour_obs, start_lat, swell, start_long), # Columns to stack
      names_to = "variable", # Column storing the environmental variable name
      values_to = "value"    # Column storing the numeric measurement
    ) |>
    # Drop rows with missing environmental values to avoid ggplot warnings
    dplyr::filter(!is.na(value)) |>
    # Replace short column codes with readable panel titles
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

  if (type == "hist") {
  # # Build the multi-panel overlapping histogram
  pp1 <- ggplot(
    data = plot_dat,
    mapping = aes(x = value, fill = var00, color = var00)
  ) +
    # Semi-transparent fill with no bar borders
    geom_histogram(
      bins = 20,
      position = "identity",
      alpha = 0.3,
      color = NA
    ) +
    # Stepped outline tracing the top of the histogram bins
    geom_step(
      stat = "bin",
      bins = 20,
      direction = "mid",
      linewidth = 0.8
    ) +
    facet_wrap(~ variable, scales = "free_x") +
    labs(x = NULL, y = "Bird Count", fill = "", color = "") +
    theme_bw() +
    theme(legend.position = "bottom")
  } else if (type == "dens") {
  # Desnsity plots
  pp1 <- ggplot(
    data = plot_dat,
    mapping = aes(x = value, y = after_stat(count), fill = var00, color = var00)
  ) +
    geom_density(alpha = 0.3, linewidth = 0.8) +
    facet_wrap(~ variable, scales = "free_x") +
    labs(x = NULL, y = "Bird Count", fill = "", color = "") +
    theme_bw() +
    theme(legend.position = "bottom")
}
  # Save the plot as a PNG file named after the grouping variable
  ggsave(
    filename = here::here("output", paste0(type, "_", var00, ".png")), # Output file path
    plot = pp1, # Plot object to save
    height = 7, # Image height in inches
    width = 9   # Image width in inches
  )

  # Return the plot object so it can also be viewed directly in RStudio
  return(pp1)
}

# Run the histogram function for four different grouping variables -------------
type = "hist"
hist_species <- plot_hist(dat, type, var00 = "species_group") # Histogram grouped by species_group
hist_forage  <- plot_hist(dat, type, var00 = "forage")        # Histogram grouped by foraging strategy
hist_time    <- plot_hist(dat, type, var00 = "time")          # Histogram grouped by day vs. nocturnal
hist_depth   <- plot_hist(dat, type, var00 = "depth")         # Histogram grouped by feeding depth

type = "dens"
dens_species <- plot_hist(dat, type, var00 = "species_group") # Histogram grouped by species_group
dens_forage  <- plot_hist(dat, type, var00 = "forage")        # Histogram grouped by foraging strategy
dens_time    <- plot_hist(dat, type, var00 = "time")          # Histogram grouped by day vs. nocturnal
dens_depth   <- plot_hist(dat, type, var00 = "depth")         # Histogram grouped by feeding depth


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

