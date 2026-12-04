# Load and wrangle data --------------------------------------------------------
# Run your separate data-wrangling script to load packages, download the data,
# and create the cleaned 'dat' table (where 1 row = 1 individual bird).
source(here::here("code", "data_wrangle.r"))

# Prep data for forage figures -------------------------------------------------
# Reshape 'dat' into a long format for histograms and density plots (1 row = 1 bird)
forage_long <- dat |>
  # Remove rows where the foraging group is missing (NA)
  dplyr::filter(!is.na(forage)) |>
  # Add a new column ('group_n') showing the total number of birds in each forage group
  dplyr::add_count(forage, name = "group_n") |>
  # Keep only forage groups with more than 10 total bird observations
  dplyr::filter(group_n > 10) |>
  # Stack the 6 environmental columns into two columns ('variable' and 'value')
  # so ggplot2 can plot all 6 variables in separate panels using facet_wrap()
  tidyr::pivot_longer(c(bt, sst, hour_obs, start_lat, swell, start_long),
                      names_to = "variable", values_to = "value") |>
  # Drop rows where the environmental measurement is missing (NA)
  dplyr::filter(!is.na(value))

# Summarize 'forage_long' into bird counts per survey event for regression plots
# (1 row = total birds of one forage group seen during one survey event)
forage_reg <- forage_long |>
  dplyr::count(event, forage, variable, value, name = "birds")

# 1. Regression plot -----------------------------------------------------------
# WHAT THIS PLOT SHOWS:
# Tests whether bird abundance per survey event increases or decreases linearly
# across each environmental variable (e.g., warmer water, higher swell), and
# compares the strength (R²) and direction (slope) of those trends across forage groups.
ggplot(forage_reg, aes(x = value, y = birds, color = forage, fill = forage)) +
  # Plot each survey event as a semi-transparent dot
  geom_point(alpha = 0.6) +
  # Add a linear regression line (lm) and shaded 95% confidence band for each forage group
  geom_smooth(method = "lm", se = TRUE, alpha = 0.2) +
  # Display the regression equation and R-squared value for each group inside each panel
  ggpmisc::stat_poly_eq(ggpmisc::use_label("eq", "R2"), size = 2.5) +
  # Create one panel per environmental variable, each with its own x-axis scale
  facet_wrap(~ variable, scales = "free_x") +
  # Set y-axis label and hide the x-axis and legend titles
  labs(x = NULL, y = "Bird Count", color = NULL, fill = NULL) +
  # Use a clean black-and-white theme
  theme_bw() +
  # Move the legend to the bottom of the figure
  theme(legend.position = "bottom")

# 2. Overlapping histogram -----------------------------------------------------
# WHAT THIS PLOT SHOWS:
# Shows the exact frequency distribution of where each forage group was observed
# across each environmental variable—highlighting preferred conditions (peaks)
# and how much those environmental ranges overlap between groups.
ggplot(forage_long, aes(x = value, fill = forage, color = forage)) +
  # Draw semi-transparent overlapping bars (20 bins) with no internal bar borders
  geom_histogram(bins = 20, position = "identity", alpha = 0.3, color = NA) +
  # Trace the outer stepped silhouette of each histogram in solid color
  geom_step(stat = "bin", bins = 20, direction = "mid", linewidth = 0.8) +
  # Create one panel per environmental variable with independent x-axis ranges
  facet_wrap(~ variable, scales = "free_x") +
  # Set y-axis label and hide the x-axis and legend titles
  labs(x = NULL, y = "Bird Count", fill = NULL, color = NULL) +
  # Use a clean black-and-white theme
  theme_bw() +
  # Move the legend to the bottom of the figure
  theme(legend.position = "bottom")

# 3. Density plot --------------------------------------------------------------
# WHAT THIS PLOT SHOWS:
# A smoothed version of the overlapping histogram above. Instead of discrete bins,
# it uses continuous curves (scaled to total bird counts) to make overall peaks
# and niche overlap between forage groups easier to compare visually.
ggplot(forage_long, aes(x = value, y = after_stat(count), fill = forage, color = forage)) +
  # Draw semi-transparent smoothed curves with solid outlines
  geom_density(alpha = 0.3, linewidth = 0.8) +
  # Create one panel per environmental variable with independent x-axis ranges
  facet_wrap(~ variable, scales = "free_x") +
  # Set y-axis label and hide the x-axis and legend titles
  labs(x = NULL, y = "Bird Count", fill = NULL, color = NULL) +
  # Use a clean black-and-white theme
  theme_bw() +
  # Move the legend to the bottom of the figure
  theme(legend.position = "bottom")

# Prep data for maps -----------------------------------------------------------
# Load world coastline coordinates to draw the land basemap
world_map <- ggplot2::map_data("world")

# Filter to rows with valid forage group and GPS coordinates, then count birds
# per survey event and forage group so dot sizes can represent abundance
map_dat <- dat |>
  dplyr::filter(!is.na(forage), !is.na(start_lat), !is.na(start_long)) |>
  dplyr::count(event, forage, start_lat, start_long, name = "birds")

# 4. Distribution map (all forage groups) --------------------------------------
# WHAT THIS PLOT SHOWS:
# Maps the geographic distribution and abundance of all forage groups together
# across the survey area, showing hotspots and where different foraging guilds co-occur.
p_map <- ggplot() +
  # Draw the coastline/land basemap in light grey with darker grey borders
  geom_polygon(data = world_map, aes(long, lat, group = group), fill = "grey85", color = "grey50", linewidth = 0.2) +
  # Plot survey sightings colored by forage group and sized by bird count
  geom_point(data = map_dat, aes(start_long, start_lat, color = forage, size = birds), alpha = 0.7) +
  # Zoom the map to the survey area (+ 1 degree buffer) while preserving map proportions
  coord_quickmap(xlim = range(map_dat$start_long) + c(-1, 1), ylim = range(map_dat$start_lat) + c(-1, 1)) +
  # Add axis labels and size legend title; hide the color legend title
  labs(x = "Longitude", y = "Latitude", color = NULL, size = "Bird Count") +
  # Use a clean black-and-white theme
  theme_bw() +
  # Place legends at the bottom and stack the color and size legends vertically
  theme(legend.position = "bottom", legend.box = "vertical")

# Note: Run 'p_map' on its own line if you want Map 4 to display before Map 5.

# 5. Distribution map (faceted by forage group) --------------------------------
# WHAT THIS PLOT SHOWS:
# Splits Map 4 into one panel per forage group so overlapping points are separated,
# making it easy to compare the geographic range and hotspots of each group individually.
p_map +
  facet_wrap(~ forage)
