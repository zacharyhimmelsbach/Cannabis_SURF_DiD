# school_retailer_distances.R
# Creates panel datasets with distance from each school to nearest cannabis retailer
# by school year (2018-19 through 2025-26)

library(sf)
library(dplyr)
library(readr)
library(tidyr)

# =============================================================================
# Step 1: Load and prepare school data
# =============================================================================

cat("Loading school shapefile...\n")
schools_sf <- st_read("data/MA_school_geocodes/SCHOOLS_PT.shp", quiet = TRUE)

cat(sprintf("Loaded %d schools\n", nrow(schools_sf)))

# Transform from NAD83 State Plane to WGS84 (EPSG:4326)
schools_wgs84 <- st_transform(schools_sf, crs = 4326)

# Extract coordinates
school_coords <- st_coordinates(schools_wgs84)
schools_df <- schools_wgs84 %>%
  st_drop_geometry() %>%
  mutate(
    school_lon = school_coords[, "X"],
    school_lat = school_coords[, "Y"]
  ) %>%
  select(SCHID, NAME, ADDRESS, TOWN, GRADES, TYPE_DESC, school_lat, school_lon)

cat(sprintf("Schools prepared with coordinates: %d rows\n", nrow(schools_df)))

# =============================================================================
# Step 2: Load and prepare retailer data
# =============================================================================

cat("\nLoading retailer data...\n")
retailers <- read_csv("clean_data/retailers_geocoded.csv", show_col_types = FALSE)

cat(sprintf("Total retailers: %d\n", nrow(retailers)))

# Filter to retailers with valid coordinates and operation dates
retailers_valid <- retailers %>%
  filter(
    !is.na(lat) & !is.na(long),
    !is.na(COMMENCE_OPERATIONS_DATE)
  ) %>%
  mutate(
    open_date = as.Date(COMMENCE_OPERATIONS_DATE)
  ) %>%
  select(LICENSE_NUMBER, BUSINESS_NAME, LICENSE_TYPE, lat, long, open_date)

cat(sprintf("Retailers with valid coordinates and dates: %d\n", nrow(retailers_valid)))

# Separate by type
retailers_adult_use <- retailers_valid %>%
  filter(LICENSE_TYPE == "Marijuana Retailer")

retailers_all <- retailers_valid  # Both adult-use and medical

cat(sprintf("  Adult-use only: %d\n", nrow(retailers_adult_use)))
cat(sprintf("  All types: %d\n", nrow(retailers_all)))

# =============================================================================
# Step 3: Define school years and distance calculation function
# =============================================================================

# School years: 2018-19 through 2025-26
school_years <- data.frame(
  school_year = c("2018-19", "2019-20", "2020-21", "2021-22",
                  "2022-23", "2023-24", "2024-25", "2025-26"),
  start_date = as.Date(c("2018-09-01", "2019-09-01", "2020-09-01", "2021-09-01",
                         "2022-09-01", "2023-09-01", "2024-09-01", "2025-09-01"))
)

# Haversine distance function (returns miles)
haversine_miles <- function(lon1, lat1, lon2, lat2) {
  # Convert to radians
  lon1 <- lon1 * pi / 180
  lat1 <- lat1 * pi / 180
  lon2 <- lon2 * pi / 180
  lat2 <- lat2 * pi / 180

  # Haversine formula
  dlon <- lon2 - lon1
  dlat <- lat2 - lat1
  a <- sin(dlat/2)^2 + cos(lat1) * cos(lat2) * sin(dlon/2)^2
  c <- 2 * asin(sqrt(a))

  # Earth radius in miles
  r <- 3959

  return(r * c)
}

# Function to find nearest retailer for a school given a set of operating retailers
find_nearest_retailer <- function(school_lat, school_lon, retailers_operating) {
  if (nrow(retailers_operating) == 0) {
    return(data.frame(
      distance_miles = NA_real_,
      nearest_retailer_license = NA_character_,
      nearest_retailer_name = NA_character_
    ))
  }

  distances <- haversine_miles(
    school_lon, school_lat,
    retailers_operating$long, retailers_operating$lat
  )

  min_idx <- which.min(distances)

  return(data.frame(
    distance_miles = distances[min_idx],
    nearest_retailer_license = retailers_operating$LICENSE_NUMBER[min_idx],
    nearest_retailer_name = retailers_operating$BUSINESS_NAME[min_idx]
  ))
}

# =============================================================================
# Step 4: Calculate distances for each school-year combination
# =============================================================================

calculate_panel <- function(retailers_subset, subset_name) {
  cat(sprintf("\nCalculating distances for %s retailers...\n", subset_name))

  results_list <- list()

  for (i in 1:nrow(school_years)) {
    year <- school_years$school_year[i]
    start <- school_years$start_date[i]

    # Get retailers operating by this school year start
    retailers_operating <- retailers_subset %>%
      filter(open_date <= start)

    cat(sprintf("  %s: %d retailers operating\n", year, nrow(retailers_operating)))

    # Calculate distance for each school
    year_results <- schools_df %>%
      rowwise() %>%
      mutate(
        school_year = year,
        nearest = list(find_nearest_retailer(school_lat, school_lon, retailers_operating))
      ) %>%
      ungroup() %>%
      unnest(nearest)

    results_list[[i]] <- year_results
  }

  # Combine all years and calculate year-over-year change
  # Note: Group by SCHID + NAME because some SCHIDs have multiple schools at different locations
  panel <- bind_rows(results_list) %>%
    arrange(SCHID, NAME, school_year) %>%
    group_by(SCHID, NAME) %>%
    mutate(
      distance_change_miles = distance_miles - lag(distance_miles)
    ) %>%
    ungroup() %>%
    select(SCHID, NAME, TOWN, TYPE_DESC, school_year,
           distance_miles, distance_change_miles,
           nearest_retailer_license, nearest_retailer_name)

  return(panel)
}

# Calculate both panels
panel_adult_use <- calculate_panel(retailers_adult_use, "adult-use")
panel_all <- calculate_panel(retailers_all, "all")

# =============================================================================
# Step 5: Save output files
# =============================================================================

cat("\nSaving output files...\n")

write_csv(panel_adult_use, "clean_data/school_retailer_distances_adult_use.csv")
cat("  Saved: clean_data/school_retailer_distances_adult_use.csv\n")

write_csv(panel_all, "clean_data/school_retailer_distances_all.csv")
cat("  Saved: clean_data/school_retailer_distances_all.csv\n")

# =============================================================================
# Step 6: Verification
# =============================================================================

cat("\n=== Verification ===\n")
cat(sprintf("Adult-use panel rows: %d (expected: %d)\n",
            nrow(panel_adult_use), nrow(schools_df) * nrow(school_years)))
cat(sprintf("All retailers panel rows: %d (expected: %d)\n",
            nrow(panel_all), nrow(schools_df) * nrow(school_years)))

# Summary statistics by year
cat("\nAdult-use retailers - Distance summary by year:\n")
panel_adult_use %>%
  group_by(school_year) %>%
  summarize(
    n_schools = n(),
    n_with_retailer = sum(!is.na(distance_miles)),
    min_dist = min(distance_miles, na.rm = TRUE),
    median_dist = median(distance_miles, na.rm = TRUE),
    max_dist = max(distance_miles, na.rm = TRUE),
    median_change = median(distance_change_miles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print(n = 10)

cat("\nAll retailers - Distance summary by year:\n")
panel_all %>%
  group_by(school_year) %>%
  summarize(
    n_schools = n(),
    n_with_retailer = sum(!is.na(distance_miles)),
    min_dist = min(distance_miles, na.rm = TRUE),
    median_dist = median(distance_miles, na.rm = TRUE),
    max_dist = max(distance_miles, na.rm = TRUE),
    median_change = median(distance_change_miles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print(n = 10)

cat("\nDone!\n")
