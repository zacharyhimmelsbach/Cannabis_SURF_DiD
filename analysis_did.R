# analysis_did.R
# Merges cannabis use survey data with school-retailer distance panel
# and fits staggered difference-in-differences models using the `did` package

library(dplyr)
library(readr)
library(did)
library(ggplot2)
library(sf)

# =============================================================================
# Step 1: Load distance panel data
# =============================================================================

cat("Loading distance panel data...\n")
distance_panel <- read_csv(
  "clean_data/school_retailer_distances_adult_use.csv",
  show_col_types = FALSE
)
cat(sprintf("Loaded %d rows, %d unique schools\n",
            nrow(distance_panel), n_distinct(distance_panel$SCHID)))

# Load school coordinates from shapefile
cat("Loading school coordinates...\n")
schools_sf <- st_read("data/MA_school_geocodes/SCHOOLS_PT.shp", quiet = TRUE)
schools_wgs84 <- st_transform(schools_sf, crs = 4326)
school_coords <- st_coordinates(schools_wgs84)
school_locations <- schools_wgs84 %>%
  st_drop_geometry() %>%
  mutate(
    school_lon = school_coords[, "X"],
    school_lat = school_coords[, "Y"]
  ) %>%
  select(SCHID, school_lat, school_lon) %>%
  # Some SCHIDs have multiple buildings - take centroid (mean of coords)
  group_by(SCHID) %>%
  summarize(
    school_lat = mean(school_lat),
    school_lon = mean(school_lon),
    .groups = "drop"
  )
cat(sprintf("Loaded coordinates for %d unique schools\n", nrow(school_locations)))

# Load retailer data
cat("Loading retailer data...\n")
retailers <- read_csv("clean_data/retailers_geocoded.csv", show_col_types = FALSE) %>%
  filter(
    !is.na(lat) & !is.na(long),
    !is.na(COMMENCE_OPERATIONS_DATE),
    LICENSE_TYPE == "Marijuana Retailer"  # Adult-use only

  ) %>%
  mutate(open_date = as.Date(COMMENCE_OPERATIONS_DATE)) %>%
  select(LICENSE_NUMBER, BUSINESS_NAME, lat, long, open_date)
cat(sprintf("Loaded %d retailers with valid coordinates and dates\n", nrow(retailers)))

# =============================================================================
# Step 2: Helper functions for ID and year conversion
# =============================================================================

#' Convert spring year to school year format
#' @param year_spring Numeric year (e.g., 2022)
#' @return Character school year (e.g., "2021-22")
spring_year_to_school_year <- function(year_spring) {
  paste0(year_spring - 1, "-", substr(as.character(year_spring), 3, 4))
}

#' Convert school year to spring year
#' @param school_year Character school year (e.g., "2021-22")
#' @return Numeric spring year (e.g., 2022)
school_year_to_spring_year <- function(school_year) {
  as.numeric(substr(school_year, 1, 4)) + 1
}

#' Convert school year to numeric period for did package
#' Uses the spring year as the numeric period
#' @param school_year Character school year (e.g., "2021-22")
#' @return Numeric period (e.g., 2022)
school_year_to_period <- function(school_year) {
  school_year_to_spring_year(school_year)
}

#' Convert SCHID to numeric ID for did package
#' @param schid Character school ID
#' @return Numeric ID
schid_to_numeric <- function(schid) {
  as.numeric(schid)
}

#' Haversine distance function (returns miles)
#' @param lon1,lat1 Longitude and latitude of first point
#' @param lon2,lat2 Longitude and latitude of second point(s)
#' @return Distance in miles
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

# School year start dates for determining which retailers were open
school_year_starts <- data.frame(
  school_year = c("2018-19", "2019-20", "2020-21", "2021-22",
                  "2022-23", "2023-24", "2024-25", "2025-26"),
  start_date = as.Date(c("2018-09-01", "2019-09-01", "2020-09-01", "2021-09-01",
                         "2022-09-01", "2023-09-01", "2024-09-01", "2025-09-01"))
)

#' Count retailers within a given radius for each school-year
#'
#' @param data Panel data with SCHID and school_year columns
#' @param radius_miles Radius in miles to count retailers within
#' @param col_name Name for the new column (default: "n_retailers_within_Xmi")
#' @return Data with new column containing retailer counts
add_retailer_count <- function(data, radius_miles, col_name = NULL) {

  if (is.null(col_name)) {
    col_name <- sprintf("n_retailers_within_%gmi", radius_miles)
  }

  cat(sprintf("\nCounting retailers within %.1f miles...\n", radius_miles))

  # Get unique school-years to process
  school_years_to_process <- data %>%
    select(SCHID, school_year) %>%
    distinct()

  # Add school coordinates
  school_years_to_process <- school_years_to_process %>%
    left_join(school_locations, by = "SCHID")

  # Add school year start dates
  school_years_to_process <- school_years_to_process %>%
    left_join(school_year_starts, by = "school_year")

  # Count retailers for each school-year
  cat(sprintf("Processing %d school-year combinations...\n",
              nrow(school_years_to_process)))

  counts <- school_years_to_process %>%
    rowwise() %>%
    mutate(
      retailer_count = {
        if (is.na(school_lat) || is.na(school_lon) || is.na(start_date)) {
          NA_integer_
        } else {
          # Get retailers open by this school year
          open_retailers <- retailers %>%
            filter(open_date <= start_date)

          if (nrow(open_retailers) == 0) {
            0L
          } else {
            # Calculate distances to all open retailers
            distances <- haversine_miles(
              school_lon, school_lat,
              open_retailers$long, open_retailers$lat
            )
            # Count those within radius
            sum(distances <= radius_miles)
          }
        }
      }
    ) %>%
    ungroup() %>%
    select(SCHID, school_year, retailer_count)

  # Rename the count column
  names(counts)[names(counts) == "retailer_count"] <- col_name

  # Join back to original data
  result <- data %>%
    left_join(counts, by = c("SCHID", "school_year"))

  cat(sprintf("Done. Column '%s' added.\n", col_name))
  cat(sprintf("  Range: %d to %d retailers\n",
              min(result[[col_name]], na.rm = TRUE),
              max(result[[col_name]], na.rm = TRUE)))

  return(result)
}

# =============================================================================
# Step 3: Merge function
# =============================================================================

#' Merge survey data with distance panel
#'
#' @param survey_data Dataframe with columns:
#'   - DESE.School.Code: character school ID (matches SCHID format)
#'   - year_spring: numeric year (e.g., 2022 for school year 2021-22)
#'   - anyCNN.Past31: proportion of students using cannabis
#'   - (other survey columns preserved)
#' @param distance_panel Dataframe with school-retailer distances by year
#' @return Merged dataframe with merge diagnostics printed
merge_survey_with_distances <- function(survey_data, distance_panel = NULL) {

  # Use global distance_panel if not provided
  if (is.null(distance_panel)) {
    distance_panel <- get("distance_panel", envir = .GlobalEnv)
  }

  cat("\n=== Merging survey data with distance panel ===\n")
  cat(sprintf("Survey data: %d rows, %d unique schools\n",
              nrow(survey_data), n_distinct(survey_data$DESE.School.Code)))

  # Convert survey keys to match panel format
  survey_prepared <- survey_data %>%
    mutate(
      SCHID = as.character(DESE.School.Code),
      school_year = spring_year_to_school_year(year_spring)
    )

  # Check which school years are in survey vs panel
  survey_years <- unique(survey_prepared$school_year)
  panel_years <- unique(distance_panel$school_year)

  cat(sprintf("\nSurvey school years: %s\n", paste(survey_years, collapse = ", ")))
  cat(sprintf("Panel school years: %s\n", paste(panel_years, collapse = ", ")))
  cat(sprintf("Overlapping years: %s\n",
              paste(intersect(survey_years, panel_years), collapse = ", ")))

  # Handle schools with multiple buildings sharing the same SCHID
  # (e.g., Brookline Early Education Program has 5 locations with same ID)
  # Take minimum distance per SCHID+school_year for treatment assignment
  distance_panel_deduped <- distance_panel %>%
    group_by(SCHID, school_year) %>%
    slice_min(distance_miles, n = 1, with_ties = FALSE) %>%
    ungroup()

  # Left join: keep all survey rows, add distance info
  merged <- survey_prepared %>%
    left_join(
      distance_panel_deduped %>%
        select(SCHID, school_year, distance_miles, NAME, TOWN, TYPE_DESC,
               nearest_retailer_license, nearest_retailer_name),
      by = c("SCHID", "school_year")
    )

  # Merge diagnostics
  n_matched <- sum(!is.na(merged$distance_miles))
  n_unmatched <- sum(is.na(merged$distance_miles))

  cat(sprintf("\nMerge results:\n"))
  cat(sprintf("  Matched rows: %d (%.1f%%)\n",
              n_matched, 100 * n_matched / nrow(merged)))
  cat(sprintf("  Unmatched rows: %d (%.1f%%)\n",
              n_unmatched, 100 * n_unmatched / nrow(merged)))

  # Report unmatched by reason
  if (n_unmatched > 0) {
    unmatched <- merged %>% filter(is.na(distance_miles))

    # Check if school IDs exist in panel at all
    unmatched_schools <- unmatched %>%
      filter(!(SCHID %in% distance_panel$SCHID))
    unmatched_years <- unmatched %>%
      filter(SCHID %in% distance_panel$SCHID)

    cat(sprintf("  - School not in panel: %d rows (%d unique schools)\n",
                nrow(unmatched_schools), n_distinct(unmatched_schools$SCHID)))
    cat(sprintf("  - Year not in panel: %d rows\n", nrow(unmatched_years)))
  }

  # Add numeric IDs for did package
  merged <- merged %>%
    mutate(
      school_id_numeric = schid_to_numeric(SCHID),
      period = school_year_to_period(school_year)
    )

  cat(sprintf("\nFinal merged data: %d rows\n", nrow(merged)))

  return(merged)
}

# =============================================================================
# Step 4: Staggered DiD analysis function
# =============================================================================

#' Create treatment indicator and timing variables
#'
#' @param data Merged panel data
#' @param distance_threshold Distance in miles (treated if <= threshold)
#' @return Data with treatment variables added
create_treatment_vars <- function(data, distance_threshold) {

  # Create treatment indicator (1 if retailer within threshold)
  data <- data %>%
    mutate(
      treated = ifelse(!is.na(distance_miles) & distance_miles <= distance_threshold,
                       1, 0)
    )

  # Calculate treatment timing (first period when treated)
  # For never-treated units, g = 0
  treatment_timing <- data %>%
    filter(treated == 1) %>%
    group_by(school_id_numeric) %>%
    summarize(
      first_treated_period = min(period),
      .groups = "drop"
    )

  # Merge treatment timing back
  data <- data %>%
    left_join(treatment_timing, by = "school_id_numeric") %>%
    mutate(
      # g = first treated period, or 0 if never treated
      g = ifelse(is.na(first_treated_period), 0, first_treated_period)
    ) %>%
    select(-first_treated_period)

  return(data)
}

#' Fit staggered difference-in-differences model
#'
#' Uses Callaway & Sant'Anna (2021) estimator from the `did` package
#'
#' @param data Merged panel data from merge_survey_with_distances()
#' @param distance_threshold_miles Distance threshold for treatment (miles)
#' @param outcome_var Name of outcome variable (default: "anyCNN.Past31")
#' @param control_group Control group type: "nevertreated" or "notyettreated"
#' @param anticipation Number of anticipation periods (default: 0)
#' @param base_period Base period for pre-treatment: "varying" or "universal"
#' @return List with ATT estimates, aggregations, and event-study plot
fit_staggered_did <- function(data,
                              distance_threshold_miles,
                              outcome_var = "anyCNN.Past31",
                              control_group = "nevertreated",
                              anticipation = 0,
                              base_period = "varying") {

  cat(sprintf("\n=== Fitting Staggered DiD (threshold: %.1f miles) ===\n",
              distance_threshold_miles))

  # Create treatment variables
  data <- create_treatment_vars(data, distance_threshold_miles)

  # Summary of treatment groups
  cat("\nTreatment summary:\n")
  treatment_summary <- data %>%
    group_by(g) %>%
    summarize(
      n_obs = n(),
      n_schools = n_distinct(school_id_numeric),
      .groups = "drop"
    ) %>%
    arrange(g)
  print(treatment_summary)

  n_never_treated <- sum(treatment_summary$n_schools[treatment_summary$g == 0])
  n_treated_groups <- sum(treatment_summary$g > 0)

  cat(sprintf("\nNever-treated schools: %d\n", n_never_treated))
  cat(sprintf("Treatment cohorts: %d\n", n_treated_groups))

  # Check for required variation
  if (n_treated_groups == 0) {
    stop("No treated units found. Consider increasing distance threshold.")
  }
  if (n_never_treated == 0 && control_group == "nevertreated") {
    warning("No never-treated units. Switching to 'notyettreated' control group.")
    control_group <- "notyettreated"
  }

  # Remove rows with missing outcome
  data_complete <- data %>%
    filter(!is.na(.data[[outcome_var]]))

  cat(sprintf("\nObservations with non-missing outcome: %d\n", nrow(data_complete)))

  # Fit the model
  cat("\nFitting att_gt()...\n")

  att_gt_result <- att_gt(
    yname = outcome_var,
    tname = "period",
    idname = "school_id_numeric",
    gname = "g",
    data = data_complete,
    control_group = control_group,
    anticipation = anticipation,
    base_period = base_period
  )

  cat("Done.\n")

  # Aggregate results
  cat("\nAggregating results...\n")

  # Simple (overall) ATT
  att_simple <- aggte(att_gt_result, type = "simple")

  # Dynamic (event-study) ATT
  att_dynamic <- aggte(att_gt_result, type = "dynamic")

  # Calendar time ATT
  att_calendar <- aggte(att_gt_result, type = "calendar")

  # Group-specific ATT
  att_group <- aggte(att_gt_result, type = "group")

  # Event-study plot
  es_plot <- ggdid(att_dynamic) +
    labs(
      title = sprintf("Event Study: Effect of Retailer within %.1f miles",
                      distance_threshold_miles),
      subtitle = "Callaway & Sant'Anna (2021) Estimator",
      x = "Periods Relative to Treatment",
      y = "ATT"
    ) +
    theme_minimal() +
    geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.5)

  # Print summary
  cat("\n=== Results Summary ===\n")
  cat(sprintf("\nOverall ATT: %.4f (SE: %.4f)\n",
              att_simple$overall.att, att_simple$overall.se))
  cat(sprintf("95%% CI: [%.4f, %.4f]\n",
              att_simple$overall.att - 1.96 * att_simple$overall.se,
              att_simple$overall.att + 1.96 * att_simple$overall.se))

  # Return results
  return(list(
    att_gt = att_gt_result,
    att_simple = att_simple,
    att_dynamic = att_dynamic,
    att_calendar = att_calendar,
    att_group = att_group,
    event_study_plot = es_plot,
    data_with_treatment = data_complete,
    distance_threshold = distance_threshold_miles
  ))
}

#' Run DiD analysis across multiple distance thresholds
#'
#' Loops over a range of distance thresholds and collects ATT estimates
#'
#' @param data Merged panel data from merge_survey_with_distances()
#' @param distance_thresholds Vector of distance thresholds in miles (default: 1:25)
#' @param outcome_var Name of outcome variable (default: "anyCNN.Past31")
#' @param control_group Control group type: "nevertreated" or "notyettreated"
#' @param verbose Print progress messages (default: TRUE)
#' @return List with summary table, full results, and comparison plot
fit_did_multiple_thresholds <- function(data,
                                        distance_thresholds = 1:25,
                                        outcome_var = "anyCNN.Past31",
                                        control_group = "nevertreated",
                                        verbose = TRUE) {

  cat("\n")
  cat("=================================================================\n")
  cat("Running DiD analysis across multiple distance thresholds\n")
  cat(sprintf("Thresholds: %d to %d miles (%d total)\n",
              min(distance_thresholds), max(distance_thresholds),
              length(distance_thresholds)))
  cat("=================================================================\n\n")

  # Store results
  results_list <- list()
  summary_rows <- list()

  for (i in seq_along(distance_thresholds)) {
    threshold <- distance_thresholds[i]

    if (verbose) {
      cat(sprintf("[%d/%d] Fitting model for %.0f mile threshold...\n",
                  i, length(distance_thresholds), threshold))
    }

    # Try to fit the model (may fail if insufficient variation)
    result <- tryCatch({
      # Suppress the verbose output from fit_staggered_did
      invisible(capture.output({
        result_inner <- fit_staggered_did(
          data = data,
          distance_threshold_miles = threshold,
          outcome_var = outcome_var,
          control_group = control_group
        )
      }))
      result_inner
    }, error = function(e) {
      if (verbose) {
        cat(sprintf("  WARNING: Model failed for %.0f miles: %s\n",
                    threshold, e$message))
      }
      return(NULL)
    })

    if (!is.null(result)) {
      results_list[[as.character(threshold)]] <- result

      # Extract summary stats
      att <- result$att_simple$overall.att
      se <- result$att_simple$overall.se
      ci_lower <- att - 1.96 * se
      ci_upper <- att + 1.96 * se

      # Count treated vs never-treated
      treatment_counts <- result$data_with_treatment %>%
        group_by(g) %>%
        summarize(n_schools = n_distinct(school_id_numeric), .groups = "drop")

      n_never <- sum(treatment_counts$n_schools[treatment_counts$g == 0])
      n_treated <- sum(treatment_counts$n_schools[treatment_counts$g > 0])
      n_cohorts <- sum(treatment_counts$g > 0)

      summary_rows[[i]] <- data.frame(
        distance_miles = threshold,
        att = att,
        se = se,
        ci_lower = ci_lower,
        ci_upper = ci_upper,
        n_treated_schools = n_treated,
        n_never_treated = n_never,
        n_cohorts = n_cohorts,
        significant_05 = (ci_lower > 0) | (ci_upper < 0)
      )

      if (verbose) {
        cat(sprintf("  ATT = %.4f (SE = %.4f), treated = %d, never = %d\n",
                    att, se, n_treated, n_never))
      }
    } else {
      summary_rows[[i]] <- data.frame(
        distance_miles = threshold,
        att = NA_real_,
        se = NA_real_,
        ci_lower = NA_real_,
        ci_upper = NA_real_,
        n_treated_schools = NA_integer_,
        n_never_treated = NA_integer_,
        n_cohorts = NA_integer_,
        significant_05 = NA
      )
    }
  }

  # Combine summary
  summary_df <- bind_rows(summary_rows) %>% as_tibble()

  # Create comparison plot
  comparison_plot <- ggplot(summary_df %>% filter(!is.na(att)),
                            aes(x = distance_miles, y = att)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), alpha = 0.2, fill = "steelblue") +
    geom_line(color = "steelblue", linewidth = 1) +
    geom_point(aes(color = significant_05), size = 2) +
    scale_color_manual(
      values = c("FALSE" = "gray50", "TRUE" = "steelblue"),
      labels = c("FALSE" = "Not significant", "TRUE" = "p < 0.05"),
      name = "Significance"
    ) +
    scale_x_continuous(breaks = seq(0, max(distance_thresholds), by = 5)) +
    labs(
      title = "ATT by Distance Threshold",
      subtitle = "Effect of having a cannabis retailer within X miles",
      x = "Distance Threshold (miles)",
      y = "Average Treatment Effect on the Treated (ATT)"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  # Print summary table
  cat("\n")
  cat("=================================================================\n")
  cat("Summary of Results\n")
  cat("=================================================================\n\n")

  print(summary_df, n = nrow(summary_df))

  cat("\n")

  return(list(
    summary = summary_df,
    results = results_list,
    comparison_plot = comparison_plot
  ))
}

# =============================================================================
# Step 5: Generate fake survey data for testing
# =============================================================================

#' Generate synthetic survey data for testing
#'
#' Creates fake survey data with a known treatment effect for verification
#'
#' @param distance_panel The distance panel data
#' @param years Survey years to generate (spring years)
#' @param base_outcome Base outcome level (proportion)
#' @param treatment_effect Effect of having retailer nearby
#' @param noise_sd Standard deviation of noise
#' @param seed Random seed for reproducibility
#' @return Synthetic survey dataframe
generate_fake_survey_data <- function(distance_panel = NULL,
                                      years = c(2022, 2023, 2024, 2025),
                                      base_outcome = 0.15,
                                      treatment_effect = 0.03,
                                      noise_sd = 0.02,
                                      seed = 42) {

  set.seed(seed)

  if (is.null(distance_panel)) {
    distance_panel <- get("distance_panel", envir = .GlobalEnv)
  }

  cat("\n=== Generating fake survey data ===\n")
  cat(sprintf("Years: %s\n", paste(years, collapse = ", ")))
  cat(sprintf("Base outcome: %.2f\n", base_outcome))
  cat(sprintf("Treatment effect (retailer within 1 mile): %.3f\n", treatment_effect))

  # Get unique schools (dedupe by SCHID, taking first NAME/TOWN/TYPE_DESC)
  schools <- distance_panel %>%
    group_by(SCHID) %>%
    slice_head(n = 1) %>%
    ungroup() %>%
    select(SCHID, NAME, TOWN, TYPE_DESC) %>%
    distinct()

  # Sample schools for survey (not all schools are surveyed)
  n_survey_schools <- min(500, nrow(schools))
  survey_schools <- schools %>%
    slice_sample(n = n_survey_schools)

  cat(sprintf("Sampled %d schools for survey\n", n_survey_schools))

  # Create survey panel
  fake_survey <- expand.grid(
    DESE.School.Code = survey_schools$SCHID,
    year_spring = years,
    stringsAsFactors = FALSE
  ) %>%
    as_tibble()

  # Dedupe distance panel for schools with multiple buildings
  distance_panel_deduped <- distance_panel %>%
    group_by(SCHID, school_year) %>%
    slice_min(distance_miles, n = 1, with_ties = FALSE) %>%
    ungroup()

  # Add distance info to generate outcomes
  fake_survey <- fake_survey %>%
    mutate(school_year = spring_year_to_school_year(year_spring)) %>%
    left_join(
      distance_panel_deduped %>% select(SCHID, school_year, distance_miles),
      by = c("DESE.School.Code" = "SCHID", "school_year")
    )

  # Generate outcomes with treatment effect
  # True effect: increase in cannabis use when retailer within 1 mile
  fake_survey <- fake_survey %>%
    mutate(
      # Treatment indicator (within 1 mile)
      true_treated = ifelse(!is.na(distance_miles) & distance_miles <= 1, 1, 0),
      # Generate outcome with effect + noise
      anyCNN.Past31 = base_outcome +
        treatment_effect * true_treated +
        rnorm(n(), 0, noise_sd),
      # Bound between 0 and 1
      anyCNN.Past31 = pmax(0, pmin(1, anyCNN.Past31))
    ) %>%
    select(-school_year, -distance_miles, -true_treated)

  cat(sprintf("Generated %d survey observations\n", nrow(fake_survey)))
  cat(sprintf("Outcome range: [%.3f, %.3f]\n",
              min(fake_survey$anyCNN.Past31), max(fake_survey$anyCNN.Past31)))

  return(fake_survey)
}

# =============================================================================
# Step 6: Testing and verification
# =============================================================================

cat("\n")
cat("=================================================================\n")
cat("analysis_did.R loaded successfully\n")
cat("=================================================================\n")
cat("\n")
cat("Available functions:\n")
cat("  - merge_survey_with_distances(survey_data): Merge survey with distances\n")
cat("  - add_retailer_count(data, radius_miles): Add count of retailers within radius\n")
cat("  - fit_staggered_did(data, distance_threshold_miles): Fit single DiD model\n")
cat("  - fit_did_multiple_thresholds(data, 1:25): Fit DiD for multiple thresholds\n")
cat("  - generate_fake_survey_data(): Generate test data\n")
cat("\n")
cat("Example usage with real data:\n")
cat("  survey_data <- read_csv('your_survey.csv')\n")
cat("  merged_data <- merge_survey_with_distances(survey_data)\n")
cat("  merged_data <- add_retailer_count(merged_data, radius_miles = 5)\n")
cat("  multi_results <- fit_did_multiple_thresholds(merged_data, 1:25)\n")
cat("  print(multi_results$comparison_plot)\n")
cat("  write_csv(multi_results$summary, 'did_results_by_distance.csv')\n")
cat("\n")

# =============================================================================
# Optional: Run test with fake data
# =============================================================================

run_test <- function() {
  cat("\n")
  cat("=================================================================\n")
  cat("RUNNING TEST WITH FAKE DATA\n")
  cat("=================================================================\n")

  # Generate fake survey data
  fake_survey <- generate_fake_survey_data(
    years = c(2022, 2023, 2024, 2025),
    base_outcome = 0.15,
    treatment_effect = 0.03,  # True effect: 3 percentage points
    noise_sd = 0.02,
    seed = 42
  )

  # Merge with distance panel
  merged_data <- merge_survey_with_distances(fake_survey)

  # Verify merge
  cat("\n=== Merge Verification ===\n")
  cat(sprintf("Total rows: %d\n", nrow(merged_data)))
  cat(sprintf("Rows with distance: %d\n", sum(!is.na(merged_data$distance_miles))))

  # Check treatment timing with different thresholds
  cat("\n=== Treatment coverage by threshold ===\n")
  for (threshold in c(0.5, 1, 2, 3, 5)) {
    temp <- create_treatment_vars(merged_data, threshold)
    n_treated <- sum(temp$g > 0)
    n_never <- sum(temp$g == 0)
    pct_treated <- 100 * n_treated / (n_treated + n_never)
    cat(sprintf("  %.1f miles: %d treated, %d never (%.1f%% treated)\n",
                threshold, n_treated, n_never, pct_treated))
  }

  # Fit DiD model with 1 mile threshold (matches fake data generation)
  cat("\n")
  results <- fit_staggered_did(
    data = merged_data,
    distance_threshold_miles = 1,
    outcome_var = "anyCNN.Past31",
    control_group = "nevertreated"
  )

  # Show results
  cat("\n=== Test Results ===\n")
  cat(sprintf("True effect: 0.030\n"))
  cat(sprintf("Estimated ATT: %.4f (SE: %.4f)\n",
              results$att_simple$overall.att,
              results$att_simple$overall.se))

  # Check if estimate is close to true value
  est_lower <- results$att_simple$overall.att - 2 * results$att_simple$overall.se
  est_upper <- results$att_simple$overall.att + 2 * results$att_simple$overall.se

  if (0.03 >= est_lower && 0.03 <= est_upper) {
    cat("SUCCESS: True effect within 95% CI\n")
  } else {
    cat("NOTE: True effect outside 95% CI (may happen due to noise)\n")
  }

  return(results)
}

# Uncomment to run test:
# test_results <- run_test()
