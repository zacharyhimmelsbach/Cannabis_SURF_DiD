# Geocode Massachusetts Cannabis Retail Addresses
# Uses tidygeocoder with the US Census Bureau geocoder (free, no API key needed)

library(tidyverse)
library(tidygeocoder)

# Read the data
licenses <- read_csv("data/l_licenses_commenceops.csv", show_col_types = FALSE)

# Filter to retailers only
retailers <- licenses |>
  filter(str_detect(LICENSE_TYPE, "Retailer"))

cat("Total retailer records:", nrow(retailers), "\n")

# Get unique addresses to geocode (avoid duplicate API calls)
unique_addresses <- retailers |>
  distinct(FULL_ADDRESS) |>
  # Clean up the address format for geocoding
  mutate(
    # Fix ZIP codes - pad to 5 digits if numeric
    address_clean = str_replace(
      FULL_ADDRESS,
      "([A-Z]{2}),?\\s*(\\d{1,5})$",
      function(m) {
        state <- str_extract(m, "[A-Z]{2}")
        zip <- str_extract(m, "\\d+$")
        zip_padded <- str_pad(zip, 5, pad = "0")
        paste0(state, " ", zip_padded)
      }
    )
  )

cat("Unique addresses to geocode:", nrow(unique_addresses), "\n")

# Geocode using Census Bureau geocoder
# This is free and works well for US addresses
cat("\nStarting geocoding (this may take a few minutes)...\n")

geocoded <- unique_addresses |>
  geocode(
    address = address_clean,
    method = "census",
    full_results = TRUE,
    verbose = TRUE
  )

# Check results
successful <- sum(!is.na(geocoded$lat))
cat("\nGeocoding complete!\n")
cat("Successfully geocoded:", successful, "of", nrow(geocoded),
    "(", round(100 * successful / nrow(geocoded), 1), "%)\n")

# Show any failures
failures <- geocoded |>
  filter(is.na(lat)) |>
  select(FULL_ADDRESS, address_clean)

if (nrow(failures) > 0) {
  cat("\nFailed to geocode", nrow(failures), "addresses:\n")
  print(failures, n = 20)
}

# Join coordinates back to full retailer data and convert date
retailers_geocoded <- retailers |>
  left_join(
    geocoded |> select(FULL_ADDRESS, lat, long, matched_address),
    by = "FULL_ADDRESS"
  ) |>
  mutate(
    COMMENCE_OPERATIONS_DATE = mdy(COMMENCE_OPERATIONS_DATE)
  )

# Save results
write_csv(geocoded, "clean_data/geocoded_addresses.csv")
write_csv(retailers_geocoded, "clean_data/retailers_geocoded.csv")

cat("\nOutput files saved:\n")
cat("  - geocoded_addresses.csv (unique addresses with coordinates)\n")
cat("  - retailers_geocoded.csv (full retailer data with coordinates)\n")

# Summary stats
cat("\nSummary of geocoded retailers:\n")
cat("  Total retailers:", nrow(retailers_geocoded), "\n")
cat("  With coordinates:", sum(!is.na(retailers_geocoded$lat)), "\n")
cat("  Missing coordinates:", sum(is.na(retailers_geocoded$lat)), "\n")
