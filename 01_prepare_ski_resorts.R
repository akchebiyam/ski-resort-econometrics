# ============================================================
# SKI RESORT ECONOMETRICS: SIMPLE DATA PREPARATION
# ============================================================
# Put this script and resorts_raw.csv in the same folder.
# Set that folder as the R working directory, then run:
#   source("01_prepare_ski_resorts.R")
#
# No packages are required.
# The script creates:
#   1. ski_resorts_clean.csv
#   2. Data_Dictionary.csv

input_file <- "resorts_raw.csv"
output_file <- "ski_resorts_clean.csv"
dictionary_file <- "Data_Dictionary.csv"

# Federal Reserve 2022 annual-average exchange rate:
# 1 euro = 1.0534 U.S. dollars.
usd_per_eur_2022 <- 1.0534

if (!file.exists(input_file)) {
  stop("Cannot find ", input_file, ". Put it in the same folder as this script.")
}

# ---------- Helper functions ----------

yes_no_to_binary <- function(x) {
  if (!all(x %in% c("Yes", "No"))) {
    stop("A Yes/No column contains an unexpected value.")
  }
  ifelse(x == "Yes", 1L, 0L)
}

safe_log <- function(x) {
  ifelse(!is.na(x) & x > 0, log(x), NA_real_)
}

# ---------- Import ----------

raw <- read.csv(
  input_file,
  check.names = FALSE,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA", "N/A", "NULL")
)

expected_columns <- c(
  "ID", "Resort", "Latitude", "Longitude", "Country", "Continent",
  "Price", "Season", "Highest point", "Lowest point", "Beginner slopes",
  "Intermediate slopes", "Difficult slopes", "Total slopes", "Longest run",
  "Snow cannons", "Surface lifts", "Chair lifts", "Gondola lifts",
  "Total lifts", "Lift capacity", "Child friendly", "Snowparks",
  "Nightskiing", "Summer skiing"
)

if (!identical(names(raw), expected_columns)) {
  stop("The input CSV does not have the expected 25-column Maven schema.")
}

# Convert valid Windows-1252 characters to UTF-8 and trim whitespace.
# Literal question marks already present in the source cannot be recovered.
character_columns <- vapply(raw, is.character, logical(1))
raw[character_columns] <- lapply(
  raw[character_columns],
  function(x) trimws(iconv(x, from = "windows-1252", to = "UTF-8", sub = "?"))
)

raw_rows <- nrow(raw)
exact_duplicates <- sum(duplicated(raw))
raw <- raw[!duplicated(raw), , drop = FALSE]

# ---------- Clean and engineer variables ----------

clean <- data.frame(
  resort_id = as.integer(raw$ID),
  resort = raw$Resort,
  latitude = as.numeric(raw$Latitude),
  longitude = as.numeric(raw$Longitude),
  country = raw$Country,
  continent = raw$Continent,
  price_eur = as.numeric(raw$Price),
  price_usd_2022 = as.numeric(raw$Price) * usd_per_eur_2022,
  season = raw$Season,
  highest_point_m = as.numeric(raw$`Highest point`),
  lowest_point_m = as.numeric(raw$`Lowest point`),
  beginner_slopes_km = as.numeric(raw$`Beginner slopes`),
  intermediate_slopes_km = as.numeric(raw$`Intermediate slopes`),
  difficult_slopes_km = as.numeric(raw$`Difficult slopes`),
  total_slopes_km = as.numeric(raw$`Total slopes`),
  longest_run_km = as.numeric(raw$`Longest run`),
  snow_cannons = as.numeric(raw$`Snow cannons`),
  surface_lifts = as.numeric(raw$`Surface lifts`),
  chair_lifts = as.numeric(raw$`Chair lifts`),
  gondola_lifts = as.numeric(raw$`Gondola lifts`),
  total_lifts = as.numeric(raw$`Total lifts`),
  lift_capacity_per_hour = as.numeric(raw$`Lift capacity`),
  child_friendly = yes_no_to_binary(raw$`Child friendly`),
  has_snowpark = yes_no_to_binary(raw$Snowparks),
  has_night_skiing = yes_no_to_binary(raw$Nightskiing),
  has_summer_skiing = yes_no_to_binary(raw$`Summer skiing`),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# Zero source prices are treated as unavailable, not as free tickets.
invalid_price <- is.na(clean$price_eur) | clean$price_eur <= 0
removed_for_price <- sum(invalid_price)
clean <- clean[!invalid_price, , drop = FALSE]
row.names(clean) <- NULL

clean$vertical_drop_m <- clean$highest_point_m - clean$lowest_point_m
clean$beginner_share <- clean$beginner_slopes_km / clean$total_slopes_km
clean$intermediate_share <- clean$intermediate_slopes_km / clean$total_slopes_km
clean$difficult_share <- clean$difficult_slopes_km / clean$total_slopes_km
clean$log_price_eur <- safe_log(clean$price_eur)
clean$log_total_slopes_km <- safe_log(clean$total_slopes_km)
clean$log_vertical_drop_m <- safe_log(clean$vertical_drop_m)
clean$log_lift_capacity <- safe_log(clean$lift_capacity_per_hour)
clean$lifts_per_10km_slopes <- 10 * clean$total_lifts / clean$total_slopes_km
clean$capacity_per_lift <- ifelse(
  clean$total_lifts > 0,
  clean$lift_capacity_per_hour / clean$total_lifts,
  NA_real_
)
clean$snow_cannons_per_km <- clean$snow_cannons / clean$total_slopes_km
clean$amenity_count <- clean$child_friendly + clean$has_snowpark +
  clean$has_night_skiing + clean$has_summer_skiing
clean$southern_hemisphere <- as.integer(clean$latitude < 0)

# ---------- Basic validation ----------

stopifnot(
  !anyDuplicated(clean$resort_id),
  all(clean$latitude >= -90 & clean$latitude <= 90),
  all(clean$longitude >= -180 & clean$longitude <= 180),
  all(clean$price_eur > 0),
  all(abs(clean$price_usd_2022 - clean$price_eur * usd_per_eur_2022) < 1e-10),
  all(clean$highest_point_m >= clean$lowest_point_m),
  all(clean$total_slopes_km > 0)
)

# ---------- Export cleaned data ----------

write.csv(
  clean,
  output_file,
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

# ---------- Create matching data dictionary ----------

definitions <- c(
  "Unique source resort ID",
  "Resort or linked ski-area name",
  "Resort latitude",
  "Resort longitude",
  "Country",
  "Continent",
  "Historical main-season adult one-day ticket price in euros",
  "Ticket price converted at 1 EUR = 1.0534 USD",
  "Typical operating season label",
  "Highest skiable point",
  "Lowest skiable point",
  "Beginner/easy slope length",
  "Intermediate slope length",
  "Difficult/advanced slope length",
  "Total slope length",
  "Longest continuous run; source zeros may mean unreported",
  "Number of snowmaking cannons",
  "Number of surface lifts",
  "Number of chair lifts",
  "Number of gondola-type lifts",
  "Total lifts",
  "Maximum lift-system passenger throughput per hour",
  "1 if child friendly, otherwise 0",
  "1 if a snowpark is available, otherwise 0",
  "1 if night skiing is available, otherwise 0",
  "1 if summer skiing is available, otherwise 0",
  "Highest point minus lowest point",
  "Beginner slope length divided by total slope length",
  "Intermediate slope length divided by total slope length",
  "Difficult slope length divided by total slope length",
  "Natural logarithm of ticket price in euros",
  "Natural logarithm of total slope length",
  "Natural logarithm of vertical drop",
  "Natural logarithm of lift capacity; blank when capacity is zero",
  "Total lifts per 10 kilometers of slopes",
  "Lift capacity divided by total lifts; blank when total lifts is zero",
  "Snow cannons per kilometer of slopes",
  "Count of four amenities",
  "1 for resorts south of the equator, otherwise 0"
)

units <- setNames(rep("none", ncol(clean)), names(clean))
units[c("latitude", "longitude")] <- "decimal degrees"
units["price_eur"] <- "EUR"
units["price_usd_2022"] <- "nominal 2022-average USD"
units[c("highest_point_m", "lowest_point_m", "vertical_drop_m")] <- "meters"
units[c(
  "beginner_slopes_km", "intermediate_slopes_km", "difficult_slopes_km",
  "total_slopes_km", "longest_run_km"
)] <- "kilometers"
units[c(
  "snow_cannons", "surface_lifts", "chair_lifts", "gondola_lifts",
  "total_lifts", "amenity_count"
)] <- "count"
units["lift_capacity_per_hour"] <- "passengers/hour"
units[c(
  "child_friendly", "has_snowpark", "has_night_skiing", "has_summer_skiing",
  "southern_hemisphere"
)] <- "0/1"
units[c("beginner_share", "intermediate_share", "difficult_share")] <- "proportion"
units["log_price_eur"] <- "natural log EUR"
units["log_total_slopes_km"] <- "natural log km"
units["log_vertical_drop_m"] <- "natural log meters"
units["log_lift_capacity"] <- "natural log passengers/hour"
units["lifts_per_10km_slopes"] <- "lifts per 10 km"
units["capacity_per_lift"] <- "passengers/hour/lift"
units["snow_cannons_per_km"] <- "cannons/km"

roles <- setNames(rep("explanatory variable", ncol(clean)), names(clean))
roles[c("resort_id", "resort")] <- "identifier"
roles[c("price_eur", "price_usd_2022", "log_price_eur")] <-
  "alternative dependent variable"

source_variables <- c(
  "resort_id", "resort", "latitude", "longitude", "country", "continent",
  "price_eur", "season", "highest_point_m", "lowest_point_m",
  "beginner_slopes_km", "intermediate_slopes_km", "difficult_slopes_km",
  "total_slopes_km", "longest_run_km", "snow_cannons", "surface_lifts",
  "chair_lifts", "gondola_lifts", "total_lifts", "lift_capacity_per_hour",
  "child_friendly", "has_snowpark", "has_night_skiing", "has_summer_skiing"
)
sources <- ifelse(
  names(clean) %in% source_variables,
  "Maven Analytics resorts table",
  "Derived in this R script"
)
sources[names(clean) == "price_usd_2022"] <-
  "Derived using Federal Reserve 2022 annual-average exchange rate"

dictionary <- data.frame(
  variable = names(clean),
  definition = definitions,
  type = vapply(clean, function(x) class(x)[1], character(1)),
  unit = unname(units[names(clean)]),
  role = unname(roles[names(clean)]),
  source = sources,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

stopifnot(identical(dictionary$variable, names(clean)))

write.csv(
  dictionary,
  dictionary_file,
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

cat("Finished.\n")
cat("Raw rows:", raw_rows, "\n")
cat("Exact duplicate rows removed:", exact_duplicates, "\n")
cat("Rows removed for unavailable price:", removed_for_price, "\n")
cat("Clean rows:", nrow(clean), "\n")
cat("Clean columns:", ncol(clean), "\n")
cat("Created:", output_file, "\n")
cat("Created:", dictionary_file, "\n")
