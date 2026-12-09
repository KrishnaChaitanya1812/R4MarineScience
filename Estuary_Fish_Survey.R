# ==================================================
# MB5370 - R for Marine Science
# Keystone Exercise: Estuary Fish Survey
# Data Rescue Mission
# Author: Krishna Chaitanya Arugonda
# ==================================================

# Load required packages
library(tidyverse)
library(readxl)
library(lubridate)

# ==================================================
# PHASE 1: INGESTION AND DECONTAMINATION
# ==================================================

# Define the data folder
data_path <- "data/workshop2/"

# Locate the Excel catch log
catch_file <- paste0(data_path, "estuary_catch_log.xlsx")

# Identify all Excel spreadsheet tabs
sheets <- excel_sheets(catch_file)

# Read and combine all spreadsheet tabs
catch_raw <- map_dfr(sheets, function(sheet) {
  read_excel(catch_file, sheet = sheet)
})

# Import spatial metadata
metadata_raw <- read_csv(
  paste0(data_path, "estuary_metadata.csv")
)

# Import water quality sensor data
sonde_raw <- read_csv(
  paste0(data_path, "estuary_sonde_data.csv")
)

# Import species dictionary
dictionary_raw <- read_csv(
  paste0(data_path, "species_dictionary.csv")
)

# Inspect spreadsheet tabs
print(sheets)

# Inspect the structure of all four datasets
glimpse(catch_raw)
glimpse(metadata_raw)
glimpse(sonde_raw)
glimpse(dictionary_raw)


# Standardise text to lowercase with underscores
standardise_text <- function(x) {
  x |>
    str_squish() |>
    str_to_lower() |>
    str_replace_all("\\s+", "_")
}

# Clean fish catch data
catch_clean <- catch_raw |>
  mutate(
    site = standardise_text(site),
    species = standardise_text(species),
    date = as.Date(date)
  )

# Clean spatial metadata
metadata_clean <- metadata_raw |>
  rename(site = site_name) |>
  mutate(
    site = standardise_text(site),
    zone = factor(
      zone,
      levels = c("Upstream", "Middle",
                 "Downstream", "Marine")
    )
  )

# Clean species dictionary
dictionary_clean <- dictionary_raw |>
  mutate(
    common_name = standardise_text(common_name),
    scientific_name = str_squish(scientific_name)
  )

# Parse timestamps and remove sensor error values
sonde_clean <- sonde_raw |>
  mutate(
    site = standardise_text(site),
    timestamp = dmy_hm(timestamp, tz = "Australia/Brisbane"),
    across(
      c(temperature, salinity, turbidity),
      ~ na_if(.x, -999)
    )
  )

# Check for unsuccessful date conversions
sum(is.na(sonde_clean$timestamp))

# Check for remaining turbidity error values
sum(sonde_clean$turbidity == -999, na.rm = TRUE)


# ==================================================
# PHASE 2: RELATIONAL ARCHITECTURE
# ==================================================

# Calculate daily mean water quality measurements
sonde_daily <- sonde_clean |>
  mutate(
    date = as.Date(
      floor_date(timestamp, unit = "day"),
      tz = "Australia/Brisbane"
    )
  ) |>
  group_by(site, date) |>
  summarise(
    mean_temperature = mean(temperature, na.rm = TRUE),
    mean_salinity = mean(salinity, na.rm = TRUE),
    mean_turbidity = mean(turbidity, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric),
      ~ replace(.x, is.nan(.x), NA_real_)
    )
  )

head(sonde_daily)


# Check for unmatched species names
anti_join(
  catch_clean,
  dictionary_clean,
  by = c("species" = "common_name")
)

# Attach scientific names to catch records
catch_taxonomy <- catch_clean |>
  left_join(
    dictionary_clean,
    by = c("species" = "common_name")
  ) |>
  select(-species)

head(catch_taxonomy)

# Verify that lookup keys are unique
stopifnot(!anyDuplicated(metadata_clean$site))
stopifnot(!anyDuplicated(dictionary_clean$common_name))

# Combine catch, spatial and environmental data
master_initial <- catch_taxonomy |>
  left_join(metadata_clean, by = "site") |>
  left_join(sonde_daily, by = c("site", "date"))

glimpse(master_initial)


# ==================================================
# PHASE 3: ZERO-CATCH FRAMEWORK
# ==================================================

# AI prompt: Create a zero-catch framework using
# complete() and coalesce(), preserving observed
# site-date sampling combinations and attaching metadata.

# Verify recorded catch counts before filling absences
stopifnot(!anyNA(catch_taxonomy$scientific_name))
stopifnot(!anyNA(catch_taxonomy$count))
stopifnot(all(catch_taxonomy$count >= 0))

# Aggregate counts for each species per sampling event
catch_complete <- catch_taxonomy |>
  group_by(site, date, scientific_name) |>
  summarise(
    count = sum(count),
    .groups = "drop"
  ) |>
  complete(
    nesting(site, date),
    scientific_name = unique(dictionary_clean$scientific_name)
  ) |>
  mutate(
    count = coalesce(count, 0)
  )

# Reattach spatial and environmental information
master_data <- catch_complete |>
  left_join(metadata_clean, by = "site") |>
  left_join(sonde_daily, by = c("site", "date")) |>
  arrange(zone, site, date, scientific_name)

# Inspect the final master dataset
glimpse(master_data)

# Check number of zero-catch observations
sum(master_data$count == 0)

# Check for missing values
colSums(is.na(master_data))

# Check that each sampling event contains four taxa
master_data |>
  count(site, date) |>
  count(n)


# ==================================================
# PHASE 4: STATISTICAL EXTRACTION
# ==================================================

# Calculate summary statistics by species and zone
summary_table <- master_data |>
  group_by(scientific_name, zone) |>
  summarise(
    n_samples = n(),
    n_salinity = sum(!is.na(mean_salinity)),
    
    mean_count = mean(count, na.rm = TRUE),
    sd_count = sd(count, na.rm = TRUE),
    se_count = sd_count / sqrt(n_samples),
    
    sd_salinity = sd(mean_salinity, na.rm = TRUE),
    se_salinity = sd_salinity / sqrt(n_salinity),
    mean_salinity = mean(mean_salinity, na.rm = TRUE),
    
    .groups = "drop"
  ) |>
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 3)
    )
  ) |>
  arrange(scientific_name, zone)

View(summary_table)


write_csv(
  summary_table,
  "outputs/estuary/estuary_summary_statistics.csv"
)


# ==================================================
# PHASE 5: VISUAL COMMUNICATION
# ==================================================

# ggplot showing fish abundance along a salinity
# gradient, with ordered estuary zones and italic
# scientific names.

fish_plot <- master_data |>
  drop_na(mean_salinity, count) |>
  ggplot(
    aes(
      x = mean_salinity,
      y = count,
      colour = zone
    )
  ) +
  geom_point(
    size = 2.5,
    alpha = 0.65
  ) +
  facet_wrap(
    ~ scientific_name,
    ncol = 2
  ) +
  scale_colour_manual(
    values = c(
      "Upstream" = "#D4A017",
      "Middle" = "#2A9D8F",
      "Downstream" = "#2878B5",
      "Marine" = "#183B66"
    )
  ) +
  labs(
    title = "Fish abundance along an estuarine salinity gradient",
    subtitle = "Ross River Estuary, Townsville, Australia",
    x = "Mean daily salinity",
    y = "Fish abundance (individuals)",
    colour = "Estuary zone",
    caption = "Source: MB5370 Estuary Fish Survey dataset"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    strip.text = element_text(
      face = "italic",
      size = 12
    ),
    plot.title = element_text(
      face = "bold",
      size = 15
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.spacing = grid::unit(1.2, "lines"),
    plot.caption = element_text(
      colour = "grey40",
      size = 9
    )
  )

# Display the final plot
print(fish_plot)


# ==================================================
# EXPORT FINAL DELIVERABLES
# ==================================================

# Create an output folder
dir.create(
  "outputs/estuary",
  recursive = TRUE,
  showWarnings = FALSE
)

# Export the clean master dataset
write_csv(
  master_data,
  "outputs/estuary/estuary_master_data.csv"
)

# Export the statistical summary
write_csv(
  summary_table,
  "outputs/estuary/estuary_summary_statistics.csv"
)

# Export a high-resolution figure
ggsave(
  filename = "outputs/estuary/fish_salinity_gradient.png",
  plot = fish_plot,
  width = 12,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)

# Verify exported files
list.files("outputs/estuary")




# ==================================================
# FINAL QUALITY CONTROL
# ==================================================

# Number of observations
nrow(master_data)

# Number of zero-catch records
sum(master_data$count == 0)

# Check missing values
colSums(is.na(master_data))

# Check for remaining sensor error values
sum(master_data == -999, na.rm = TRUE)

# Check summary table
nrow(summary_table)

# Check missing salinity statistics
sum(is.na(summary_table$sd_salinity))