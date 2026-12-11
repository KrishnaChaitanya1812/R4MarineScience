# Housekeeping
## Inventory every active object currently residing in session RAM
objects()
## Purge global environment
rm(list = ls())
# Confirm that global session memory now completely vacant
objects()

#-----------------------------------------------------------------------------------------------------#
#R4marinescience
##Workshop 1
###03/11/2026
# Load the primary data science framework and Excel import library
library(tidyverse)
library(readxl)
# Practice Import A: Loading a standard comma-separated plain text file
benthic_cover <- read.csv(here::here("data/reef_cover_log.csv"))
install.packages(c("here"))

# 1.4 Ingesting data into R

library(tidyverse)
library(readxl)
library(here)

list.files("data")

# Practice Import A: Loading a standard comma-separated plain text file
benthic_cover <- read_csv(here::here("data/reef_cover_log.csv"))

list.files("data/workshop1")
list.files("data", recursive = TRUE)

benthic_cover <- read_csv(
  here::here("data", "workshop1", "reef_cover_log.csv")
)

# Practice Import B: Parsing a tab-separated telemetry instrument array string
acoustic_stream <- read_tsv(here::here("data", "workshop1", "acoustic_telemetry_stream.txt"))

# Practice Import C: Targeting a specific sheet in a multi-tab Excel spreadsheet
fisheries_annual <- read_excel(here::here("data", "workshop1", "fish_catch_data.xlsx"), sheet = "Commercial_2026")

# Read in mangrove_data
mangrove_data <- read_csv(file = here::here("data","workshop1", "mangrove_survey_raw.csv"))

view(mangrove_data)

# Use args within read_csv to skip headers and declare missing flags
mangrove_data <- read_csv(
  here::here("data", "workshop1", "mangrove_survey_raw.csv"),
  skip = 5,   # Skip the first 5 lines of field notes
  na = c(".", "NA", "9999", "ND", "blank"))  # Convert known text alts to true NA

glimpse(benthic_cover)
glimpse(acoustic_stream)
glimpse(fisheries_annual)
glimpse(mangrove_data) 

# 1.5 Data frame architectures:
# Tibbles versus legacy tables

# Convert a tibble into a traditional data frame
benthic_cover_df <- as.data.frame(benthic_cover)

# Print the old-style dataframe structure to view
print(benthic_cover_df)

# And compare with tibble alternative
print(benthic_cover)

# Install the data package (execute this command once in your console pane and then delete!)
install.packages("palmerpenguins")

# Load the package data into active memory
library(palmerpenguins)
data("penguins")

# Examine the structure of the dataset - always do this when loading a new dataset!
glimpse(penguins) # tidyverse version (from dplyr package)
str(penguins) # base R version

# Generate an exploratory summary matrix
summary(penguins)

# Vertically slice specific morphometric variables by explicit name
morphology_metrics <- select(penguins, species, bill_length_mm, bill_depth_mm, body_mass_g)
glimpse(morphology_metrics)

# Retain a continuous block of attributes using the colon operator
spatial_block <- select(penguins, species:island)

# View the result
glimpse(spatial_block)

# Discard logistics tracking attributes while preserving everything else using the minus sign
clean_scientific_fields <- select(penguins, -year)
# View the result
glimpse(clean_scientific_fields)

# Isolate observations belonging to a single categorical target group
adelie_cohort <- filter(penguins, species == "Adelie")
# Examine the result
glimpse(adelie_cohort)

# Sift out individuals using continuous numerical boundary thresholds
# Preserves only large penguins whose mass exceeds 4500 grams
heavy_penguins <- filter(penguins, body_mass_g > 4500)

# Combine multiple conditional parameters across separate attributes
# Preserves records matching Gentoo penguins sampled explicitly on Biscoe Island
biscoe_gentoo <- filter(penguins, species == "Gentoo" & island == "Biscoe")

# Examine the result
glimpse(biscoe_gentoo)

# Sift records matching multiple targeting flags within an explicit set
sub_islands <- filter(penguins, island %in% c("Dream", "Torgersen"))

# Examine the result
glimpse(sub_islands)

nrow(adelie_cohort)
nrow(heavy_penguins)
nrow(biscoe_gentoo)
nrow(sub_islands)

# Sort penguins by ascending body mass (Default setting: Smallest mass first)
lightest_first <- arrange(penguins, body_mass_g)
# Examine the result
glimpse(lightest_first)
head(lightest_first)

# Sort penguins in descending sequence using the desc() layout wrapper
heaviest_first <- arrange(penguins, desc(body_mass_g))
# Examine the result
glimpse(heaviest_first)
head(heaviest_first)

# Execute nested sorting criteria: Group by species, then sort by descending bill length
stratified_morphology <- arrange(penguins, species, desc(bill_length_mm))
glimpse(stratified_morphology)
View(stratified_morphology)

penguins_subset <- mutate(penguins, bill_ratio = bill_length_mm / bill_depth_mm)
penguins_final <- filter(penguins_subset, species == "Adelie")

penguins_final <- penguins |>
  mutate(bill_ratio = bill_length_mm / bill_depth_mm) |>
  filter(species == "Adelie")

# 1.7.5 Computing new attributes with mutate()
# Calculate a new morphological ratio in our environment
penguin_ratios <- penguins  |> 
  mutate(body_mass_kg = body_mass_g / 1000,   # Convert grams to kilograms
         bill_ratio = bill_length_mm / bill_depth_mm  # Bill ratio
  )
# View your newly engineered variables appended to the far-right columns
glimpse(penguin_ratios)

# 1.8 Data aggregation and ecological summarisation
# Grouping our active memory penguins by species
grouped_penguins <- group_by(penguins, species)
# Notice that the table looks identical, but metadata notes 'Groups: species [3]'
print(grouped_penguins)

# Collapsing the buckets into explicit summary metrics
species_mass_summary <- summarise(grouped_penguins,
                                  mean_mass_g = mean(body_mass_g)
)
print(species_mass_summary)

# Overcoming the missing value trap using na.rm = TRUE
biological_signal <- penguins %>%
  group_by(species, sex) %>%
  summarise(
    sample_size = n(),                                     # Count total individuals per category
    mean_mass_g = mean(body_mass_g, na.rm = TRUE),         # Calculate mean ignoring missing cells
    sd_mass_g   = sd(body_mass_g, na.rm = TRUE)            # Standard deviation calculation
  )
print(biological_signal)


# Pipe directly from aggregation to plotting with error bars
mass_summary <- penguins |>
  group_by(species, island) |>
  summarise(
    mean_mass_g = mean(body_mass_g, na.rm = TRUE),
    .groups = "drop"
  )
# Display the summary table
print(mass_summary)

# Create a boxplot of penguin body mass
# by species and island

mass_boxplot <- penguins |>
  ggplot(aes(
    x = species,
    y = body_mass_g,
    fill = island
  )) +
  geom_boxplot(na.rm = TRUE) +
  labs(
    title = "Penguin Body Mass by Species and Island",
    x = "Penguin Species",
    y = "Body Mass (g)",
    fill = "Island"
  ) +
  theme_minimal()
# Display the boxplot
print(mass_boxplot)


# Create output directories if they do not exist:
if (!dir.exists("outputs/figures")) dir.create("outputs/figures") # folder for figs
if (!dir.exists("outputs/tables")) dir.create("outputs/tables") # folder for tables
if (!dir.exists("Rdata")) dir.create("Rdata") # folder for Rdata objects

# 1. Exporting our collapsed summary table as a universal flat text file
write_csv(biological_signal, "outputs/penguin_species_mass_summary.csv")

# 2. Saving as a native R binary file
saveRDS("penguin_species_mass_summary", "outputs/penguin_species_mass_summary.rds")

ggsave("outputs/mass_boxplot", 
       plot = mass_compare_plot, 
       width = 120, height = 120, 
       units = "mm", dpi = 300)