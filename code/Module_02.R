#---------------------------------#
#MB5370 Techniques in Marine Science 1
#Programming Fundamentals
#< Gage Carr >

#---------------------------------#
#Module 02 Workshop 01. Wrangling and Plotting ####


# Housekeeping
## Inventory every active object currently residing in session RAM
objects()
## Purge global environment
rm(list = ls())
# Confirm that global session memory now completely vacant
objects()

## Try and set up a starter script for future data sets
library(tidyverse)
library(readxl)

# Practice Import A: Loading a standard comma-separated plain text file
benthic_cover <- read_csv(here::here("data/workshop1/reef_cover_log.csv"))

# Practice Import B: Parsing a tab-separated telemetry instrument array string
acoustic_stream <- read_tsv(here::here("data/workshop1/acoustic_telemetry_stream.txt"))

# Practice Import C: Targeting a specific sheet in a multi-tab Excel spreadsheet
fisheries_annual <- read_excel(here::here("data/workshop1/fish_catch_data.xlsx"), sheet = "Commercial_2026")

# Read in mangrove data
mangrove_data <- read_csv(file = here::here("data/workshop1/mangrove_survey_raw.csv"))

# Use args within read_csv to skip headers and declare missing flags
mangrove_data <-  read_csv(
  here::here("data/workshop1/mangrove_survey_raw.csv"),
  skip = 5, # Skip the first 5 lines of field notes
  na = c(".", "NA", "9999", "ND", "blank")) # Convert known text alts to true NA


# Tibbles vs. Legacy Tables ####

# Force a modern tibble to degreade into a legacy base R data frame structure
benthic_cover_df <-  as.data.frame(benthic_cover)

# Print the old-style dataframe structure to view
print(benthic_cover_df)
# And compare with tibble alternative
print(benthic_cover)

# Load palmerpenguins data into active memory
library(palmerpenguins)
data("penguins")

# Examine structure of dataset - always when loading a new dataset
glimpse(penguins) # tidyverse version (from dplyr package)
str(penguins) # base R version

# Generate exploratory summary matrix
summary(penguins)

# Isolating Attributes with select() ####

# Vertically slice specific morphometric variables by explicit name
morphology_metrics <- select(penguins, species, bill_length_mm, bill_depth_mm, body_mass_g)
glimpse(morphology_metrics)

# Retain a continuous block of attributes using the colon operator
spatial_block <-  select(penguins, species:island)

# Discard logistics tracking attributes while preserving everything else using the minus("-") sign
clean_scientific_fields <- select(penguins, -year)


# Sifting rows with filter() ####
# Isolate observations belonging to a single categorical target group
adelie_cohort <-  filter(penguins, species == "Adelie")
# Sift out individuals using continuous numerical boundary thresholds
#Preserves only large penguins whose mass exceeds 4500 grams
heavy_penguins <- filter(penguins, body_mass_g > 4500)

# Combine multiple conditional parameters across separate attributes
# Preserves records matching Gentoo penguins sampled explicitly on Biscoe Island
biscoe_gentoo <- filter(penguins, species == "Gentoo" & island == "Biscoe")

# Sift records matching multiple targeting flags within an explicit set
sub_islands <- filter(penguins, island %in% c("Dream", "Torgersen"))


# Ordering Sequences with Arrange() ####

# Sort penguins by ascending body mass (Default setting: Smallest mass first)
lightest_first <- arrange(penguins, (body_mass_g))

# Sort penguins in descending sequence using the desc() layout wrapper
heaviest_first <- arrange(penguins, desc(body_mass_g))

#Execute nested sorting criteria: Group by species, then sort by descending bill length
stratified_morphology <- arrange(penguins, species, desc(bill_length_mm))


# Introducing the Pipe (|>) ####

# Example
penguins_final <- penguins |>
  mutate(bill_ratio = bill_length_mm / bill_depth_mm) |>
  filter(species == "Adelie")

# Calculate a new morphological ratio in the environment
penguin_ratios <-  penguins |>
  mutate(body_mass_kg = body_mass_g/1000, # COnvert grams to kilograms
         bill_ratio = bill_length_mm / bill_depth_mm # Bill ratio
         )

# View newly engineered variables to the far-right columns
glimpse(penguin_ratios)


# Data Aggregation and Ecological Summarisation ####

# Grouping our active memory penguins by species
grouped_penguins <- group_by(penguins, species)

# Table looks identical, but metadata notes 'Groups: species [3]'
print(grouped_penguins)

# Collapsing buckets into explicit summary metrics
species_mass_summary <- summarise(grouped_penguins,
                                  mean_mass_g = mean(body_mass_g)
                                  )

print(species_mass_summary)

# Overcoming the missing value trap using na.rm = TRUE (%>% = |>(?))
biological_signal <-  penguins %>%
  group_by(species, sex) %>%
  summarise(
    sample_size = n(), # Count total individuals per category
    mean_mass_g = mean(body_mass_g, na.rm = TRUE), # Calculate mean ignoring missing cells
    sd_mass_g = sd(body_mass_g, na.rm = TRUE) # Standard deviation calculation
  )

print(biological_signal)


# Integrating sata grammar with visual disgnostics in qmd ####

# Pipe directly from aggregation to plotting with error bars
mass_compare_plot <-  penguins |>
  group_by(species, island) |>
  summarise(
    mean_mass = mean(body_mass_g, na.rm = TRUE),
    sd_mass = sd(body_mass_g, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) |>
  ggplot(aes(x = species, y = mean_mass, colour = island))+
  geom_point(size = 3)+
  geom_errorbar(aes(ymin = mean_mass - sd_mass,
                    ymax = mean_mass + sd_mass),
                width = 0.2) +
  labs(title = "Mean Body Mass by Species and Island",
       subtitle = "Error bars represent standard deviation",
       y = "Mean Body Mass (g)",
       x = "Species") +
  theme_minimal()

mass_compare_plot

# Challenge 1: Boxplot
penguins %>%
  ggplot(aes(x = species, y = body_mass_g, fill = island)) +
           geom_boxplot(na.rm = TRUE)+
         labs(
           x = "species",
           y = "Mean Mass (g)",
           fill = "Island"
         )+
           theme_minimal()

# Challenge 2:
mass_summary <-  penguins|>
  group_by(species, island) |>
  summarise(
    mean_mass = mean(body_mass_g, na.rm = TRUE),
    sd_mass = sd(body_mass_g, na.rm = TRUE),
    n = sum(!is.na(body_mass_g)),
    .groups = "drop"
  )|>
  ggplot(aes(x = species, y = mean_mass, colour = island))+
  geom_point(size = 3)+
  geom_errorbar(aes(ymin = mean_mass - sd_mass,
                    ymax = mean_mass + sd_mass),
                width = 0.2) +
  labs(title = "Mean Body Mass by Species and Island",
       subtitle = "Error bars represent standard deviation",
       y = "Mean Body Mass (g)",
       x = "Species") +
  theme_minimal()

mass_summary

# 1. Exporting collapsed summary table as a universal flat text file
write_csv(biological_signal, "outputs/penguin_species_mass_summary.csv")

# 2. Saving our cleaned morphological cohort table as a native R binary file
saveRDS(clean_scientific_fields, "outputs/clean_penguin_morphology_cohort.rds")

ggsave("outputs/mass_compare_plot.png",
       plot = mass_compare_plot,
       width = 120, height = 120,
       units = "mm", dpi = 300)


#---------------------------------#
#MB5370 Techniques in Marine Science 1
#Programming Fundamentals
#< Gage Carr >

#---------------------------------#
#Module 02 Workshop 02. Advanced Data Wrangling ####

library(tidyverse)
library(ggplot2)
library(palmerpenguins)

# Create a long version of the penguins dataset

penguins_long <-  penguins |>
  pivot_longer(
    cols = c(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g),
    names_to = "measurement_type",
    values_to = "value"
  )
# View the result
head(penguins_long)

# Visualizing distributions simultaneously (Histogram template(?))
penguins_long |>
  drop_na(value) |>
  ggplot(aes(x = value, fill = species))+
  geom_histogram(bins = 30, alpha = 0.7, colour = "black")+
  facet_wrap(~ measurement_type, scales = "free_x")+
  theme_minimal()+
  labs(
    title = "Morphometric distributions across penguin species",
    x = "Measurment value",
    y = "Frequency"
  )

# Widening Data
mass_summary <- penguins |>
  drop_na(body_mass_g) |>
  group_by(species, island) |>
  summarise(mean_mass = mean(body_mass_g))

head(mass_summary)

mass_matrix <- mass_summary |>
  pivot_wider(
    names_from = island,
    values_from = mean_mass
  )

head(mass_matrix)# NA shows up for any species not identified on an island

# Wrangling Strings and Dates ####

# Messy data frame of field sites
messy_sites <- tibble(
  site_id = c("Nelly Bay", "nelly_bay", "NELLY BAY", "Geoffrey_Bay", "geoffery bay")
)

# Using stringr within mutate to standardize(clean) the text
clean_sites <- messy_sites |>
  mutate(
    #1. Convert everything to lowercase
    site_clean = str_to_lower(site_id),
    #2. Replace any spaces with underscores
    site_clean = str_replace_all(site_clean, pattern = " ", replacement = "_"),
    #3. Trim any leading or trailing whitespace (invisible spaces at the ends)
    site_clean = str_trim(site_clean)
  )

print(clean_sites)

# Using lubricate
library(lubridate)

# Parsing different data formats
date_1 <- dmy("25/12/2026")
date_2 <- ymd("2026-12-25")

# R now recognizes these as identical date objects
date_1 == date_2

# A tibble of a raw sensor data with a messy character timestamp
sensor_data <- tibble(
  raw_time = c("14-05-2026 08:30:00", "14-05-2026 08:45:00", "14-05-2026 09:00:00"),
  temperature = c(24.5, 24.6, 24.4)
)

#Converting character strings to true POSIXct datetime objects
sensor_clean <- sensor_data |>
  mutate(
    true_time = dmy_hms(raw_time)
  )

print(sensor_clean)

# Relational Data: Joining Tables ####

# Table 1: Biological observation data
observations <- tibble(
  site_code = c("NB", "GB", "MI", "NB", "HB"),
  species = c("Trout", "Snapper", "Trout", "Cod", "Trout"),
  count = c(5, 2, 1, 3, 8)
)

# Table 2: Spatial metadata
site_metadata <- tibble(
  site_code = c("NB", "GB", "MI", "RP", "WP"),
  zone = c("Marine National Park", "Conservation Park", "Habitat Protection", "General Use", "Other Use"),
  lat = c(-19.16, -19.15, -19.14, -19.12, -19.11)
)

# Joining metadata to our observations
joined_data <- observations |>
  left_join(site_metadata, by = join_by(site_code))

print(joined_data)

# Inner Join
matched_data <- observations |>
  inner_join(site_metadata, by = join_by(site_code))

glimpse(matched_data)

# Which observations are missing from our metadata dictionary
missing_context <- observations |>
  anti_join(site_metadata, by = join_by(site_code))

# Handling Missing Values ####
# Raw data from an old temperature logger
logger_data <- tibble(
  depth_m = c(10, 20, 30, 40),
  temp_c = c(24.5, 24.1, -999, 23.5))# -999 is a known sensor error code

# Convert the -999 error codes to true NA values
fixed_logger <- logger_data |>
  mutate(temp_c = na_if(temp_c, -999))

print(fixed_logger)

# Coalesce
## Simulate some count data
shark_counts <- tibble(
  site = c("Reef_A", "Reef_B", "Reef_C"),
  shark_count = c(3, NA, 5))# The NA here actually means 0 sharks were seen

# Replace NA with 0
shark_fixed <- shark_counts |>
  mutate(shark_count = coalesce(shark_count, 0))

print(shark_fixed)

# NaN values
cpue_data <- tibble(
  site = c("Bay_1", "Bay_2"),
  catch = c(10, 0),
  effort_hours = c(2, 0))

# Calculating CPUE (catch / effort)
cpue_calc <- cpue_data |>
  mutate(
    cpue = catch / effort_hours)

print(cpue_calc)

# Complete()
raw_catch <- tibble(
  site = c("Reef_1", "Reef_1", "Reef_2"),
  species = c("Pmaculatus", "Pleopardus", "Pmaculatus"),
  count = c(5, 2, 8))

# Force inclusion of hidden zero-catch data
full_catch_matrix <- raw_catch |>
  complete(site, species, fill = list(count = 0))

print(full_catch_matrix)

# Drop_na()
sensor_log <- tibble(
  day = 1:4,
  salinity = c(35.2, 35.1, NA, 35.3)
)

# Remove any row where salinity is missing
clean_log <- sensor_log |>
  drop_na(salinity)

#---------------------------------#
# Exercises ####

## Exercise 01

# Messy metadata provided by your colleague
island_metadata <- tibble(
  island_name = c("biscoe", "Dream", "Torgersen"),
  station_install = c("15/01/2003", "22-03-2004", "05/11/2001"),
  latitude = c(-64.81, -64.73, -64.76)
)

print(island_metadata)

# Match island names in island_metadata to island names in penguin data
clean_sites <- tibble(
  island_name = c("biscoe", "Dream", "Torgersen")
)

clean_sites <- clean_sites |>
  mutate(
    #1. Convert first letter to uppercase
    island_name = str_to_sentence(island_name),
    #2. Trim any leading or trailing whitespace (invisible spaces at the ends)
    island_name = str_trim(island_name)
  )

print(clean_sites)


# Tibble of a raw sensor data with a messy character timestamp
station_install_data <- tibble(
  raw_date = c("15/01/2003", "22-03-2004", "05/11/2001"),
)

#Converting character strings to true POSIXct datetime objects
station_date_clean <- station_install_data |>
  mutate(
    true_date = dmy(raw_date)
  )

print(station_date_clean)

# Dropping columns
clean_sites <- clean_sites|> select(-island_name)
station_date_clean <- station_date_clean |> select(-raw_date)

# Clean metadata
clean_metadata <- tibble(
  clean_sites,
  station_date_clean,
  latitude = c(-64.81, -64.73, -64.76)
)

print(clean_metadata)


## Exercise 02

penguins_spatial <- penguins|>
  left_join(clean_metadata, by = join_by(island == clean_sites))


## Exercise 03

penguins_spatial <- penguins_spatial |>
  drop_na(body_mass_g)

# Group by species and island
mass_summary <- penguins_spatial|>
  group_by(species, island)|>
  #Summarise to find max body mass <max_mass = (max())>
  summarise(max_mass = max(body_mass_g))

head(mass_summary)

#Widen dataset
mass_matrix <- mass_summary|>
  pivot_wider(
    names_from = island,
    values_from = max_mass
  )

head(mass_matrix)

