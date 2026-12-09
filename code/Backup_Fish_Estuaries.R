# Keystone Species Exercise ####
# Workshop 02 ##

library(tidyverse)
library(readxl)
library(ggplot2)
library(lubridate)
library(readr)
library(psych)
# Importing Files ####
# Estuary_catch_log file
catch_log_path <- "C:/R Studio/Techniques in Marine Science I/Module 2/MB5370_Module_2_Coding/estuary_catch_log.xlsx"

excel_sheets("C:/R Studio/Techniques in Marine Science I/Module 2/MB5370_Module_2_Coding/estuary_catch_log.xlsx")

combined_catch_log <- catch_log_path %>%
  excel_sheets() %>%
  set_names() %>%
  map(\(sheet) read_excel("C:/R Studio/Techniques in Marine Science I/Module 2/MB5370_Module_2_Coding/estuary_catch_log.xlsx", sheet = sheet)) %>%
  bind_rows(.id = "sheet_name")

# estuary_catch_log <- read_excel("C:/R Studio/Techniques in Marine Science I/Module 2/MB5370_Module_2_Coding/estuary_catch_log.xlsx")
# view(estuary_catch_log)

# Estuary_metadata file
estuary_metadata <- read_csv("C:/R Studio/Techniques in Marine Science I/Module 2/MB5370_Module_2_Coding/estuary_metadata.csv")
view(estuary_metadata)

# Estuary_sonde_data file
estuary_sonde_data <- read_csv("C:/R Studio/Techniques in Marine Science I/Module 2/MB5370_Module_2_Coding/estuary_sonde_data.csv")
view(estuary_sonde_data)

# Species Dictionary file
species_dictionary <- read_csv("C:/R Studio/Techniques in Marine Science I/Module 2/MB5370_Module_2_Coding/species_dictionary.csv")
view(species_dictionary)

# Changing names ####
# Changing fish names from <common> --> <scientific> [estuary_catch_log] ##
table(combined_catch_log$species)

ecl_fish_corrections <- combined_catch_log %>%
  mutate(species = recode_values(
    species,
    "barramundi" ~ "Lates calcarifer",
    "bream" ~ "Acanthopagrus spp.",
    "MANGROVE JACK" ~ "Lutjanus argentimaculatus",
    "flathead" ~ "Platycephalus spp.",
    default = species
  ))

table(ecl_fish_corrections$species)

# Changing site names from <UPPER> --> <lower> [estuary_catch_log] ##
table(ecl_fish_corrections$site)

ecl_name_clean <- ecl_fish_corrections %>%
  mutate(site = recode_values(
    site,
    "Lower_ross" ~ "lower_ross",
    "Mid_Ross" ~ "mid_ross",
    "ROSS MOUTH" ~ "ross_mouth",
    "Upper Ross" ~ "upper_ross",
    default = site
  ))

ecl_name_clean$sheet_name <- NULL
table(ecl_name_clean$site)

# Changing site names from <UPPER> --> <lower> [estuary_metadata] ##
estuary_metadata_clean <- estuary_metadata %>%
  mutate(site_name = recode_values(
    site_name,
    "LOWER ROSS" ~ "lower_ross",
    "Upper_Ross" ~ "upper_ross",
    default = site_name
  ))

table(estuary_metadata_clean$site_name)

estuary_metadata_clean <- estuary_metadata_clean %>% rename(site = site_name)

# Changing dates to scientific format ####
# [estuary_sonde_data] ##
sum(is.na(estuary_sonde_data$timestamp)) # Check for missing values

# Convert to ydm format
sonde_clean <- estuary_sonde_data %>%
  mutate(
    timestamp = dmy_hm(timestamp)
  )

sum(is.na(sonde_clean$timestamp)) # Double check for any missing timestamp values
sonde_clean$timestamp <- as.Date(sonde_clean$timestamp) # Overwrite date column

glimpse(sonde_clean$timestamp) # Glimpse new dates

# Adding NA Values [sonde_clean]
sum(sonde_clean$turbidity == 0, na.rm = TRUE) # Total '0' values
sum(sonde_clean$turbidity == -999, na.rm = TRUE) # Total '-999' values

sonde_clean_na <- sonde_clean %>%
  mutate(turbidity = case_when(
    turbidity %in% c(-999, 0) ~ NA,
    .default = turbidity
  ))

sum(is.na(sonde_clean_na$turbidity)) # Check to see NA values

# Summarize water sensor data ####

# daily_site_temp <- sonde_na_val %>%
#   # Convert datetime to just the Date (if it already is a Date, this keeps it as-is)
#   mutate(timestamp = as.Date(timestamp)) %>% 
#   # Group by both site and the new day column
#   group_by(site, timestamp) %>% 
#   # Calculate the mean, ignoring missing values (NAs)
#   summarise(mean_temp = mean(temperature, na.rm = TRUE), .groups = "drop")

# daily_site_sal <- sonde_na_val %>%
#   # Convert datetime to just the Date (if it already is a Date, this keeps it as-is)
#   mutate(timestamp = as.Date(timestamp)) %>% 
#   # Group by both site and the new day column
#   group_by(site, timestamp) %>% 
#   # Calculate the mean, ignoring missing values (NAs)
#   summarise(mean_sal = mean(salinity, na.rm = TRUE), .groups = "drop")
#   

# Salinity and temperature means (by site, timestamp)
daily_site_means <- sonde_clean_na %>%
  mutate(timestamp = as.Date(timestamp)) %>%
  group_by(site, timestamp) %>%
  summarise(
    across(c(temperature, salinity), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  )

daily_site_means <- daily_site_means %>% rename(date = timestamp)

glimpse(daily_site_means) # Glimpse table means

# Grand Merge ####
# Merge metadata into daily_site_means
merged_means_metadata <- daily_site_means %>%
  left_join(estuary_metadata_clean, by = "site")

# Merge catch data into merged_means_metadata
merged_tables_all <- ecl_name_clean %>%
  left_join(merged_means_metadata, by = c("date", "site"))

# Summary Table ####
# Mean and SD of scientific species across each zone
summary_stats <- merged_tables_all %>%
  group_by(site, species) %>%
  summarise(
    n = n(),
    mean_salinity = mean(salinity, na.rm = TRUE),
    sd_salinity = sd(salinity, na.rm = TRUE),
    se_salinity = sd_salinity / sqrt(n),
    mean_species = mean(count, na.rm = TRUE),
    sd_species = sd(count, na.rm = TRUE),
    se_species = sd_species / sqrt(n)
  )

table(summary_stats)

se <- function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))
