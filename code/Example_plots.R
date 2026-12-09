#### Techniques in Marine Biology I Final Project Analysis ##

# Import and read dataset ####
library(tidyverse)
library(readr)
library(dplyr)
library(ggplot2)
mangrove_raw <- read_csv("data/civ_mangrove_biomass_dataset.csv")

glimpse(mangrove_raw)
str(mangrove_raw)
summary(mangrove_raw)

# Select by attributes
mangrove_metrics <- select(mangrove_raw, plot, site, longitude, latitude, geometry, species, inventory_date, soil_sampling_date, total_biomass, soil_carbon_stock, total_carbon_stock)
# Mutate any incorrect names
mangrove_metrics_correction <- mangrove_metrics %>%
  mutate(species = recode_values(
    species,
    "Palétuvier blanc (Laguncularia racemosa), Palétuvier rouge (Rhizophora mangle)" ~ "Both",
    "Palétuvier rouge (Rhizophora mangle), Palétuvier blanc (Laguncularia racemosa)" ~ "Both",
    "Palétuvier rouge (Rhizophora mangle)" ~ "Rhizophora mangle",
    "Palétuvier blanc (Laguncularia racemosa)" ~ "Laguncularia racemosa",
    default = species
  ))

# Check total counts
table(mangrove_metrics_correction$species)

# Separate by sites
mangrove_fresco <- filter(mangrove_metrics_correction, site == "Fresco")
table(mangrove_fresco$species)

glimpse(mangrove_fresco)

mangrove_sassandra <- filter(mangrove_metrics_correction, site == "Sassandra")
table(mangrove_sassandra$species)

glimpse(mangrove_sassandra)

# Data frame counts between sites ####
fresco_site_count <- data.frame(
  Species = c("Rhizophora mangle", "Laguncularia racemosa", "Both"),
  Count = c(20, 0, 0)
)
glimpse(fresco_site_count)

sassandra_site_count <- data.frame(
  Species = c("Rhizophora mangle", "Laguncularia racemosa", "Both"),
  Count = c(177, 9, 94)
)
glimpse(sassandra_site_count)


total_species_count <- data.frame(
  Species = c("Rhizophora mangle", "Laguncularia racemosa", "Both"),
  Count = c(197, 9, 94)
)
glimpse(total_species_count)


# Bar chart of species composition ####
total_species_count %>%
  ggplot(aes(x = Species, y = Count, fill = Species))+
  geom_col()+
  labs(
    title = "Total Species Composition",
    x = "Species",
    y = "Count"
  )+
  theme_minimal(base_size = 10)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")

table(total_species_count)# Double check count line up with chart

# Combined Species Box Plots ####
# Boxplot (Soil Carbon Stocks)
mangrove_metrics_correction %>%
  ggplot(aes(x = species, y = soil_carbon_stock, fill = species)) +
  geom_boxplot(na.rm = TRUE)+
  coord_cartesian(ylim = c(0, 6000))+
  labs(
    title = "Soil Carbon Stocks by Species",
    x = "Species",
    y = "Carbon Stock (Mg C/ha)",
    fill = "Site"
  )+
  theme_minimal(base_size = 10)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")

# Boxplot (Total Carbon Stocks)
mangrove_metrics_correction %>%
  ggplot(aes(x = species, y = total_carbon_stock, fill = species)) +
  geom_boxplot(na.rm = TRUE)+
  coord_cartesian(ylim = c(0, 6000))+
  labs(
    title = "Total Carbon Stocks by Species",
    x = "Species",
    y = "Carbon Stock (Mg C/ha)",
    fill = "Site"
  )+
  theme_minimal(base_size = 10)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")

# Mangroves Fresco Boxplots ####
# Total Carbon
mangrove_fresco %>%
  ggplot(aes(x = species, y = total_carbon_stock, fill = site)) +
  geom_boxplot(na.rm = TRUE)+
  coord_cartesian(ylim = c(0, 6000))+
  scale_fill_manual(values = c("lightcoral"))+
  labs(
    title = "Fressco Total Carbon Stocks",
    x = "Species",
    y = "Carbon Stock (Mg C/ha)",
    fill = "Site"
  )+
  theme_minimal(base_size = 10)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")

# Soil Carbon
mangrove_fresco %>%
  ggplot(aes(x = species, y = soil_carbon_stock, fill = site)) +
  geom_boxplot(na.rm = TRUE)+
  coord_cartesian(ylim = c(0, 6000))+
  scale_fill_manual(values = c("lightcoral"))+
  labs(
    title = "Fressco Soil Carbon Stocks",
    x = "Species",
    y = "Carbon Stock (Mg C/ha)",
    fill = "Site"
  )+
  theme_minimal(base_size = 10)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")

# Mangroves Sassandra Boxplots ####
# Total Carbon
mangrove_sassandra %>%
  ggplot(aes(x = species, y = total_carbon_stock, fill = site)) +
  geom_boxplot(na.rm = TRUE)+
  scale_fill_manual(values = c("darkturquoise"))+
  labs(
    title = "Sassandra Total Carbon Stocks",
    x = "Species",
    y = "Carbon Stock (Mg C/ha)",
    fill = "Site"
  )+
  theme_minimal(base_size = 10)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")

# Soil Carbon
mangrove_sassandra %>%
  ggplot(aes(x = species, y = soil_carbon_stock, fill = site)) +
  geom_boxplot(na.rm = TRUE)+
  scale_fill_manual(values = c("darkturquoise"))+
  labs(
    title = "Sassandra Soil Carbon Stocks",
    x = "Species",
    y = "Carbon Stock (Mg C/ha)",
    fill = "Site"
  )+
  theme_minimal(base_size = 10)+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")

# Static map of mangrove sites
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

mangrove_locations <- st_as_sf(mangrove_metrics_correction, coords = c("longitude","latitude"), crs = 4326)

world_map <- ne_countries(scale = "medium", returnclass = "sf")
west_africa <- world_map %>%
  filter(subregion == "Western Africa")

site_polygons <- mangrove_locations %>%
  group_by(site) %>%
  summarise(geometry = st_union(geometry)) %>%
  st_convex_hull

# Broad map
ggplot()+
  geom_sf(data = west_africa, fill = "gray95", color = "gray60")+ # Basemap layer
  geom_sf(data = site_polygons, aes(fill = site, color = site), alpha = 0.3, linewidth = 1)+ # Polygon layer
  geom_sf(data = mangrove_locations, aes(color = site), size = 5)+
  coord_sf(xlim = c(-18,18), ylim = c(4, 28), expand = FALSE)+ # Zoom to map
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5))+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  labs(
    title = "Mangrove Sampling Sites (Côte d'Ivoire)",
    x = "Longitude",
    y = "Latitude",
  )+
  theme(legend.position = "bottom")

# Closeup map
ggplot()+
  geom_sf(data = west_africa, fill = "gray95", color = "gray60")+
  geom_sf(data = site_polygons, aes(fill = site, color = site), alpha = 0.3, linewidth = 1)+ # Polygon layer
  geom_sf(data = mangrove_locations, aes(color = site), size = 5)+
  coord_sf(xlim = c(-8.7,-2.5), ylim = c(4.5,10.7))+
  theme_minimal()+
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )+
  theme(legend.position = "none")
