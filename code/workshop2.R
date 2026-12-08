# Workshop 2 - Advanced Data Wrangling
# Author: Amal Shahanas
# AI Assistance Declaration
# ChatGPT was used to assist with R code generation,
# data cleaning, troubleshooting, data integration,
# statistical summaries and visualisation.
# The code was executed and the outputs were checked
# during the workshop.
# Load required packages
library(tidyverse)
library(lubridate)

# Check available Workshop 2 datasets
list.files("data/workshop2", recursive = TRUE)

# Load Excel package
library(readxl)

# Import datasets
catch_log <- read_excel("data/workshop2/estuary_catch_log.xlsx")

metadata <- read_csv("data/workshop2/estuary_metadata.csv")

sonde_data <- read_csv("data/workshop2/estuary_sonde_data.csv")

species_dictionary <- read_csv("data/workshop2/species_dictionary.csv")

# Examine the datasets
glimpse(catch_log)
glimpse(metadata)
glimpse(sonde_data)
glimpse(species_dictionary)

# Examine column names
names(catch_log)
names(metadata)
names(sonde_data)
names(species_dictionary)

# Check the Excel sheet names
excel_sheets("data/workshop2/estuary_catch_log.xlsx")
# AI prompt summary: Help me import all four Excel
# worksheets and combine the fish catch records
# into a single dataset using R.
# Import all Excel sheets
catch_file <- "data/workshop2/estuary_catch_log.xlsx"

sheet_names <- excel_sheets(catch_file)

catch_sheets <- setNames(
  lapply(sheet_names, function(x) {
    read_excel(catch_file, sheet = x)
  }),
  sheet_names
)

# Examine the columns in each sheet
lapply(catch_sheets, names)
# Combine all four catch datasets
catch_combined <- bind_rows(catch_sheets, .id = "source_sheet")

# Examine the combined dataset
glimpse(catch_combined)

# Check the total number of records
nrow(catch_combined)

# View the combined dataset
View(catch_combined)
# Clean site and species names
# AI prompt summary: Help me standardise site and
# species names, format dates and check for missing
# values in the combined fish catch dataset.
catch_clean <- catch_combined %>%
  mutate(
    site = str_to_lower(str_squish(site)),
    site = str_replace_all(site, " ", "_"),
    species = str_to_lower(str_squish(species)),
    date = as.Date(date)
  )

# Check cleaned site and species names
unique(catch_clean$site)
unique(catch_clean$species)

# Check missing values
colSums(is.na(catch_clean))
# Clean species dictionary
species_dictionary_clean <- species_dictionary %>%
  mutate(
    common_name = str_to_lower(str_squish(common_name))
  )

# Join catch data with species dictionary
# AI prompt summary: Help me join the fish catch
# dataset with the species dictionary to obtain
# scientific names and identify unmatched records.
catch_joined <- catch_clean %>%
  left_join(
    species_dictionary_clean,
    by = c("species" = "common_name")
  )

# Check joined dataset
glimpse(catch_joined)

# Check missing scientific names
sum(is.na(catch_joined$scientific_name))

# View dataset
View(catch_joined)
# Identify species with missing scientific names
catch_joined %>%
  filter(is.na(scientific_name)) %>%
  count(species)

# Examine the species dictionary
print(species_dictionary_clean)
# Correct species name formatting
species_dictionary_clean <- species_dictionary_clean %>%
  mutate(
    common_name = str_replace_all(common_name, "_", " ")
  )

# Join the corrected datasets
catch_joined <- catch_clean %>%
  left_join(
    species_dictionary_clean,
    by = c("species" = "common_name")
  )

# Check missing scientific names again
sum(is.na(catch_joined$scientific_name))

# View corrected dataset
View(catch_joined)
# Clean site metadata
metadata_clean <- metadata %>%
  mutate(
    site_name = str_to_lower(str_squish(site_name)),
    site_name = str_replace_all(site_name, " ", "_")
  )

# Check site names
print(metadata_clean)

# Compare site names between datasets
unique(catch_joined$site)
unique(metadata_clean$site_name)
# Join catch data with site metadata
catch_metadata <- catch_joined %>%
  left_join(
    metadata_clean,
    by = c("site" = "site_name")
  )

# Check the combined dataset
glimpse(catch_metadata)

# Check missing values
colSums(is.na(catch_metadata))

# View the dataset
View(catch_metadata)
# Clean environmental sensor data
# AI prompt summary: Help me clean the environmental
# dataset, standardise site names, convert timestamps
# into dates and identify invalid measurements.
sonde_clean <- sonde_data %>%
  mutate(
    site = str_to_lower(str_squish(site)),
    site = str_replace_all(site, " ", "_"),
    timestamp = dmy_hm(timestamp, tz = "Australia/Brisbane"),
    date = as.Date(timestamp, tz = "Australia/Brisbane")
  )

# Examine cleaned sensor data
glimpse(sonde_clean)

# Check site names
unique(sonde_clean$site)

# Check missing values
colSums(is.na(sonde_clean))
# Calculate daily environmental averages
sonde_daily <- sonde_clean %>%
  group_by(site, date) %>%
  summarise(
    mean_temperature = mean(temperature, na.rm = TRUE),
    mean_salinity = mean(salinity, na.rm = TRUE),
    mean_turbidity = mean(turbidity, na.rm = TRUE),
    .groups = "drop"
  )

# Examine daily environmental data
glimpse(sonde_daily)

# Check number of records
nrow(sonde_daily)

# View daily averages
View(sonde_daily)
# Check environmental data ranges
summary(sonde_clean$temperature)
summary(sonde_clean$salinity)
summary(sonde_clean$turbidity)

# Count negative environmental readings
sum(sonde_clean$turbidity < 0)
sum(sonde_clean$salinity < 0)

# Examine negative turbidity readings
sonde_clean %>%
  filter(turbidity < 0) %>%
  head(10)
# Replace invalid environmental readings
sonde_clean <- sonde_clean %>%
  mutate(
    turbidity = if_else(turbidity < 0, NA_real_, turbidity),
    salinity = if_else(salinity < 0, NA_real_, salinity)
  )

# Check corrected environmental data
summary(sonde_clean$turbidity)
summary(sonde_clean$salinity)

# Check remaining negative values
sum(sonde_clean$turbidity < 0, na.rm = TRUE)
sum(sonde_clean$salinity < 0, na.rm = TRUE)
# Recalculate daily averages after quality control
sonde_daily <- sonde_clean %>%
  group_by(site, date) %>%
  summarise(
    mean_temperature = mean(temperature, na.rm = TRUE),
    mean_salinity = mean(salinity, na.rm = TRUE),
    mean_turbidity = mean(turbidity, na.rm = TRUE),
    .groups = "drop"
  )

# Check corrected daily averages
summary(sonde_daily)

# Check missing values
colSums(is.na(sonde_daily))

# View corrected daily data
View(sonde_daily)
# Combine fish catch and environmental data
catch_final <- catch_metadata %>%
  left_join(sonde_daily, by = c("site", "date"))

# Examine the final dataset
glimpse(catch_final)

# Check number of records
nrow(catch_final)

# Check missing values
colSums(is.na(catch_final))

# View final dataset
View(catch_final)
# Save the final cleaned dataset
write_csv(catch_final, "outputs/workshop2_cleaned_data.csv")

# Confirm that the file has been saved
file.exists("outputs/workshop2_cleaned_data.csv")
# Calculate total catch for each species
species_summary <- catch_final %>%
  group_by(species) %>%
  summarise(
    total_catch = sum(count),
    mean_catch = mean(count),
    .groups = "drop"
  )
# AI prompt summary: Help me calculate catch
# summaries by site and species and create
# graphs to visualise catch patterns and their
# relationship with environmental conditions.
# Graph 1: Total fish catch by site

site_plot <- ggplot(site_summary,
                    aes(x = site, y = total_catch, fill = site)) +
  geom_col() +
  labs(
    title = "Total Fish Catch by Sampling Site",
    x = "Sampling Site",
    y = "Total Fish Catch"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(site_plot)

# Save the graph
ggsave("outputs/workshop2_site_plot.png",
       plot = site_plot,
       width = 8,
       height = 5,
       dpi = 300)
print(species_summary)

# Calculate total catch at each site
site_summary <- catch_final %>%
  group_by(site) %>%
  summarise(
    total_catch = sum(count),
    .groups = "drop"
  )

print(site_summary)

# Save summary tables
write_csv(species_summary, "outputs/workshop2_species_summary.csv")
write_csv(site_summary, "outputs/workshop2_site_summary.csv")
# Graph 1: Total fish catch by site

site_plot <- ggplot(site_summary,
                    aes(x = site, y = total_catch, fill = site)) +
  geom_col() +
  labs(
    title = "Total Fish Catch by Sampling Site",
    x = "Sampling Site",
    y = "Total Fish Catch"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(site_plot)

# Save the graph
ggsave("outputs/workshop2_site_plot.png",
       plot = site_plot,
       width = 8,
       height = 5,
       dpi = 300)
# Graph 2: Total fish catch by species

species_plot <- ggplot(species_summary,
                       aes(x = species, y = total_catch,
                           fill = species)) +
  geom_col() +
  labs(
    title = "Total Fish Catch by Species",
    x = "Fish Species",
    y = "Total Fish Catch"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(species_plot)

# Save the graph
ggsave("outputs/workshop2_species_plot.png",
       plot = species_plot,
       width = 8,
       height = 5,
       dpi = 300)
# Graph 3: Relationship between salinity and fish catch

salinity_plot <- ggplot(catch_final,
                        aes(x = mean_salinity,
                            y = count,
                            colour = species)) +
  geom_point(alpha = 0.6) +
  labs(
    title = "Relationship Between Salinity and Fish Catch",
    x = "Mean Daily Salinity",
    y = "Fish Count",
    colour = "Species"
  ) +
  theme_minimal()

print(salinity_plot)

# Save the graph
ggsave("outputs/workshop2_salinity_plot.png",
       plot = salinity_plot,
       width = 8,
       height = 5,
       dpi = 300)
# Check missing site, date and species combinations

catch_final %>%
  count(site, date, species) %>%
  filter(n > 1)

# Check the number of sampling dates

n_distinct(catch_final$date)

# Check the number of species

n_distinct(catch_final$species)

# Check the number of sampling sites

n_distinct(catch_final$site)
# Include zero-catch observations
# AI prompt summary: Help me create a complete
# dataset containing every species at every site
# on each sampling date and include zero catches.
catch_complete <- catch_final %>%
  select(site, date, species, count) %>%
  complete(site, date, species,
           fill = list(count = 0)) %>%
  left_join(species_dictionary_clean,
            by = c("species" = "common_name")) %>%
  left_join(metadata_clean,
            by = c("site" = "site_name")) %>%
  left_join(sonde_daily,
            by = c("site", "date"))

# Check the completed dataset
nrow(catch_complete)

# Check zero catches
sum(catch_complete$count == 0)

# Check missing values
colSums(is.na(catch_complete))

View(catch_complete)
# Save the completed dataset
write_csv(catch_complete,
          "outputs/workshop2_cleaned_data.csv")

# Calculate summary statistics by species and zone

zone_summary <- catch_complete %>%
  group_by(species, zone) %>%
  summarise(
    mean_count = mean(count),
    sd_count = sd(count),
    mean_salinity = mean(mean_salinity),
    sd_salinity = sd(mean_salinity),
    .groups = "drop"
  )

# Display summary table
print(zone_summary, n = 16)

# Save summary table
write_csv(zone_summary,
          "outputs/workshop2_zone_summary.csv")

View(zone_summary)

# Multi-panel salinity graph

salinity_panel <- ggplot(
  catch_complete,
  aes(x = mean_salinity, y = count,
      colour = zone)
) +
  geom_point(alpha = 0.6) +
  facet_wrap(~ species, ncol = 2) +
  labs(
    title = "Relationship Between Salinity and Fish Count",
    x = "Mean Daily Salinity",
    y = "Fish Count",
    colour = "Zone"
  ) +
  theme_minimal()

print(salinity_panel)

# Save the multi-panel graph

ggsave("outputs/workshop2_salinity_panel.png",
       plot = salinity_panel,
       width = 10,
       height = 7,
       dpi = 300)
