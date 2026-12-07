# Workshop 1: Foundations of Data Science
# Author: Amal Shahanas

# Clear the environment
rm(list = ls())

# Load required packages
library(tidyverse)
library(readxl)
library(here)
library(palmerpenguins)
# Load the penguin dataset
data(penguins)

# View the dataset
View(penguins)

# Display the first six rows
head(penguins)

# Summarise the dataset
summary(penguins)
head(penguins)
summary(penguins)
# Number of penguins by species

ggplot(penguins, aes(x = species, fill = species)) +
  geom_bar() +
  labs(title = "Number of Penguins by Species",
       x = "Species",
       y = "Number of Penguins") +
  theme_minimal()
ggsave("outputs/penguin_species.png",
       width = 7,
       height = 5,
       dpi = 300)
# Summary of penguin body mass

biological_signal <- penguins %>%
  group_by(species, sex) %>%
  summarise(
    sample_size = n(),
    mean_mass_g = mean(body_mass_g, na.rm = TRUE),
    sd_mass_g = sd(body_mass_g, na.rm = TRUE)
  )

print(biological_signal)
# Save the summary table

write_csv(biological_signal,
          "outputs/penguin_species_mass_summary.csv")

saveRDS(biological_signal,
        "outputs/penguin_species_mass_summary.rds")
# Data wrangling

# Select relevant columns
clean_scientific_fields <- select(penguins, -year)

# Filter Adelie penguins
adelie_cohort <- filter(penguins, species == "Adelie")

# Filter penguins heavier than 4500 g
heavy_penguins <- filter(penguins, body_mass_g > 4500)

# Arrange penguins from lightest to heaviest
lightest_first <- arrange(penguins, body_mass_g)

# View filtered data
View(heavy_penguins)
# Calculate new morphological variables

penguin_ratios <- penguins |>
  mutate(
    body_mass_kg = body_mass_g / 1000,
    bill_ratio = bill_length_mm / bill_depth_mm
  )

glimpse(penguin_ratios)
# Compare body mass by species and island

ggplot(penguins, aes(x = species,
                     y = body_mass_g,
                     fill = island)) +
  geom_boxplot(na.rm = TRUE) +
  labs(title = "Penguin Body Mass by Species and Island",
       x = "Penguin Species",
       y = "Body Mass (g)",
       fill = "Island") +
  theme_minimal()
# Save the body mass comparison graph

ggsave("outputs/penguin_body_mass.png",
       width = 9,
       height = 6,
       dpi = 300)
file.exists("outputs/penguin_body_mass.png")
