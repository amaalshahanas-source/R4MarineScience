# Workshop 3: Extracting Ecological Signals
# Author: Amal Shahanas

# AI Assistance Declaration
# ChatGPT is being used to assist with R programming,
# data visualisation and troubleshooting.

# Load required packages
library(tidyverse)
# Import coral cover data
coral_data <- read_csv("data/workshop3/AIMS_LTMP-GBR-manta-tow/AIMS_LTMP-GBR-manta-tow.csv")

# Inspect the dataset
glimpse(coral_data)
# Classify reef sectors into regions
coral_clean <- coral_data %>%
  filter(GROUP == "HC") %>%
  mutate(
    Region = case_when(
      A_SECTOR %in% c("CG", "PC", "CL") ~ "Northern",
      A_SECTOR %in% c("CA", "IN", "TO", "CU", "WH") ~ "Central",
      A_SECTOR %in% c("PO", "SW", "CB") ~ "Southern",
      TRUE ~ NA_character_
    ),
    Coral_Cover = MEAN * 100
  )

# Check regional classification
table(coral_clean$Region, useNA = "ifany")

# Calculate annual regional coral cover
coral_summary <- coral_clean %>%
  filter(!is.na(Region), !is.na(Coral_Cover),
         REPORT_YEAR <= 2025) %>%
  group_by(Region, REPORT_YEAR) %>%
  summarise(
    Mean_Cover = mean(Coral_Cover),
    .groups = "drop"
  )

# Inspect the summary
print(coral_summary)

# Create improved coral cover graph
coral_plot <- ggplot(
  coral_summary,
  aes(x = REPORT_YEAR, y = Mean_Cover,
      colour = Region)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  labs(
    title = "Long-term trends in Great Barrier Reef coral cover",
    subtitle = "Comparison of Northern, Central and Southern regions",
    x = "Year",
    y = "Mean hard coral cover (%)",
    colour = "Region",
    caption = "Source: AIMS Long-Term Monitoring Program"
  ) +
  scale_colour_manual(
    values = c(
      "Northern" = "#0072B2",
      "Central" = "#009E73",
      "Southern" = "#D55E00"
    )
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

print(coral_plot)

# Save the improved graph
dir.create("outputs", showWarnings = FALSE)

ggsave(
  filename = "outputs/workshop3_coral_plot.png",
  plot = coral_plot,
  width = 10,
  height = 6,
  dpi = 300
)