library(tidyverse)
library(scales)  # for comma formatting

# -----------------------------
# Parameters
# -----------------------------
employment_csv <- "/home/shares/aquaculture/blue-transitions/processed_qcew/fishing_aquaculture_employment.csv"
production_csv <- "/home/shares/aquaculture/blue-transitions/processed_production/us_production.csv"
output_fig     <- "/home/shares/aquaculture/blue-transitions/processed_production/employment_production_plot.png"

# -----------------------------
# Load data
# -----------------------------
employment <- read_csv(employment_csv, show_col_types = FALSE) %>%
  mutate(type = case_when(
    naics == "1125" ~ "Culture/Aquaculture",
    naics == "1141" ~ "Capture/Fishing",
    TRUE ~ NA_character_
  )) %>%
  mutate(dataset = "Employment")

production <- read_csv(production_csv, show_col_types = FALSE) %>%
  mutate(type_clean = str_to_title(str_trim(type))) %>%
  mutate(type = case_when(
    type_clean %in% c("Aquaculture", "Farming", "Culture") ~ "Culture/Aquaculture",
    type_clean %in% c("Fishing", "Capture") ~ "Capture/Fishing",
    TRUE ~ NA_character_
  )) %>%
  mutate(dataset = "Production")

# -----------------------------
# Scale production to match employment visually
# -----------------------------
scale_factor <- max(employment$employment, na.rm = TRUE) / max(production$volume, na.rm = TRUE)
production <- production %>%
  mutate(volume_scaled = volume * scale_factor)

# -----------------------------
# Combine for plotting with unique colors
# -----------------------------
employment_plot <- employment %>%
  transmute(year, value = employment, type, dataset) %>%
  mutate(plot_type = paste(type, dataset, sep = "_"))

production_plot <- production %>%
  transmute(year, value = volume_scaled, type, dataset) %>%
  mutate(plot_type = paste(type, dataset, sep = "_"))

plot_data <- bind_rows(employment_plot, production_plot)

# -----------------------------
# Colors
# -----------------------------
colors <- c(
  "Capture/Fishing_Employment" = "#3062A9",
  "Capture/Fishing_Production" = "#BED3EB",
  "Culture/Aquaculture_Employment" = "#B89433",
  "Culture/Aquaculture_Production" = "#F9DA78"
)

# -----------------------------
# Plot with fixed x-axis
# -----------------------------

# Scale production to millions of tonnes first
production <- production %>%
  mutate(volume_millions = volume / 1e6)

# Then scale for dual axis
scale_factor <- max(employment$employment, na.rm = TRUE) / max(production$volume_millions, na.rm = TRUE)
production <- production %>%
  mutate(volume_scaled = volume_millions * scale_factor)

p <- ggplot(plot_data, aes(x = year, y = value, color = plot_type, group = plot_type)) +
  geom_line(size = 1.2) +
  #geom_point(aes(shape = dataset), size = 2) +
  scale_color_manual(values = colors) +
  scale_x_continuous(limits = c(1990, 2024), breaks = seq(1990, 2024, by = 5)) +
  scale_y_continuous(
    name = "Employment (number of employees)",
    labels = comma,
    sec.axis = sec_axis(~ . / scale_factor, 
                        name = "Production (millions of tonnes)", 
                        labels = comma)
  ) +
  labs(
    x = "Year",
    color = "",
    shape = "Dataset"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "bottom"
  )


# -----------------------------
# Display and save
# -----------------------------
print(p)
ggsave(output_fig, p, width = 12, height = 6, dpi = 300)
message("Saved plot to: ", output_fig)
