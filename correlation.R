library(tidyverse)
library(ggplot2)

# Load cleaned dataset
sleep_data_cleaned <- read_csv(
  "cleaned_sleep_data.csv",
  show_col_types = FALSE
)
sleep_data_cleaned <- sleep_data_cleaned %>%
  mutate(
    blue_light_filter_numeric = as.integer(blue_light_filter_on)
  )
unique(sleep_data_cleaned$blue_light_filter_on)

str(sleep_data_cleaned$blue_light_filter_on)

table(sleep_data_cleaned$blue_light_filter_on, useNA = "always")
# Independent variables
variables <- c(
  "ambient_noise_db",
  "caffeine_intake_mg",
  "physical_activity_min",
  "screen_time_before_bed_min",
  "blue_light_filter_numeric"
)

# Calculate correlations for both outcomes
correlation_data <- sleep_data_cleaned %>%
  summarise(
    across(
      all_of(variables),
      list(
        fatigue = ~ cor(
          .x, next_day_fatigue_score,
          use = "complete.obs"
        ),
        efficiency = ~ cor(
          .x, sleep_efficiency_pct,
          use = "complete.obs"
        )
      ),
      .names = "{.col}__{.fn}"
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("variable", "outcome"),
    names_sep = "__",
    values_to = "correlation"
  ) %>%
  mutate(
    variable = recode(
      variable,
      ambient_noise_db = "Ambient Noise",
      caffeine_intake_mg = "Caffeine Intake",
      physical_activity_min = "Physical Activity",
      screen_time_before_bed_min = "Screen Time",
      blue_light_filter_numeric = "Blue Light Filter"
    ),
    outcome = recode(
      outcome,
      fatigue = "Next-Day Fatigue",
      efficiency = "Sleep Efficiency"
    )
  )

# Set display order
correlation_data$variable <- factor(
  correlation_data$variable,
  levels = rev(c(
    "Ambient Noise",
    "Caffeine Intake",
    "Physical Activity",
    "Screen Time",
    "Blue Light Filter"
  ))
)
# Create heatmap
heatmap_graph <- ggplot(
  correlation_data,
  aes(x = outcome, y = variable, fill = correlation)
) +
  geom_tile(
    color = "black",
    linewidth = 0.6,
    width = 0.95,
    height = 0.95
  ) +
  geom_text(
    aes(label = round(correlation, 3)),
    size = 4.5,
    fontface = "bold"
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "salmon",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Pearson r"
  ) +
  labs(
    title = "Correlations with Sleep Outcomes",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      size = 15,
      face = "bold",
      hjust = 0.5
    ),
    plot.title.position="plot",
    panel.grid = element_blank(),
    axis.text = element_text(size = 11)
  )

ggsave(
  "sleep_correlation_heatmap.png",
  plot = heatmap_graph,
  width = 8,
  height = 4,
  dpi = 300
)
# Display
print(heatmap_graph)

# Save for report
ggsave(
  "sleep_correlation_heatmap.png",
  plot = heatmap_graph,
  width = 8,
  height = 4,
  dpi = 300
)
