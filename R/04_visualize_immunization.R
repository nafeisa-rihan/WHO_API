library(tidyverse)

# 1. Load the clean dataset created in Part 2
immunization <- readRDS("data/emr_immunization_clean.rds") |>
  mutate(
    # Shorten long official WHO country names so chart labels stay crisp
    country_short = case_when(
      str_detect(country, "Iran") ~ "Iran",
      str_detect(country, "Syrian") ~ "Syria",
      str_detect(country, "Palestinian") ~ "Palestine",
      TRUE ~ country
    )
  )

# 2. Calculate subregional mean trajectories (GCC vs. Other EMR)
subregion_trends <- immunization |>
  group_by(subregion, vaccine, year) |>
  summarise(mean_cov = mean(coverage, na.rm = TRUE), .groups = "drop")

# 3. FIGURE 1: 2015–2025 Subregional Trajectories vs. 90% WHO Target
fig1 <- ggplot() +
  # Faint individual country lines in the background
  geom_line(
    data = immunization,
    aes(x = year, y = coverage, group = iso3, color = subregion),
    alpha = 0.25,
    linewidth = 0.6
  ) +
  # Bold subregional mean lines in the foreground
  geom_line(
    data = subregion_trends,
    aes(x = year, y = mean_cov, color = subregion),
    linewidth = 1.4
  ) +
  geom_point(
    data = subregion_trends,
    aes(x = year, y = mean_cov, color = subregion),
    size = 2.2
  ) +
  # Reference markers: 2020 pandemic onset & 90% IA2030 target
  geom_vline(xintercept = 2020, linetype = "dotted", color = "grey30", linewidth = 0.8) +
  geom_hline(yintercept = 90, linetype = "dashed", color = "#B22222", linewidth = 0.8) +
  facet_wrap(~ vaccine) +
  scale_color_manual(values = c("GCC States" = "#0072B2", "Other EMR Countries" = "#D55E00")) +
  scale_x_continuous(breaks = seq(2015, 2025, by = 2)) +
  scale_y_continuous(limits = c(30, 100), breaks = seq(30, 100, by = 10)) +
  labs(
    title = "Routine Immunization Trajectories in the Eastern Mediterranean Region (2015–2025)",
    subtitle = "Bold lines show subregional averages; faint lines show individual countries (dashed red = 90% IA2030 target)",
    x = "Year",
    y = "Immunization Coverage (%)",
    color = "Subregion",
    caption = "Source: WHO Global Health Observatory (GHO) API | Analysis: Nafeisa Rihan"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 13),
    strip.text = element_text(face = "bold", size = 11),
    panel.grid.minor = element_blank()
  )

print(fig1)

ggsave(
  filename = "outputs/fig1_emr_trends_2015_2025.png",
  plot = fig1,
  width = 11,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 4. Prepare wide dataset for the 2019 vs. 2025 Dumbbell Chart
dumbbell_df <- immunization |>
  filter(year %in% c(2019, 2025)) |>
  select(country_short, subregion, vaccine, year, coverage) |>
  pivot_wider(names_from = year, values_from = coverage, names_prefix = "y_") |>
  drop_na(y_2019, y_2025)

# 5. FIGURE 2: Country-Level Recovery Dumbbell Plot (2019 vs. 2025)
fig2 <- ggplot(dumbbell_df, aes(y = reorder(country_short, y_2025))) +
  # Horizontal line connecting 2019 and 2025 for each country
  geom_segment(
    aes(x = y_2019, xend = y_2025, yend = country_short),
    color = "grey65",
    linewidth = 1.1
  ) +
  # Points for 2019 (baseline) and 2025 (latest)
  geom_point(aes(x = y_2019, color = "2019 (Pre-Pandemic)"), size = 3) +
  geom_point(aes(x = y_2025, color = "2025 (Latest)"), size = 3) +
  geom_vline(xintercept = 90, linetype = "dashed", color = "#B22222", linewidth = 0.8) +
  facet_wrap(~ vaccine) +
  scale_color_manual(
    values = c("2019 (Pre-Pandemic)" = "#7F8C8D", "2025 (Latest)" = "#0072B2")
  ) +
  scale_x_continuous(limits = c(30, 100), breaks = seq(30, 100, by = 10)) +
  labs(
    title = "Post-Pandemic Immunization Recovery by Country (2019 vs. 2025)",
    subtitle = "Countries ordered by 2025 coverage; dashed red line marks the 90% WHO IA2030 target",
    x = "Immunization Coverage (%)",
    y = NULL,
    color = "Reporting Year",
    caption = "Source: WHO Global Health Observatory (GHO) API | Analysis: Nafeisa Rihan"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 13),
    strip.text = element_text(face = "bold", size = 11),
    panel.grid.minor = element_blank()
  )

print(fig2)

ggsave(
  filename = "outputs/fig2_recovery_dumbbell_2019_2025.png",
  plot = fig2,
  width = 11,
  height = 7.5,
  dpi = 300,
  bg = "white"
)