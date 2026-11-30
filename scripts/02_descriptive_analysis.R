# Step 2: Descriptive Analysis ================================================

# Purpose:  Describe the panel created in step 1c:
#             1. Number of banking crisis starts per year, split by
#                advanced vs. emerging/developing economies and by region.
#             2. Event-study plots: behaviour of the explanatory variables
#                from 5 years before to 5 years after the start of a crisis
#                (median and interquartile range), for all countries and
#                separately for advanced vs. emerging/developing economies.
#             3. Summary statistics of the explanatory variables (table in
#                LaTeX format).

# Inputs:   data/final/panel.rds (created in step 1c)

# Outputs:  - Figures are saved at output/figures
#           - Tables are printed in the console

# Notes:    - Run from the project root (open the .Rproj file first).
#           - All statistics refer to the full panel (all countries, all years
#             from 1970 to 2025, including crisis years). They are therefore
#             not identical to the estimation samples of step 3, which exclude
#             crisis years and depend on the specification.

# 1 Load Packages =============================================================

library(tidyverse)      # data manipulation and ggplot2
library(modelsummary)   # summary statistics tables (datasummary)
library(patchwork)      # combine several ggplots into one figure

# 2 Load Panel ===============================================================

panel <- read_rds("data/final/panel.rds")

# 3 Set Theme ================================================================

# Common theme for all figures: serif font, black axis text, dashed grid lines.
# Plot titles are removed because the figures are captioned in the thesis.
theme_set(
  theme_minimal() +
    theme(
      text = element_text(family = "serif", size = 12),
      plot.title = element_blank(),
      axis.text = element_text(size = 12, colour = "black"),
      axis.line = element_line(linewidth = 0.5),
      axis.ticks = element_line(linewidth = 0.5),
      panel.grid = element_line(linetype = "dashed")
    )
)

#  Serif font for base R graphics
par(family = "serif")

# 4 Descriptive Analysis =====================================================

## 4.1 Crisis starts over time ===============================================

# Figure 1: Crisis Starting years

# Upper panel: number of crisis starts per year, by advanced vs.
# emerging/developing economies (stacked bars)
p1_1 <- panel |> 
  ggplot(aes(x = year, y = crisis_start, fill = factor(advanced))) +
  geom_col() + 
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.title.x = element_blank()
  ) +
  scale_fill_manual(labels = c("Emerging and Developing Economies", "Advanced Economies"), values = c("#F8766D", "#00BFC4")) +
  labs(y = "Number of Crisis Starts") +
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0))

# Lower panel: number of crisis starts per year, by region (stacked bars)
p1_2 <- panel |> 
  ggplot(aes(x = year, y = crisis_start, fill = factor(region))) +
  geom_col() + 
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.title.x = element_blank()
  ) +
  labs(y = "Number of Crisis Starts") +
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0)) +
  scale_fill_brewer(palette = "Set2")

# Show both figures above each other
p1_1 / p1_2

# Save figure
ggsave("output/figures/crisis_starts.png", width = 11, height = 7)


## 4.2 Event study around crisis starts =======================================

# Crisis start years of all countries (one row per crisis)
crisis_starts <- panel |>
  filter(crisis_start == 1) |>
  select(iso3c, crisis_year = year)

# Event-study panel: every country-year is matched with the crisis start
# year(s) of its country; event_time is the number of years relative to the
# crisis start (0 = first crisis year). Only the window from 5 years before to
# 5 years after the crisis start is kept. Countries with several crises appear
# once per crisis, and country-years can therefore appear more than once
# (with different event times).
panel_event <- panel |>
  inner_join(crisis_starts, by = "iso3c") |>
  mutate(
    event_time = year - crisis_year
  ) |>
  filter(event_time >= -5, event_time <= 5)

# Variables to plot
event_vars <- c(
  "cgdppriv_growth",
  "tlpriv_rgrowth",
  "govcgdp_growth",
  "rgdpgrowth",
  "inflation",
  "ltd",
  "bcagdp",
  "bmgdpgrowth",
  "bm_rgrowth",
  "bmtr",
  "sprr"
)

# Calculate summary statistics for each event time and variable
# (median, 25th and 75th percentile and number of non-missing observations)
event_summary <- panel_event |>
  select(event_time, all_of(event_vars)) |>
  pivot_longer(
    cols = all_of(event_vars),
    names_to = "variable",
    values_to = "value"
  ) |>
  group_by(event_time, variable) |>
  summarise(
    median = median(value, na.rm = TRUE),
    p25    = quantile(value, 0.25, na.rm = TRUE),
    p75    = quantile(value, 0.75, na.rm = TRUE),
    n      = sum(!is.na(value)),
    .groups = "drop"
  )

# Summary statistics for each event time and variable grouped by advanced/developing countries
event_summary_grouped <- panel_event |>
  select(advanced, event_time, all_of(event_vars)) |>
  pivot_longer(
    cols = all_of(event_vars),
    names_to = "variable",
    values_to = "value"
  ) |>
  group_by(advanced, event_time, variable) |>
  summarise(
    median = median(value, na.rm = TRUE),
    p25    = quantile(value, 0.25, na.rm = TRUE),
    p75    = quantile(value, 0.75, na.rm = TRUE),
    n      = sum(!is.na(value)),
    .groups = "drop"
  )

# Readable labels for the panel titles of the figures (variable name = label)
var_labs <- c(
  cgdppriv_growth = "Private credit-to-GDP growth",
  tlpriv_rgrowth   = "Private credit growth (real)",
  govcgdp_growth   = "Gov. credit-to-GDP growth",
  rgdpgrowth       = "Real GDP growth",
  inflation        = "Inflation",
  ltd              = "Loans-to-deposits ratio",
  bcagdp           = "Current account balance / GDP",
  bmgdpgrowth      = "Broad-money-to-GDP growth",
  bm_rgrowth       = "Broad money growth (real)",
  bmtr             = "Broad money / total reserves",
  sprr             = "Stock price returns (real)"
)

# Replace the variable names by the labels. In the grouped data, the dummy
# advanced` is converted into a labelled factor (the order of the levels
# determines the order in the legend).
event_summary <- event_summary |>
  mutate(variable = recode(variable, !!!var_labs))

event_summary_grouped <- event_summary_grouped |> 
  mutate(
    variable = recode(variable, !!!var_labs),
    advanced = factor(
      recode_values(advanced, 0 ~ "Emerging and Developing Economies", 1 ~ "Advanced Economies"),
      levels = c("Emerging and Developing Economies", "Advanced Economies")))

# Figure 2: Behavior of numerical early warning indicators around banking crises
# (line = median, shaded area = interquartile range, dashed vertical line =
# crisis start, dashed horizontal line = zero)
ggplot(event_summary, aes(x = event_time)) +
  # Interquartile range
  geom_ribbon(aes(ymin = p25, ymax = p75), alpha = 0.2) +
  # Median
  geom_line(aes(y = median), linewidth = 0.8) +
  # Crisis onset
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ variable, scales = "free_y", ncol = 3) +
  labs(
    x = "Years relative to crisis onset",
    y = NULL
  ) +
  theme(
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text = element_text(size = 10)
  ) +
  scale_x_continuous(breaks = seq(-5,5,1))

# Save figure
ggsave("output/figures/numindicators.png", width = 11, height = 7)

# Figure 3: Behavior of numerical early warning indicators around banking crises:
# advanced vs. emerging and developing economies
ggplot(event_summary_grouped, aes(x = event_time)) +
  # Interquartile range
  geom_ribbon(aes(ymin = p25, ymax = p75, fill = factor(advanced)), alpha = 0.2) +
  # Median
  geom_line(aes(y = median, colour = factor(advanced)), linewidth = 0.8) +
  # Crisis onset
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_wrap(~ variable, scales = "free_y", ncol = 3) +
  labs(
    x = "Years relative to crisis onset",
    y = NULL
  ) +
  theme(
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    axis.text = element_text(size = 10),
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  scale_x_continuous(breaks = seq(-5,5,1))
  
# Save figure
ggsave("output/figures/numindicatorsgrouped.png", width = 11, height = 7)


## 4.3 Summary statistics =====================================================

# Data frame with the numerical predictors
panel_expl <- panel |> 
  mutate(
    `Real GDP growth (%)` = rgdpgrowth,
    `Inflation (%)` = inflation,
    `Private credit-to-GDP growth (%)` = cgdppriv_growth,
    `Real private credit growth (%)` = tlpriv_rgrowth,
    `Government credit-to-GDP growth (%)` = govcgdp_growth,
    `Current account balance (% of GDP)` = bcagdp,
    `Broad money to total reserves (%)` = bmtr,
    `Real broad money growth (%)` = bm_rgrowth,
    `Broad-money-to-GDP growth (%)` = bmgdpgrowth,
    `Bank loans-to-deposit ratio (%)` = ltd,
    `Real stock price returns (%)` = sprr,
    .keep = "none"
  )

# Summary statistics (number of observations, mean, standard deviation,
# minimum, median, maximum), displayed as a table
panel_expl |> 
  datasummary(formula = All(panel_expl) ~ N + Mean + SD + Min + Median + Max)

# Same table in LaTeX format (printed in the console, to be copied into the
# thesis)
panel_expl |> 
  datasummary(
    formula = All(panel_expl) ~ N + Mean + SD + Min + Median + Max,
    output = "latex")


