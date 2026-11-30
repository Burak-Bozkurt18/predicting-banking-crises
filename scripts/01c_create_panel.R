# Step 1c: Create final panel ===============================================

# Purpose:  Build the country-year panel (1970-2025) that is used for the
#           descriptive analysis (step 2) and the estimation and prediction
#           (step 3). The panel contains:
#             - the crisis indicators: crisis (crisis ongoing) and
#               crisis_start (first year of a crisis),
#             - the pre-crisis dummies precrisis1 to precrisis4: they equal 1
#               if a crisis starts within the next 1, 2, 3 or 4 years,
#             - the World Bank region and a dummy for advanced economies,
#             - all indicators constructed in step 1b.

# Inputs:   - All files in data/interim/indicators (created in step 1b)
#           - crises_merged.rds, crisis_start.rds, crisis_years.rds in
#             data/interim/cleaned_datasets (created in step 1a)

# Outputs:  data/final/panel.rds

# Notes:    - Run from the project root (open the .Rproj file first).
#           - The folder data/final must exist before the script is run.
#           - Not all variables in the panel are used in the later analysis;
#             they are kept for completeness.

# 1 Load Packages ==========================================================
library(tidyverse)
library(countrycode)

# 2 Load indicators ========================================================

# Read all indicator files into one named list. The names are the file names
# without extension (e.g. indicators$rgdp_final, indicators$infl_final).
ind.files <- list.files("data/interim/indicators", pattern = "\\.rds$", full.names = TRUE)

indicators <- ind.files |>
  set_names(tools::file_path_sans_ext(basename(ind.files))) |>
  map(read_rds)

# Crisis data from step 1a
crisis_start <- read_rds("data/interim/cleaned_datasets/crisis_start.rds")
crisis_years <- read_rds("data/interim/cleaned_datasets/crisis_years.rds")
crises_merged <- read_rds("data/interim/cleaned_datasets/crises_merged.rds")

# 3 Create country-year panel ==============================================

# Country-Year Panel
# One row for every country in the crisis data and every year from 1970 to 2025
panel <- expand_grid(
  country = unique(crises_merged$country),
  year = 1970:2025
)

# Add country codes
panel <- panel |> 
  mutate(iso3c = countrycode(country, origin = "country.name", destination = "iso3c"))

# Add the crisis indicator: crisis = 1 in every year in which a crisis is
# ongoing, 0 otherwise
panel <- panel |> 
  left_join(crisis_years, by = c("country", "year")) |> 
  mutate(crisis = replace_na(crisis, 0))

# Add the crisis start indicator: crisis_start = 1 in the first year of a
# crisis, 0 otherwise
panel <- panel |> 
  left_join(crisis_start, by = c("country", "year")) |> 
  mutate(crisis_start = replace_na(crisis_start, 0))

# Pre-crisis indicator
# precrisisK = 1 if a crisis starts in at least one of the next K years
# (t+1, ..., t+K), 0 otherwise. For the last K years of the sample, the
# future is not fully observed; the indicator is set to NA there.
panel <- panel |>
  group_by(country) |>
  arrange(year) |>
  mutate(
    precrisis1 = if_else(
      year + 1 <= 2025,
      as.integer(lead(crisis_start, 1)),
      NA_integer_
    ),
    
    precrisis2 = if_else(
      year + 2 <= 2025,
      as.integer(
        lead(crisis_start, 1) +
          lead(crisis_start, 2) > 0
      ),
      NA_integer_
    ),
    
    precrisis3 = if_else(
      year + 3 <= 2025,
      as.integer(
        lead(crisis_start, 1) +
          lead(crisis_start, 2) +
          lead(crisis_start, 3) > 0
      ),
      NA_integer_
    ),
    
    precrisis4 = if_else(
      year + 4 <= 2025,
      as.integer(
        lead(crisis_start, 1) +
          lead(crisis_start, 2) +
          lead(crisis_start, 3) +
          lead(crisis_start, 4) > 0
      ),
      NA_integer_
    )
  ) |>
  ungroup() |>
  arrange(country)

# Add World Bank Region
# (taken from the data set `codelist` of the package countrycode)
panel <- panel |> 
  left_join(codelist |> select(iso3c, region), by = c("iso3c"))

# Categorize countries in Advanced Economies and Emerging/Developing Economies
# (time-invariant classification: advanced = 1, all other countries = 0)
advanced <- c(
  "AUS", "AUT", "BEL", "CAN", "CHE", "CYP", "CZE",
  "DEU", "DNK", "ESP", "EST", "FIN", "FRA", "GBR",
  "GRC", "HRV", "IRL", "ISL", "ISR", "ITA", "JPN",
  "KOR", "LTU", "LUX", "LVA", "MLT", "NLD", "NOR",
  "NZL", "PRT", "SGP", "SVK", "SVN", "SWE", "USA"
)

panel <- panel |>
  mutate(advanced = if_else(iso3c %in% advanced, 1, 0))


# 4 Add all indicators to the panel ==========================================
# Every indicator is merged to the panel by country code and year.

# Real GDP growth
panel <- left_join(panel, indicators$rgdp_final |> select(iso3c, year, rgdpgrowth), by = c("iso3c", "year"))

# Inflation
panel <- left_join(panel, indicators$infl_final |> select(iso3c, year, inflation), by = c("iso3c", "year"))

# Total Private Credit-to-GDP ratio
panel <- left_join(panel, indicators$cgdppriv_final |> select(iso3c, year, cgdppriv, cgdppriv_growth), by = c("iso3c", "year"))

# Corporate and household Credit-to-GDP ratio
panel <- left_join(panel, indicators$cgdpprivsplit, by = c("iso3c", "year"))

# Real credit growth
panel <- left_join(panel, indicators$tlpriv_final |>  select(year, iso3c, tlpriv_rgrowth), by = c("iso3c", "year"))
panel <- left_join(panel, indicators$tlcorp_final |>  select(year, iso3c, tlcorp_rgrowth), by = c("iso3c", "year"))
panel <- left_join(panel, indicators$tlh_final |>  select(year, iso3c, tlh_rgrowth), by = c("iso3c", "year"))

# Government Credit-to-GDP ratio
panel <- left_join(panel, indicators$govcgdp_final |> select(iso3c, year, govcgdp, govcgdp_growth), by = c("iso3c", "year"))

# Current Account Balance to GDP ratio
panel <- left_join(panel, indicators$bca_final |> select(iso3c, year, bcagdp), by = c("iso3c", "year"))

# Real property price growth
panel <- left_join(panel, indicators$pp_final |> select(iso3c, year, ppgrowth), by = c("iso3c", "year"))

# Net foreign assets to GDP
panel <- left_join(panel, indicators$nfa_final |> select(year, iso3c, nfagdp), by = c("iso3c", "year"))

# Yield Curve
panel <- left_join(panel, indicators$ycurve_final |> select(iso3c, year, ycurve), by = c("iso3c", "year"))

# Broad money to total reserves, real broad money growth and broad money to GDP
panel <- left_join(panel, indicators$bm_final |> select(year, iso3c, bm_rgrowth), by = c("iso3c", "year"))
panel <- left_join(panel, indicators$bmgdp_final |> select(year, iso3c, bmgdp, bmgdpgrowth), by = c("iso3c", "year"))
panel <- left_join(panel, indicators$bmtr_final |> select(year, iso3c, bmtr), by = c("iso3c", "year"))

# Loans-to-Deposit ratio
panel <- left_join(panel, indicators$ltd_final |> select(iso3c, year, ltd, ltd_growth), by = c("iso3c", "year"))

# Real Stock Price returns
panel <- left_join(panel, indicators$sp_final |> select(iso3c, year, sprr), by = c("iso3c", "year"))

# 5 Save Panel =================================================================
write_rds(panel, "data/final/panel.rds")

message("Step 1c: Panel saved to data/interim/final")


# Appendix =====================================================================

# The following code is commented out and NOT part of the replication. It was
# used during data preparation to find outliers and structural breaks: for
# every numeric variable it lists the 20 largest year-to-year changes within
# a country. The manual corrections in step 1a and 1b are based on this
# inspection and on the descriptive analysis (step 2).


# # Identify outliers and structural breaks
# 
# find_large_changes <- function(data) {
# 
#   vars <- data |>
#     select(where(is.numeric), -year) |>
#     names()
# 
#   map_dfr(vars, function(var) {
# 
#     data |>
#       arrange(iso3c, year) |>
#       group_by(iso3c) |>
#       mutate(
#         change = abs(.data[[var]] - lag(.data[[var]]))
#       ) |>
#       ungroup() |>
#       slice_max(change, n = 20, with_ties = FALSE) |>
#       transmute(
#         variable = var,
#         iso3c,
#         year,
#         value = .data[[var]],
#         change
#       )
#   })
# }
# large_changes <- find_large_changes(panel)
# 
# large_changes |>
#   filter(!(variable %in% c("crisis", "crisis_start", "precrisis1", "precrisis2", 
#                            "precrisis3", "precrisis4", "advanced", "inflation"))) |>
#   View()
# 
# panel |> filter(iso3c %in% c("STP", "ZMB", "LBN", "LBR")) |> ggplot(aes(x = year, y = govcgdp, col = iso3c)) + geom_line( linewidth = 1)
# 
