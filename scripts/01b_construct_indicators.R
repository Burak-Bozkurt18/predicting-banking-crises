# Step 1b: Construct indicators ==============================================

# Purpose:  Construct one time series per indicator and country (1970-2025)
#           from the cleaned data sets of step 1a.
#
#           For most indicators several sources with different country and
#           time coverage are available. The sources are combined ("spliced")
#           by the function combine_sources() (see section 2):
#             1. The source with the most observations in a country is the
#                primary source of that country.
#             2. Every other source is compared with the primary source. It is
#                "compatible" if both overlap in at least 8 years and
#                correlate with at least 0.8 over the overlap.
#             3. Compatible sources are used to fill the gaps of the primary
#                source. For level variables (adjust_levels = TRUE) they are
#                first rescaled to the level of the primary source (median
#                ratio over the overlap). Growth rates and ratios
#                (adjust_levels = FALSE) are used without rescaling.
#             4. If several secondary sources are available, the order in which
#                they are listed in `sources` determines their priority.
#
#           Afterwards, growth rates (log differences), real growth rates
#           (deflated with inflation) and ratios (e.g. to GDP) are computed.
#           A few implausible values are corrected manually (marked with
#           "Manual corrections" below).

# Inputs:   All files in data/interim/cleaned_datasets (created in step 1a)
# Outputs:  One .rds file per indicator in data/interim/indicators
#           (all objects ending in "_final" plus cgdpprivsplit)
#
# Notes:    - Run from the project root (open the .Rproj file first).
#           - The folder data/interim/indicators must exist before the script
#             is run.
#           - Many joins rely on the automatic suffixes of full_join() for
#             columns with identical names. The comments mark the resulting
#             column names (e.g. ngdp_nea, ngdp_weo).

# 1 Load Packages ==========================================================
library(tidyverse)
library(countrycode)

# 2 Define Functions =======================================================

# Function 1: check_compatibility()
# For every country and every pair of sources, this function checks whether
# the two sources can be combined. It returns one row per country and pair.
#   data:        data frame with columns iso3c, year and one column per source
#   sources:     names of the source columns
#   min_overlap: minimum number of years in which both sources are available
#   min_cor:     minimum correlation of both sources over the overlap
# Returned columns:
#   n:                 number of overlapping years
#   correlation:       correlation of both sources over the overlap
#   adjustment_factor: median of source1 / source2 over the overlap
#                      (used to rescale level variables)
#   compatible:        TRUE if overlap and correlation are large enough
check_compatibility <- function(data, sources, min_overlap = 8, min_cor = 0.8) {
  
  # Create all possible pairs from the list of sources
  pairs <- combn(sources, 2, simplify = FALSE)
  
  # For every country...
  map(unique(data$iso3c), function(country) {
    
    # For every source in a pair...
    map(pairs, function(pair) {
      
      # Create a temporary dataframe which only contains observations from the
      # sources of the considered pair
      xy <- data |>
        filter(iso3c == country) |>
        select(year, x = all_of(pair[1]), y = all_of(pair[2])) |>
        drop_na()
      
      # If the overlap of the two sources is not big enough,
      # then there is no compatibility
      if (nrow(xy) < min_overlap) {
        return(tibble(
          iso3c = country,
          source1 = pair[1],
          source2 = pair[2],
          n = nrow(xy),
          correlation = NA_real_,
          adjustment_factor = NA_real_,
          compatible = FALSE
        ))
      }
      
      # Compute correlation between the two sources
      correlation <- cor(xy$x, xy$y)
      
      # Compute the adjustment factor
      adjustment_factor <- median(xy$x / xy$y, na.rm = T)
      
      tibble(
        iso3c = country,
        source1 = pair[1],
        source2 = pair[2],
        n = nrow(xy),
        correlation = correlation,
        adjustment_factor = adjustment_factor,
        compatible = correlation >= min_cor
      )
    }) |> 
      list_rbind()
  }) |> 
    list_rbind()
}

# Function 2: choose_longest_source()
# Determines for every country the source with the most non-missing
# observations between 1970 and 2025 (the "primary source").
# Returns: data frame with columns iso3c and primary_source

choose_longest_source <- function(data, sources) {
  
  data |>
    filter(year >= 1970, year <= 2025) |>
    group_by(iso3c) |>
    # Calculate the number of non-missing observations across all sources
    summarise(
      across(all_of(sources), ~ sum(!is.na(.))),
      .groups = "drop"
    ) |>
    # Check for every row (that is for every country) which source has the
    # most observations
    rowwise() |>
    mutate(primary_source = sources[which.max(c_across(all_of(sources)))]) |>
    ungroup() |>
    select(iso3c, primary_source)
}

# Function 3: apply_adjustments()
# Creates for every source a new column "<source>_adj" that contains the
# source adjusted to the primary source:
#   adjust = TRUE:  values are multiplied with the adjustment factor
#                   (rescaling to the level of the primary source)
#   adjust = FALSE: values are kept unchanged
# In both cases, the value is NA for countries where the source is not
# compatible with the primary source (and for the primary source itself,
# which is used directly later).
#   adjustment_factors: data frame with columns iso3c, secondary_source and
#                       adjustment_factor (only compatible sources)

apply_adjustments <- function(data, adjustment_factors, sources, adjust = TRUE) {
  
  result <- data
  
  for (source in sources) {
    
    # Adjustment factors of this source (as secondary source) by country
    factors <- adjustment_factors |>
      filter(secondary_source == source) |>
      select(iso3c, adjustment_factor) |>
      mutate(compatible_flag = TRUE)
    
    result <- result |>
      left_join(factors, by = "iso3c") |>
      mutate(
        "{source}_adj" := if (adjust) {
          .data[[source]] * adjustment_factor
        } else {
          if_else(!is.na(compatible_flag), .data[[source]], NA_real_)
        }
      ) |>
      select(-adjustment_factor, -compatible_flag)
  }
  
  result
}

# Function 4: combine_sources()
# Main function: combines several sources of one indicator into a single
# series (see the description at the top of this script).
#   data:          data frame with columns iso3c, year and one column per source
#   sources:       names of the source columns; the order determines the
#                  priority of the secondary sources
#   var_name:      name of the new combined column
#   adjust_levels: TRUE for level variables (rescale secondary sources),
#                  FALSE for growth rates and ratios
#   min_overlap, min_cor: compatibility criteria (see check_compatibility)
# Returns: the input data with additional columns primary_source,
#          <source>_adj for every source and the combined series var_name

combine_sources <- function(data, sources, var_name,
                            adjust_levels = TRUE,
                            min_overlap = 8, min_cor = 0.8) {
  
  # Step 1: primary source per country and compatibility of all pairs
  primary <- choose_longest_source(data, sources)
  compatibility <- check_compatibility(data, sources, min_overlap, min_cor)
  
  # Step 2: keep only the pairs that contain the primary source of the
  # country and express the adjustment factor such that it rescales the
  # secondary source to the primary source
  primary_compatibility <- primary |>
    left_join(compatibility, by = "iso3c") |>
    filter(source1 == primary_source | source2 == primary_source) |>
    mutate(secondary_source = if_else(source1 == primary_source, source2, source1)) |>
    mutate(
      adjustment_factor = case_when(
        source1 == primary_source ~ adjustment_factor,
        source2 == primary_source ~ 1 / adjustment_factor
      )
    )
  
  # Step 3: only compatible secondary sources are used
  adjustment_factors <- primary_compatibility |>
    filter(compatible) |>
    select(iso3c, primary_source, secondary_source, adjustment_factor)
  
  # Step 4: create the adjusted version of every source
  adjusted <- apply_adjustments(data, adjustment_factors, sources, adjust = adjust_levels)
  
  adj_cols <- paste0(sources, "_adj")
  
  # Step 5: final series = primary source; gaps are filled by the first
  # available adjusted secondary source (in the order of `sources`)
  adjusted |>
    left_join(primary, by = "iso3c") |>
    mutate(
      # value of the primary source of the respective country
      value_primary = as.matrix(pick(all_of(sources)))[
        cbind(row_number(), match(primary_source, sources))
      ],
      # first non-missing adjusted secondary value
      value_secondary = do.call(coalesce, as.list(pick(all_of(adj_cols)))),
      "{var_name}" := coalesce(value_primary, value_secondary)
    ) |>
    select(-value_primary, -value_secondary)
}

# 3 Load Datasets ==========================================================

# Read all cleaned data sets into one named list. The names are the file names
# without extension (e.g. clean_data$nea_clean, clean_data$weo_clean).
files <- list.files("data/interim/cleaned_datasets", pattern = "\\.rds$", full.names = TRUE)

clean_data <- files |>
  set_names(tools::file_path_sans_ext(basename(files))) |>
  map(read_rds)

# 4 Create indicators ==================================================

## 4.1 GDP =============================================================

### 4.1.1 Nominal ======================================================
# Sources: National Economic Accounts (NEA), World Economic Outlook (WEO),
# World Development Indicators (WDI). Nominal GDP is needed to convert
# ratios to levels and vice versa in later sections.

ngdp_nea <- clean_data$nea_clean |> select(iso3c, year, ngdp)
ngdp_weo <- clean_data$weo_clean |> select(iso3c, year, ngdp)
ngdp_wdi <- clean_data$wdi2_clean |> select(iso3c, year, ngdp)

# Combine datasets
# (the suffixes create the columns ngdp_nea and ngdp_weo; the WDI column
#  keeps the name ngdp and is renamed to ngdp_wdi afterwards)
ngdp_comb <- ngdp_nea |> 
  full_join(ngdp_weo, by = c("iso3c", "year"), suffix = c("_nea", "_weo")) |> 
  full_join(ngdp_wdi, by = c("iso3c", "year")) |> 
  rename("ngdp_wdi" = ngdp)


ngdp_final <- combine_sources(
  data = ngdp_comb,
  sources = c("ngdp_nea", "ngdp_weo", "ngdp_wdi"),
  var_name = "ngdp",
  adjust_levels = TRUE
)

### 4.1.2 Real Growth ==================================================
# Sources: NEA, Public Finances in Modern History (PFMH), Africa Regional
# Economic Outlook (AFRREO), WDI. Growth rates are not rescaled.

rgdp_nea <- clean_data$nea_clean |> select(iso3c, year, rgdpgrowth)
rgdp_pfmh <- clean_data$pfmh_clean |> select(iso3c, year, rgdpgrowth)
rgdp_afrreo <- clean_data$afrreo_clean |> select(iso3c, year, rgdpgrowth)
rgdp_wdi <- clean_data$wdi2_clean |> select(iso3c, year, rgdpgrowth)

# Combine datasets
#  (resulting columns: rgdpgrowth_nea, rgdpgrowth_pfmh, rgdpgrowth_afrreo,
#  rgdpgrowth_wdi)

rgdp_comb <- rgdp_nea |>
  full_join(rgdp_pfmh, by = c("iso3c", "year"), suffix = c("_nea", "_pfmh")) |>
  full_join(rgdp_afrreo, by = c("iso3c", "year")) |>
  full_join(rgdp_wdi, by = c("iso3c", "year"), suffix = c("_afrreo", "_wdi"))

rgdp_final <- combine_sources(
  data = rgdp_comb,
  sources = c("rgdpgrowth_nea", "rgdpgrowth_pfmh", "rgdpgrowth_afrreo", "rgdpgrowth_wdi"),
  var_name = "rgdpgrowth",
  adjust_levels = FALSE
)

# Manual corrections
rgdp_final <- rgdp_final |> 
  # Replace implausible observation for Belarus in 2018 and 2022 by the more plausible values from WDI
  mutate(rgdpgrowth = if_else(iso3c %in% "BLR" & (year == 2018 | year == 2022), rgdpgrowth_wdi, rgdpgrowth))


## 4.2 Inflation Data =================================================
# Sources: BIS, WEO, WDI. Inflation is also used below to compute real
# growth rates of credit, broad money and stock prices.

inflation_wdi <- clean_data$wdi2_clean |> select(year, iso3c, inflation)
inflation_weo <- clean_data$weo_clean |> select(year, iso3c, inflation)

# Combine BIS and WEO
# (resulting columns: inflation_bis, inflation_weo, inflation_wdi)

infl_comb <- clean_data$bis_cpi_clean |> 
  full_join(inflation_weo, by = c("iso3c", "year"), suffix = c("_bis", "_weo")) |> 
  full_join(inflation_wdi, by = c("iso3c", "year")) |> 
  rename("inflation_wdi" = inflation)

infl_final <- combine_sources(
  data = infl_comb,
  sources = c("inflation_bis", "inflation_weo", "inflation_wdi"),
  var_name = "inflation",
  adjust_levels = FALSE
)

## 4.3 Debt Variables ===============================================

### 4.3.1 Private Debt ===============================================

# Total Credit to GDP ratio
# Sources: BIS, Global Debt Database (GDD), AFRREO, WDI

cgdppriv_gdd <- clean_data$gdd_clean |> select(iso3c, year, cgdppriv)
cgdppriv_afrreo <- clean_data$afrreo_clean |> select(iso3c, year, cgdppriv)
cgdppriv_wdi <- clean_data$wdi2_clean |> select(iso3c, year, cgdppriv)
# Bank credit as complementary data
bcgdppriv <- clean_data$wdi2_clean |> select(iso3c, year, bcgdppriv) 
blpriv <- clean_data$credit_bis_clean |> select(iso3c, year, bloanspriv)


# Combine all credit-to-GDP sources (resulting columns: cgdppriv_bis,
# cgdppriv_gdd, cgdppriv_afrreo, cgdppriv_wdi, bcgdppriv_wdi,
# bcgdppriv_constr)

cgdppriv_comb <- clean_data$cgdp_bis_clean |> 
  full_join(cgdppriv_gdd, by = c("iso3c", "year"), suffix = c("_bis", "_gdd")) |> 
  full_join(cgdppriv_afrreo, by = c("iso3c", "year")) |> 
  full_join(cgdppriv_wdi, by = c("iso3c", "year"), suffix = c("_afrreo", "_wdi")) |> 
  full_join(bcgdppriv, by = c("iso3c", "year")) |> 
  full_join(blpriv, by = c("iso3c", "year")) |> 
  # Add nominal GDP in order to construct Bank Credit-to-GDP ratio
  full_join(ngdp_final |> select(iso3c, year, ngdp), by = c("iso3c", "year")) |> 
  mutate(
    # Construct Bank Loans to GDP ratio
    bcgdppriv_constr = bloanspriv / (ngdp / 1000000000) * 100
  ) |> 
  rename(
    "bcgdppriv_wdi" = bcgdppriv,
    "blpriv_bis" = bloanspriv
  )

cgdppriv_final <- combine_sources(
  data = cgdppriv_comb,
  sources = c("cgdppriv_bis", "cgdppriv_gdd", "cgdppriv_afrreo", "cgdppriv_wdi", "bcgdppriv_constr", "bcgdppriv_wdi"),
  var_name = "cgdppriv",
  adjust_levels = TRUE
)

# Calculate log difference
# (growth of the credit-to-GDP ratio in %, approximated by 100 * log difference)
cgdppriv_final <- cgdppriv_final |> 
  arrange(iso3c, year) |>
  group_by(iso3c) |> 
  mutate(cgdppriv_growth = (log(cgdppriv) - lag(log(cgdppriv))) * 100)

# Corporate and household credit-to-GDP ratio
cgdpprivsplit <- clean_data$gdd_clean |> select(year, iso3c, cgdpcorp, cgdph)

# Manually remove implausible values
cgdpprivsplit <- cgdpprivsplit |> 
  mutate(cgdph = if_else(iso3c %in% "IND" & year >= 1998 & year <= 2006, NA_real_, cgdph))

# Create approximated credit column
# Convert the credit-to-GDP ratios (in %) back to credit levels using nominal
# GDP. This yields credit series that can be combined with the BIS credit
# levels.
credit_approx <- cgdppriv_final |> 
  select(iso3c, year, cgdppriv) |> 
  left_join(clean_data$gdd_clean |> select(iso3c, year, cgdpcorp, cgdph), by = c("iso3c", "year")) |> 
  left_join(ngdp_final, by = c("iso3c", "year")) |> 
  mutate(
    tlpriv_approx = cgdppriv / 100 * (ngdp / 1000000000),
    tlcorp_approx = cgdpcorp / 100 * (ngdp / 1000000000),
    tlh_approx = cgdph / 100 * (ngdp / 1000000000),
    year,
    iso3c,
    .keep = "none"
  ) 


# Combine actual credit dataset with approximated values
credit_comb <- clean_data$credit_bis_clean |>
  full_join(credit_approx, by = c("iso3c", "year"))

# Credit levels: total private credit (tlpriv), corporate credit (tlcorp)
# and household credit (tlh)
tlpriv_final <- combine_sources(
  data = credit_comb,
  sources = c("tloanspriv", "tlpriv_approx", "bloanspriv"),
  var_name = "tlpriv",
  adjust_levels = TRUE
)

tlcorp_final <- combine_sources(
  data = credit_comb,
  sources = c("tloanscorp", "tlcorp_approx"),
  var_name = "tlcorp",
  adjust_levels = TRUE
)

tlh_final <- combine_sources(
  data = credit_comb,
  sources = c("tloansh", "tlh_approx"),
  var_name = "tlh",
  adjust_levels = TRUE
)

# Calculate credit growth (100 * log difference)
tlpriv_final <- tlpriv_final |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(tlpriv_growth = (log(tlpriv) - lag(log(tlpriv))) * 100)

tlcorp_final <- tlcorp_final |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(tlcorp_growth = (log(tlcorp) - lag(log(tlcorp))) * 100)

tlh_final <- tlh_final |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(tlh_growth = (log(tlh) - lag(log(tlh))) * 100)

# Calculate real credit growth
# Deflate nominal credit growth with inflation:
# real growth = (1 + growth) / (1 + inflation) - 1, all in %

tlpriv_final <- tlpriv_final |> 
  left_join(infl_final |> select(year, iso3c, inflation), by = c("iso3c", "year")) |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(tlpriv_rgrowth = ((1 + tlpriv_growth/100) / (1 + inflation/100) - 1) * 100) |> 
  ungroup()

tlcorp_final <- tlcorp_final |> 
  left_join(infl_final |> select(year, iso3c, inflation), by = c("iso3c", "year")) |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(tlcorp_rgrowth = ((1 + tlcorp_growth/100) / (1 + inflation/100) - 1) * 100) |> 
  ungroup()

tlh_final <- tlh_final |> 
  left_join(infl_final |> select(year, iso3c, inflation), by = c("iso3c", "year")) |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(tlh_rgrowth = ((1 + tlh_growth/100) / (1 + inflation/100) - 1) * 100) |> 
  ungroup()

### 4.3.2 Public Debt =================================================
# Government debt in % of GDP. Sources: GDD (central government debt and
# general government debt), PFMH, WEO.

# Combine Datasets
# (resulting columns: govcgdp_gdd, govcgdp_weo, govcgdp_pfmh, ggovdebt_gdd)

govcgdp_gdd <- clean_data$gdd_clean |> select(iso3c, year, govcgdp, ggovdebt) |> rename("ggovdebt_gdd" = ggovdebt)
govcgdp_pfmh <- clean_data$pfmh_clean |> select(iso3c, year, govcgdp_pfmh)
govcgdp_weo <- clean_data$weo_clean |> select(iso3c, year, govcgdp)

govcgdp_comb <- govcgdp_gdd |> 
  full_join(govcgdp_weo, by = c("iso3c", "year"), suffix = c("_gdd", "_weo")) |> 
  full_join(govcgdp_pfmh, by = c("iso3c", "year"))

govcgdp_final <- combine_sources(
  data = govcgdp_comb,
  sources = c("govcgdp_weo", "govcgdp_pfmh", "govcgdp_gdd", "ggovdebt_gdd"),
  var_name = "govcgdp",
  adjust_levels = TRUE
)

# Compute log differences
govcgdp_final <- govcgdp_final |>
  arrange(iso3c, year) |>
  group_by(iso3c) |>
  mutate(
    govcgdp_growth = (log(govcgdp) - lag(log(govcgdp))) * 100
  )
  

## 4.4 Current account balance (% of GDP) =============================
# Sources: WDI, WEO

bca_wdi <- clean_data$wdi2_clean |> select(year, iso3c, bcagdp_wdi) 
bca_weo <- clean_data$weo_clean |> select(year, iso3c, bcagdp)

# Combine datasets
bca_comb <- bca_wdi |> 
  full_join(bca_weo, by = c("iso3c", "year")) |> 
  rename("bcagdp_weo" = bcagdp)

bca_final <- combine_sources(
  data = bca_comb,
  sources = c("bcagdp_weo", "bcagdp_wdi"),
  var_name = "bcagdp",
  adjust_levels = TRUE
)

## 4.5 Property Prices =======================================
# Real property price growth. Sources: BIS, OECD (growth rates, not rescaled)

# Combine datasets
# (resulting columns: ppgrowth_bis, ppgrowth_oecd)
pp_comb <- clean_data$bis_propprices_clean |> 
  full_join(clean_data$pp_oecd_clean |> select(-pp), by = c("iso3c", "year"), suffix = c("_bis", "_oecd"))

pp_final <- combine_sources(
  data = pp_comb,
  sources = c("ppgrowth_bis", "ppgrowth_oecd"),
  var_name = "ppgrowth",
  adjust_levels = FALSE
)


## 4.6 Net foreign assets ===================================================
# Net foreign assets (NFA) in % of GDP. Sources: IMF MFS, WDI.

# Combine datasets

nfa_comb <- full_join(
  clean_data$nfa_mfs_clean,
  clean_data$wdi2_clean |> select(iso3c, year, nfa_wdi),
  by = c("iso3c", "year")
)

nfa_final <- combine_sources(
  data = nfa_comb,
  sources = c("nfa_mfs", "nfa_wdi"),
  var_name = "nfa",
  adjust_levels = TRUE
)

# Compute NFA-to-GDP ratio
# (NFA is measured in millions, nominal GDP in units; hence the division
#  by 1,000,000)
nfa_final <- nfa_final |> 
  left_join(ngdp_final |> select(year, iso3c, ngdp), by = c("iso3c", "year")) |> 
  mutate(nfagdp = (nfa / (ngdp / 1000000)) * 100)

## 4.7 Yield curve ===================================
# Yield curve = long-term minus short-term interest rate.
# Sources short-term rate: OECD, IMF MFS, Eurostat, JST.
# Sources long-term rate: OECD, IMF MFS, PFMH (real rate + inflation), JST.


# Merge all datasets

ltr_pfmh <- clean_data$pfmh_clean |> select(iso3c, year, rltir)
ir_jst <- clean_data$jst_clean |> select(iso3c, year, str_jst, ltr_jst)
mfs_str_clean <- clean_data$mfs_str_clean |> select(iso3c, year, str_mfs)

ir_comb <- clean_data$ir_oecd_clean |> 
  full_join(mfs_str_clean, by = c("iso3c", "year")) |> 
  full_join(clean_data$mfs_ltr_clean, by = c("iso3c", "year")) |> 
  full_join(clean_data$str_eurostat_clean, by = c("iso3c", "year")) |> 
  full_join(ltr_pfmh, by = c("iso3c", "year")) |> 
  full_join(ir_jst, by = c("iso3c", "year")) |> 
  # Inflation for approximating long term nominal interest rate
  left_join(infl_final |> select(iso3c, year, inflation), by = c("iso3c", "year")) |> 
  mutate(ltr_approx = rltir + inflation)

# Short-term interest rate
str <- combine_sources(
  data = ir_comb,
  sources = c("str_oecd", "str_mfs", "str_eurostat", "str_jst"),
  var_name = "str",
  adjust_levels = TRUE
)

# Long-term interest rate
ltr <- combine_sources(
  data = ir_comb,
  sources = c("ltr_oecd", "mfs_ltr", "ltr_approx", "ltr_jst"),
  var_name = "ltr",
  adjust_levels = TRUE
)

# Yield curve: keep only identifiers and the resulting spread
ycurve_final <- str |> 
  full_join(ltr, by = c("iso3c", "year")) |> 
  mutate(ycurve = ltr - str) |> 
  select(iso3c, year, ycurve)

## 4.8 Broad Money ========================================================
# Three indicators are constructed: broad money to GDP (bmgdp) and its
# growth, broad money growth in real terms (bm_rgrowth) and broad money to
# total reserves (bmtr).

bmgdp_gfd <- clean_data$gfd_clean |> select(year, iso3c, bmgdp)
bmgdp_wdi <- clean_data$wdi1_clean |> select(iso3c, year, bmgdp)
bm_mfs <- clean_data$bmoney_mfs_clean |> rename("bm" = broad_money)
bm_wdi <- clean_data$wdi1 |> select(iso3c, year, bm)

# Broad money to GDP from the JST data (money and GDP are in the same units)
bm_jst <- clean_data$jst_clean |> 
  select(iso3c, year, money, gdp) |> 
  mutate(bmgdp_jst = money / gdp * 100) |> 
  select(-gdp)

# Broad Money to GDP

# Combine datasets
# (resulting columns: bmgdp_gfd, bmgdp_wdi, bmgdp_jst and bmgdp_mfs)
bmgdp_comb <- bmgdp_gfd |> 
  full_join(bmgdp_wdi, by = c("iso3c", "year"), suffix = c("_gfd", "_wdi")) |> 
  full_join(bm_jst, by = c("iso3c", "year")) |> 
  full_join(bm_mfs, by = c("iso3c", "year")) |> 
  # Nominal GDP for constructing broad money to GDP ratio
  left_join(ngdp_final |> select(iso3c, year, ngdp), by = c("iso3c", "year")) |> 
  # Construct broad money to GDP ratio
  mutate(
    bmgdp_mfs = bm / (ngdp / 1000000) * 100
  )

bmgdp_final <- combine_sources(
  data = bmgdp_comb,
  sources = c("bmgdp_gfd", "bmgdp_mfs", "bmgdp_wdi", "bmgdp_jst"),
  var_name = "bmgdp",
  adjust_levels = TRUE
)

# Manually correct breaks and errors
bmgdp_final <- bmgdp_final |> 
  # Replace the WDI bmgdp series by the GFD series for Sierra Leone
  mutate(bmgdp = if_else(iso3c %in% "SLE", bmgdp_gfd, bmgdp)) |> 
  # Set implausible bmgdp value for Luxembourg in 1993 to NA
  mutate(bmgdp = if_else(iso3c %in% "LUX" & year == 1993, NA_real_, bmgdp)) |> 
  # Multiply implausibly low bmgdp values for Spain from 1997 to 2000 by 10
  mutate(bmgdp = if_else(iso3c %in% "ESP" & year >= 1997 & year <= 2000, bmgdp * 10, bmgdp)) |> 
  # Replace implausibly low values for Zimbabwe in 2024 and 2025 by the unadjusted values from MFS
  mutate(bmgdp = if_else(iso3c %in% "ZWE" & year >= 2024 & year <= 2025, bmgdp_mfs, bmgdp))

# Compute log differences
bmgdp_final <- bmgdp_final |>
  arrange(iso3c, year) |>
  group_by(iso3c) |>
  mutate(
    bmgdpgrowth = (log(bmgdp) - lag(log(bmgdp))) * 100
  )
  

# Broad Money (levels, needed for real growth and broad money to reserves)

# Combine datasets
# (resulting columns: bm_mfs, bm_wdi, bm_jst and bm_approx)
bm_comb <- bm_mfs |> 
  full_join(bm_wdi, by = c("iso3c", "year"), suffix = c("_mfs", "_wdi")) |> 
  full_join(bm_jst |> select(iso3c, year, money), by = c("iso3c", "year")) |> 
  full_join(bmgdp_final |> select(year, iso3c, bmgdp), by = c("year", "iso3c")) |> 
  # Add nominal GDP for approximating broad money
  left_join(ngdp_final |> select(iso3c, year, ngdp), by = c("iso3c", "year")) |> 
  # Approximate broad money
  mutate(bm_approx = bmgdp / 100 * (ngdp / 1000000)) |> 
  select(-ngdp) |> 
  rename("bm_jst" = money)

bm_final <- combine_sources(
  data = bm_comb,
  sources = c("bm_mfs", "bm_wdi", "bm_jst", "bm_approx"),
  var_name = "bm",
  adjust_levels = TRUE
)

# Manual corrections
bm_final <- bm_final |> 
  # Replace implausible bmoney values for Sierra Leone by the approximation
  mutate(bm = if_else(iso3c %in% "SLE", bm_approx, bm)) |> 
  # Set broad money value for Liberia in 2024 as missing since it creates an artificial jump
  mutate(bm = if_else(iso3c %in% "LBR" & year == 2024, NA_real_, bm))

# Calculate broad money log difference
bm_final <- bm_final |>
  arrange(iso3c, year) |>
  group_by(iso3c) |>
  mutate(
    bmgrowth = (log(bm) - lag(log(bm))) * 100
  )

# Deflate broad money log difference
# (real growth = (1 + growth) / (1 + inflation) - 1, in %)
bm_final <- bm_final |>
  left_join(infl_final |> select(year, iso3c, inflation), by = c("iso3c", "year")) |> 
  arrange(iso3c, year) |>
  group_by(iso3c) |>
  mutate(
    bm_rgrowth = ((1 + bmgrowth/100) / (1 + inflation/100) - 1) * 100
  )

# Broad money to total reserves
# Sources: WDI ratio (bmtr_wdi) and a ratio constructed from broad money and
# total reserves converted to local currency (bmtr_constr)

bmtr <- clean_data$wdi1_clean |> select(iso3c, year, bmtr) |> rename("bmtr_wdi" = bmtr)
tr <- clean_data$wdi2_clean |> select(iso3c, year, trd)

# Compute Broad money to total reserves ratio for remaining countries (especially Euro Countries)
bmtr_comb <- bmtr |> 
  full_join(tr, by = c("iso3c", "year")) |> 
  full_join(bm_final |> select(year, iso3c, bm), by = c("iso3c", "year")) |> 
  # Exchange Rate Domestic Currency per USD
  left_join(clean_data$er_oecd_clean, by = c("iso3c", "year")) |> 
  mutate(
    # Convert total reserves to local currency
    tr = trd * er_lc_usd, 
    # Calculate Broad Money to total reserves ratio
    bmtr_constr = bm / tr
  ) 

# Choose longest series
bmtr_final <- combine_sources(
  data = bmtr_comb,
  sources = c("bmtr_wdi", "bmtr_constr"),
  var_name = "bmtr",
  adjust_levels = TRUE
)

# Manual Corrections
bmtr_final <- bmtr_final |> 
  mutate(
    # Divide implausibly high bmtr values for Sierra Leone by 1000 (then they become more plausible)
    bmtr = if_else(iso3c %in% "SLE" & year >= 2001 & year <= 2014, bmtr / 1000, bmtr) 
  )

## 2.12 Loans-to-deposit ratio ===============================================
# Sources: IMF MFS, Global Financial Development (GFD), JST

ltd_gfd <- clean_data$gfd_clean |> select(year, iso3c, ltd)
ltd_jst <- clean_data$jst_clean |> select(year, iso3c, ltd)

# Combine datasets
# (resulting columns: ltd_mfs, ltd_gfd, ltd_jst)
ltd_comb <- clean_data$ltd_mfs_clean |> 
  full_join(ltd_gfd, by = c("iso3c", "year"), suffix = c("_mfs", "_gfd")) |> 
  full_join(ltd_jst, by = c("iso3c", "year")) |> 
  rename("ltd_jst" = ltd)

ltd_final <- combine_sources(
  data = ltd_comb,
  sources = c("ltd_mfs", "ltd_gfd", "ltd_jst"),
  var_name = "ltd",
  adjust_levels = TRUE
)

# Compute log differences
ltd_final <- ltd_final |>
  arrange(iso3c, year) |>
  group_by(iso3c) |>
  mutate(
    ltd_growth = (log(ltd) - lag(log(ltd))) * 100
  )

## 4.10 Share prices =========================================================
# Real stock price returns. Sources: OECD and IMF MFS (price indices, from
# which returns are computed) and GFD (returns directly).

# GFD
spr_gfd <- clean_data$gfd_clean |> select(year, iso3c, spr) |> rename("spr_gfd" = spr)
sp_mfs <- clean_data$sp_mfs_clean |> select(year, iso3c, sp)

# Combine datasets
sp_comb <- clean_data$sp_oecd_clean |> 
  full_join(sp_mfs, by = c("iso3c", "year"), suffix = c("_oecd", "_mfs")) |> 
  full_join(spr_gfd, by = c("iso3c", "year")) |> 
  # Convert values of 0 into NA
  mutate(
    sp_oecd = na_if(sp_oecd, 0),
    sp_mfs = na_if(sp_mfs, 0),
    spr_gfd = na_if(spr_gfd, 0)
  )

# Calculate returns (simple growth rate of the index in %)
sp_comb <- sp_comb |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(
    spr_oecd = (sp_oecd - lag(sp_oecd)) / lag(sp_oecd) * 100,
    spr_mfs = (sp_mfs - lag(sp_mfs)) / lag(sp_mfs) * 100
  )

sp_final <- combine_sources(
  data = sp_comb,
  sources = c("spr_oecd", "spr_mfs", "spr_gfd"),
  var_name = "spr",
  adjust_levels = FALSE
)

# Compute real stock market return

sp_final <- sp_final |> 
  left_join(infl_final |> select(year, iso3c, inflation), by = c("iso3c", "year")) |> 
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(sprr = ((1 + spr/100) / (1 + inflation/100) - 1) * 100) |> 
  ungroup()

# 5 Save the constructed indicators ==========================================

# Save every object whose name ends in "_final" (one .rds file per indicator)
# plus the corporate/household credit-to-GDP ratios (cgdpprivsplit)
indicators <- ls(pattern = "_final$")
indicators <- c(indicators, "cgdpprivsplit")

walk(indicators, ~ write_rds(get(.x), file.path("data/interim/indicators", paste0(.x, ".rds"))))

message("Step 1b: Constructed indicators saved to data/interim/indicators")

