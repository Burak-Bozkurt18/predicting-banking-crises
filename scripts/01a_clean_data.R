# Step 1a: Data Cleaning ====================================================

# Purpose:  Read all raw data sets (Laeven & Valencia (2026), BIS, Eurostat, IMF, OECD,
#           World Bank, Jorda-Schularick-Taylor) and bring them into a common
#           format:
#             - one row per country-year (long format),
#             - ISO3 country codes (iso3c) as the country identifier,
#             - standardised variable names.
#           In addition, the Laeven & Valencia crisis database is converted into
#           crisis spells and crisis-start years.
#           No indicators are constructed here (this happens in step 1b).
# Inputs:   All files in data/raw
# Outputs:  One .rds file per cleaned data set in
#           data/interim/cleaned_datasets/
#           (all objects ending in "_clean" plus crises_merged, crisis_start
#           and crisis_years)
# Notes:    - Run from the project root (open the .Rproj file first), since all
#             paths are relative.
#           - The folder data/interim/cleaned_datasets must exist before the
#             script is run.


# 1 Load Packages ===========================================================
library(readxl)       # read Excel files
library(tidyverse)    # data manipulation (dplyr, tidyr, stringr, readr, ...)
library(countrycode)  # convert country names to ISO3 codes
library(janitor)      # clean_names(): standardise column names

# 2 Create functions =======================================================

# Function 1: combine_longest_series()
# Some sources provide the same variable in several versions (e.g. period
# average vs. end of period). For each country, this function picks the
# version with the most non-missing observations (1970-2025) and stores it
# in a new column.
#   data:      data frame with columns iso3c, year and one column per source
#   indicator: name of the new column (character)
#   sources:   names of the columns that contain the alternative versions

combine_longest_series <- function(data, indicator, sources) {
  
  # For each country, count the non-missing observations of every source
  # and determine the source with the most observations
  counts <- data |>
    filter(year >= 1970, year <= 2025) |>
    group_by(iso3c) |>
    summarise(
      across(all_of(sources), ~sum(!is.na(.))),
      .groups = "drop"
    ) |>
    rowwise() |>
    mutate(source = sources[which.max(c_across(all_of(sources)))]) |>
    ungroup() |>
    select(iso3c, source)
  
  # Attach the chosen source to the data and copy the values of that source
  # into the new column
  data |>
    left_join(counts, by = "iso3c") |>
    rowwise() |>
    mutate(
      !!indicator := get(source)
    ) |>
    ungroup()
}

# Function 2: clean_data()
# Brings a "wide" raw data set (one column per year) into the long format
# (one row per country-year) and adds ISO3 country codes.
#   data:          raw data set in wide format. After clean_names(), the year
#                  columns start with "x" (e.g. x1970, x1971, ...)
#   indicator_col: (optional) column that contains the names of several
#                  indicators stacked on top of each other. If given, the
#                  indicators are spread into separate columns (one column per
#                  indicator). If NULL, the data set contains a single
#                  indicator, which is stored in the column "value".
#   country_col:   column that contains the country names (default: country)
# Returns: tibble with columns iso3c, year and the indicator column(s)
clean_data <- function(data, indicator_col = NULL, country_col = country) {
  
  data <- data |>
    # Standardise column names (year columns become x1970, x1971, ...)
    clean_names() |>
    # Wide to long: one row per country-year-indicator
    pivot_longer(
      cols = starts_with("x"),
      names_to = "year",
      values_to = "value"
    ) |>
    mutate(
      # Add ISO3 country codes
      iso3c = countrycode({{ country_col }}, origin = "country.name", destination = "iso3c"),
      # Extract the 4-digit year from the column name
      year = as.integer(str_extract(year, "\\d{4}"))
    ) |>
    # Drop rows without a valid country code (e.g. regional aggregates)
    filter(!is.na(iso3c))
  
  if (!is.null(indicator_col)) {
    # Several indicators: spread them into one column each
    data <- data |>
      select(iso3c, year, value, {{ indicator_col }}) |>
      pivot_wider(
        names_from = {{ indicator_col }},
        values_from = value
      ) |>
      clean_names()
  } else {
    # Single indicator: keep only the identifiers and the value
    data <- data |>
      select(iso3c, year, value)
  }
  
  data
}

# 3 Read and Clean raw datasets ================================================

## 3.1 Laeven & Valencia Banking Crisis Dataset ============================

crises <- read_xlsx(
  path = "data/raw/SYSTEMIC_BANKING_CRISES_DATABASE_2026.xlsx",
  sheet = 2
)

# Select important columns
crises <- crises |> 
  clean_names() |> 
  select(country, start, end)

crises <- crises |> 
  
  # Remove rows that contain NA in column "start"
  filter(!is.na(start)) |> 
  
  # Extract annotation symbols (e.g. "6/")
  mutate(
    annotation_country = str_extract(country, "\\d+/"),
    annotation_year = str_extract(end, "\\d+/"),
    
    # Remove annotations from country and end
    country = str_trim(str_remove(country, "\\s*\\d+/")),
    end = str_trim(str_remove(end, "\\s*\\d+/"))
  ) |> 
  
  # Replace "..." in end with 2025
  # (an end value of "..." means that the crisis is still ongoing;
  # 2025 is the last year of the sample)
  mutate(end = ifelse(end == "…", "2025", end)) |> 
  
  # Convert end to numeric
  mutate(end = as.numeric(end))

# Remove duplicates
# Merge crisis episodes of the same country that overlap or directly follow
# each other (gap of at most one year) into a single crisis spell

crises_merged <- crises |> 
  arrange(country, start) |> 
  group_by(country) |> 
  
  # start a new crisis group whenever there is a gap
  mutate(
    new_group = if_else(
      start > lag(end, default = first(start) - 2) + 1,
      1L,
      0L
    ),
    crisis_group = cumsum(new_group)
  ) |> 
  
  # one row per merged crisis spell: earliest start, latest end
  group_by(country, crisis_group) |> 
  summarise(
    start = min(start),
    end   = max(end),
    .groups = "drop"
  )

# crisis years
# One row per country-year in which a crisis is ongoing (crisis = 1)
crisis_years <- crises_merged |> 
  rowwise() |> 
  mutate(year = list(start:end)) |> 
  unnest(year) |> 
  select(country, year) |> 
  mutate(crisis = 1)

# crisis start years
# One row per crisis spell, marking the first year of the crisis
crisis_start <- crises_merged |> 
  mutate(
    country,
    year = start,
    crisis_start = 1,
    .keep = "none"
  )


## 3.2 BIS ===================================================================

# Loans
credit_bis <- read.csv("data/raw/WS_TC_csv_col.csv")

credit_bis_clean <- credit_bis |> 
  clean_names() |> 
  pivot_longer(
    cols = starts_with("x"),
    names_to = "time",
    values_to = "value" 
  ) |> 
  # Keep: domestic currency, market value, break-adjusted series for the
  # private non-financial sector, households and non-financial corporations
  filter(
    unit_type_2 == "Domestic currency (incl. conv. to current ccy made using a fix parity)", 
    valuation_method == "Market value",
    adjustment == "Adjusted for breaks",
    borrowing_sector %in% c("Private non-financial sector", "Households & NPISHs", "Non-financial corporations"),
    # Year end value
    str_detect(time, "q4")
  ) |> 
  mutate(
    year = as.integer(str_extract(time, "\\d{4}")),
    # Add country codes
    iso3c = countrycode(borrowers_country, origin = "country.name", destination = "iso3c")
  ) |> 
  select(c(borrowing_sector, lending_sector, year, value, iso3c)) |> 
  # Spread lending sectors (all sectors vs. domestic banks) into columns ...
  pivot_wider( 
    names_from = lending_sector,
    values_from = value
  ) |> 
  # ... and the borrowing sectors, so that each combination has its own column
  pivot_wider(
    names_from = borrowing_sector,
    values_from = c(`All sectors`, `Banks, domestic`)
  ) |> 
  # Rename the relevant columns:
  #  tloans* = total credit from all sectors (corporations / private / households)
  #  bloanspriv = credit to the private sector from domestic banks
  mutate(
    year,
    iso3c,
    tloanscorp = `All sectors_Non-financial corporations`,
    tloanspriv = `All sectors_Private non-financial sector`,
    tloansh = `All sectors_Households & NPISHs`,
    bloanspriv = `Banks, domestic_Private non-financial sector`,
    .keep = "none"
  )

# Credit-to-GDP ratio
cgdp_bis <- read_csv("data/raw/WS_CREDIT_GAP_csv_col.csv")

cgdp_bis_clean <- cgdp_bis |> 
  pivot_longer(
    cols = !(FREQ:Series),
    names_to = "Time",
    values_to = "cgdppriv"
  ) |> 
  # Year end value
  filter(
    str_detect(Time, "Q4"),
    `Credit gap data type` == "Credit-to-GDP ratios (actual data)"
  ) |> 
  mutate(
    year = as.integer(str_extract(Time, "\\d{4}")),
    iso3c = countrycode(`Borrowers' country`, origin = "country.name", destination = "iso3c")
  ) |> 
  select(c(iso3c, year, cgdppriv))

# Consumer Price Index / Inflation 
bis_cpi <- read_csv("data/raw/WS_LONG_CPI_csv_col.csv")

bis_cpi_clean <- bis_cpi |> 
  pivot_longer(
    cols = !(FREQ:Series),
    names_to = "Year",
    values_to = "inflation"
  ) |> 
  # Keep annual year-on-year inflation rates (columns with a 4-digit year)
  filter(
    grepl("^\\d{4}$", Year),
    `Unit of measure` == "Year-on-year changes, in per cent",
    Frequency == "Annual"
  ) |> 
  select(c(`Reference area`, inflation, Year)) |> 
  mutate(
    year = as.integer(Year),
    iso3c = countrycode(`Reference area`, origin = "country.name", destination = "iso3c"),
    inflation,
    .keep = "none"
  )

# Property Prices (not used in thesis due to poor data coverage)
bis_propprices <- read_csv("data/raw/WS_SPP_csv_col.csv")

bis_propprices_clean <- bis_propprices |>
  pivot_longer(
    cols = !(FREQ:Series),
    names_to = "Time",
    values_to = "Price"
  ) |> 
  mutate(year = as.integer(str_extract(Time, "\\d{4}"))) |>
  # Keep real year-on-year growth rates from 1970 onwards, excluding
  # aggregates (country groups)
  filter(
    `Unit of measure` == "Year-on-year changes, in per cent",
    Value == "Real",
    year >= "1970",
    !(`Reference area` %in% c("Advanced economies", "Euro area", "World", "Emerging market economies (aggregate)"))
  ) |> 
  # annualize quarterly data
  summarize(ppgrowth = mean(Price, na.rm = TRUE), .by = c(REF_AREA, year, Value)) |> 
  mutate(iso3c = countrycode(REF_AREA, origin = "iso2c", destination = "iso3c")) |> 
  select(- c(REF_AREA, Value))
  

## 3.3 Eurostat ===============================================================
# Short-term interest rates for euro area countries

str_eurostat <- read_xlsx("data/raw/str_eurostat.xlsx", sheet = 2, skip = 7, na = c("", "NA", ":"))

str_eurostat_clean <- str_eurostat |> 
  # Remove the empty helper columns of the Excel sheet
  select(-starts_with("..")) |> 
  # Keep only the rows with country data (rows 2 to 20 of the sheet)
  slice(2:20) |> 
  mutate(`1970` = as.numeric(`1970`)) |> 
  pivot_longer(
    cols = !TIME,
    names_to = "year",
    values_to = "str_eurostat"
  ) |> 
  mutate(
    iso3c = countrycode(TIME, origin = "country.name", destination = "iso3c"),
    year = as.integer(year),
    str_eurostat,
    .keep = "none"
  )

## 3.4 IMF ====================================================================

### 3.4.1 Global Debt Database (GDD) ========================================
# Private, corporate, household and public debt (mostly in % of GDP)
gdd <- read_csv("data/raw/GDD.csv")

gdd_clean <- clean_data(gdd, indicator_col = "indicator") |> 
  # Shorten the long indicator names
  rename(
    "ngdpdc" = gross_domestic_product_gdp_current_prices_domestic_currency,
    "cgdppriv" = debt_securities_and_loans_private_sector_percent_of_gdp,
    "cgdpcorp" = debt_securities_and_loans_non_financial_corporations_percent_of_gdp,
    "cgdph" = debt_securities_and_loans_households_percent_of_gdp,
    "pubdebt" = debt_instruments_public_sector_percent_of_gdp,
    "pubnfdebt" = debt_instruments_public_non_financial_sector_percent_of_gdp,
    "privdebt" = debt_instruments_private_sector_percent_of_gdp,
    "corpdebt" = debt_instruments_non_financial_corporations_percent_of_gdp,
    "hdebt" = debt_instruments_households_percent_of_gdp,
    "ggovdebt" = debt_instruments_general_government_percent_of_gdp,
    "govcgdp" = debt_instruments_central_government_percent_of_gdp
  ) |> 
  # Set Credit-to-GDP values of 0 as missing
  mutate(
    cgdppriv = na_if(cgdppriv, 0),
    cgdpcorp = na_if(cgdpcorp, 0),
    cgdph = na_if(cgdph, 0)
  )

### 3.4.2 Africa Regional Economic Outlook (AFRREO) ===========================
# Macroeconomic data for Sub-Saharan African countries
afrreo <- read_csv("data/raw/AFRREO.csv")

afrreo_clean <- afrreo |> 
  clean_names() |> 
  # Keep the relevant indicators and drop regional aggregates
  filter(
    indicator %in% c(
      "All Items, Consumer price index (CPI), Period average, Year-over-year (YOY) percent change",
      "Broad money, Percent change",
      "Broad money, Percent of GDP",
      "Credit to the private sector, Percent change",
      "Credit to the private sector, Percent of GDP",
      "Current account balance (credit less debit), Percent of GDP",
      "Gross domestic product (GDP), Constant prices, Percent change"
    ),
    !(country %in% c(
      "Sub-Saharan Africa excluding Nigeria and South Africa", 
      "SSA oil-exporting countries excluding South Africa",
      "SSA oil-exporting countries excluding Nigeria",
      "SSA oil-importing countries excluding South Africa",
      "SSA middle-income countries excluding South Africa and Nigeria"
    ))
  ) |> 
  clean_data(indicator_col = "indicator") |> 
  rename(
    "bmoneygr" = broad_money_percent_change,
    "bmoneygdp" = broad_money_percent_of_gdp,
    "inflation" = all_items_consumer_price_index_cpi_period_average_year_over_year_yoy_percent_change,
    "bcagdp" = current_account_balance_credit_less_debit_percent_of_gdp,
    "privloansgr" = credit_to_the_private_sector_percent_change,
    "cgdppriv" = credit_to_the_private_sector_percent_of_gdp,
    "rgdpgrowth" = gross_domestic_product_gdp_constant_prices_percent_change
  )

### 3.4.3 World Economic Outlook (WEO) ========================================
# GDP, inflation, government debt and current account balance
weo <- read_csv("data/raw/WEO.csv")

weo_clean <- clean_data(weo, indicator_col = "indicator") |> 
  rename(
    "ngdpbil" = gross_domestic_product_gdp_current_prices_domestic_currency,
    "inflation" = all_items_consumer_price_index_cpi_period_average_percent_change,
    "govcgdp" = gross_debt_general_government_percent_of_gdp,
    "bcagdp" = current_account_balance_credit_less_debit_percent_of_gdp
  ) |> 
  # Nominal GDP is reported in billions; convert to units
  mutate(
    ngdp = ngdpbil * 1000000000
  )

### 3.4.4 Public Finances in Modern History (PFMH) ==============================
# Long-run data on real GDP growth and public debt
pfmh <- read_xlsx("data/raw/PFMH.xlsx")

pfmh_clean <- pfmh |> 
  rename(
    "iso3c" = isocode,
    "rgdpgrowth" = rgc,
    "govcgdp_pfmh" = d
  )

### 3.4.5 Monetary Financial Statistics (MFS) ===================================

# Net Foreign Assets (not used in thesis due to poor coverage for Euro area)
nfa_mfs <- read_csv("data/raw/NetAssets_IMF_MFS.csv")

# The file contains the series in several currencies. For each country,
# keep one series with the priority: domestic currency > euro > US dollar
nfa_mfs <- nfa_mfs |> 
  clean_names() |> 
  mutate(
    priority = case_when(
      type_of_transformation == "Domestic currency" ~ 1,
      type_of_transformation == "Euro" ~ 2,
      type_of_transformation == "US dollar" ~ 3,
      TRUE ~ 99
    )
  ) |>
  arrange(country, priority) |>
  group_by(country) |>
  slice(1) |>
  ungroup()

nfa_mfs_clean <- clean_data(nfa_mfs) |>
  rename(nfa_mfs = value)


# Interest rates (not used in thesis due to poor coverage)
mfs_str <- read_csv("data/raw/IMF_MFS_STR.csv") # short-term rates
mfs_ltr <- read_csv("data/raw/IMF_MFS_LTR.csv") # long-term rates

mfs_str_clean <- clean_data(mfs_str, indicator_col = "indicator") |> 
  rename(
    "tbyield" = government_securities_treasury_bills_yields_rate_percent_per_annum,
    "mmrate" = money_market_rate_percent_per_annum) |> 
  # Short-term rate: money market rate; if missing, use the treasury bill yield
  mutate(
    str_mfs = coalesce(mmrate, tbyield)
  )

mfs_ltr_clean <- clean_data(mfs_ltr) |>
  rename(mfs_ltr = value)

# Broad Money
bmoney_mfs <- read_csv("data/raw/IMF_MFS_BroadMoney.csv")

bmoney_mfs_clean <- bmoney_mfs |> 
  clean_names() |> 
  # Exclude seasonally adjusted series and the M5 definition
  filter(!(indicator %in% c("Broad Money, Seasonally adjusted (SA)", "Broad Money, M5"))) |> 
  clean_data(indicator_col = "indicator")


# Loans-to-Deposit Ratio
ltd_mfs <- read_csv("data/raw/loans_to_deposit_mfs.csv")

ltd_mfs_clean <- clean_data(ltd_mfs, indicator_col = "indicator") |> 
  rename(
    "loans" = assets_claims_on_private_sector,
    "transdep" = liabilities_transferable_deposits_included_in_broad_money,
    "othdep" = liabilities_other_deposits_included_in_broad_money
  ) |> 
  # Loans-to-deposit ratio (in %): claims on the private sector divided by
  # transferable plus other deposits
  mutate(ltd = (loans / (transdep + othdep)) * 100)


# Share prices
sp_mfs <- read_csv("data/raw/sp_mfs.csv")

sp_mfs_clean <- clean_data(sp_mfs, indicator_col = "type_of_transformation") |> 
  rename(
    "sppa" = period_average_index,
    "speop" = end_of_period_eo_p_index
  ) |> 
  # Choose the longest mfs share price series (period avrg. vs end-of-period)
  combine_longest_series("sp", c("sppa", "speop"))

### 3.4.6 National Economic Accounts (NEA) ================================
# Nominal and real GDP
nea <- read_csv("data/raw/nea.csv")

nea_clean <- clean_data(nea, indicator_col = "price_type") |> 
  rename(
    "ngdp" = current_prices,
    "rgdp" = constant_prices
  ) |> 
  # Real GDP growth in % (simple growth rate of constant-price GDP)
  arrange(iso3c, year) |> 
  group_by(iso3c) |> 
  mutate(rgdpgrowth = (rgdp - lag(rgdp)) / lag(rgdp) * 100)

## 3.5 OECD =========================================================
# The OECD Excel exports contain header rows and footnote rows,
# which are removed with slice_head()/slice_tail() before the data are reshaped

# Share Price Indices
sp_oecd <- read_xlsx("data/raw/sp_oecd.xlsx", skip = 5)

sp_oecd_clean <- sp_oecd |> 
  clean_names() |> 
  slice_head(n = -2) |> 
  slice_tail(n = -1) |> 
  select(-c(time_period_2, last_col())) |> 
  rename("country" = time_period_1) |> 
  clean_data() |> 
  rename("sp" = value)

# Interest Rates
ir_oecd <- read_xlsx("data/raw/ir_oecd.xlsx", skip = 4)

ir_oecd_clean <- ir_oecd |> 
  clean_names() |> 
  slice_head(n = -2) |> 
  slice_tail(n = -1) |> 
  select(-c(time_period_3, last_col())) |> 
  rename(
    "indicator" = time_period_1,
    "country" = time_period_2
  ) |> 
  clean_data(indicator_col = "indicator") |> 
  rename(
    "ltr_oecd" = long_term_interest_rates,
    "str_oecd" = short_term_interest_rates
  )

# Property Prices
pp_oecd <- read_xlsx("data/raw/pp_oecd.xlsx", skip = 5)

pp_oecd_clean <- pp_oecd |> 
  clean_names() |> 
  slice_head(n = -2) |> 
  slice_tail(n = -1) |> 
  select(-c(time_period_2, last_col())) |> 
  rename("country" = time_period_1) |> 
  clean_data() |> 
  rename("pp" = value)

# Calculate growth
pp_oecd_clean <- pp_oecd_clean |> 
  group_by(iso3c) |> 
  mutate(ppgrowth = ((pp - lag(pp)) / lag(pp)) * 100)

# Exchange Rates
er_oecd <- read_xlsx("data/raw/er_oecd.xlsx", skip = 4)

er_oecd_clean <- er_oecd |> 
  clean_names() |> 
  slice_head(n = -2) |> 
  slice_tail(n = -1) |> 
  select(-c(time_period_2, last_col())) |> 
  rename("country" = time_period_1) |> 
  clean_data() |> 
  rename("er_lc_usd" = value)


## 3.6 World Bank ==================================================
# The World Bank exports end with 5 footnote rows, which are removed with
# slice_head(n = -5). Missing values are coded as ".." in the raw files.

### 3.6.1 World Development Indicators (WDI) =======================
wdi1 <- read_csv("data/raw/wdi1.csv", na = c("", "NA", ".."))
wdi2 <- read_csv("data/raw/wdi2.csv", na = c("", "NA", ".."))

wdi1_clean <- wdi1 |> 
  slice_head(n = -5) |> 
  clean_data(indicator_col = "series_name", country_col = country_name) |> 
  rename(
    "bm" = broad_money_current_lcu,
    "bmtr" = broad_money_to_total_reserves_ratio,
    "bmgrowth" = broad_money_growth_annual_percent,
    "bmgdp" = broad_money_percent_of_gdp
  ) |> 
  # Convert broad money to millions of local currency units
  mutate(
    bm = bm / 1000000
  )

wdi2_clean <- wdi2 |> 
  slice_head(n = -5) |> 
  clean_data(indicator_col = "series_name", country_col = country_name) |> 
  rename(
    "nfa" = net_foreign_assets_current_lcu,
    "bcagdp_wdi" = current_account_balance_percent_of_gdp,
    "ngdp" = gdp_current_lcu,
    "rgdpgrowth" = gdp_growth_annual_percent,
    "cgdppriv" = domestic_credit_to_private_sector_percent_of_gdp,
    "bcgdppriv" = domestic_credit_to_private_sector_by_banks_percent_of_gdp,
    "trd" = total_reserves_includes_gold_current_us,
    "inflation" = inflation_consumer_prices_annual_percent
  ) |> 
  # Convert net foreign assets and total reserves to millions
  mutate(
    nfa_wdi = nfa / 1000000,
    trd = trd / 1000000
  ) |> 
  # Manually remove data errors (discovered after descriptive analysis)
  mutate(nfa_wdi = if_else(iso3c %in% c("NLD", "ITA") & year == 2024, NA_real_, nfa_wdi))

### 3.6.2 Global Financial Development (GFD) =============================
# Encoding is set to Latin1 because the file contains special characters
# in country names
gfd <- read_csv("data/raw/gfd.csv", na = c("", "NA", ".."), locale = locale(encoding = "Latin1"))

gfd_clean <- gfd |> 
  slice_head(n = -5) |> 
  clean_data(indicator_col = "series_name", country_col = country_name) |> 
  rename(
    "spr" = stock_market_return_percent_year_on_year,
    "ltd" = bank_credit_to_bank_deposits_percent,
    "bmgdp" = liquid_liabilities_to_gdp_percent
  )

## 3.7 Jordà-Schularick-Taylor Macrohistory Database (JST) ====================
# Long-run macro-financial data (already contains ISO3 codes in column "iso")
jst <- read_xlsx("data/raw/JSTdatasetR6.xlsx")

jst_clean <- jst |> 
  rename(
    "iso3c" = iso,
    "str_jst" = stir,
    "ltr_jst" = ltrate
  )

# 4 Save cleaned datasets =====================================================

# Collect the names of all objects ending in "_clean" and save each of them
# as <name>.rds in data/interim/cleaned_datasets
clean_names <- ls(pattern = "_clean$")

walk(clean_names, ~ write_rds(get(.x), file.path("data/interim/cleaned_datasets", paste0(.x, ".rds"))))

# Save the crisis data sets
write_rds(x = crises_merged, file = "data/interim/cleaned_datasets/crises_merged.rds")
write_rds(x = crisis_start, file = "data/interim/cleaned_datasets/crisis_start.rds")
write_rds(x = crisis_years, file = "data/interim/cleaned_datasets/crisis_years.rds")

message("Step 1a: Cleaned data saved to data/interim/cleaned_datasets")
