# This script runs the complete analysis from raw data to final tables and figures.
# Run from the project root (open Predicting_Banking_Crises.Rproj first). 
# Execute the code exactly in the given order: 01a -> 01b -> 01c -> 02 -> 03

source("scripts/01a_clean_data.R")
source("scripts/01b_construct_indicators.R")
source("scripts/01c_create_panel.R")
source("scripts/02_descriptive_analysis.R")
source("scripts/03_estimation_and_prediction.R")