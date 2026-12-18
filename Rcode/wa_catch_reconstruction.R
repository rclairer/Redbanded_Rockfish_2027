###############################
#                             #
#            RDBD             #
#   WA Catch Reconstruction   #
#                             #
###############################

setwd("C:/Users/Prif1477/Documents/Assessments/2027/Redbanded")

# load libraries
library(dplyr)
library(tidyr)

# load data
PacFIN_FT_WA <- load("PacFIN_FT_WA_RDBD.RData")
catch_reconstruction <- read.csv("Redbanded_Catch_Reconstruction.csv")

# Helper function to map the fleets across both datasets (Catch Reconstruction and PacFIN_FT_WA)
map_fleet <- function(fleet) {
  fleet|>
    mutate(Fleet = case_when(GearGroup %in% c("HKL", "JIG") ~ "HKL", GearGroup == "TWL" ~ "TWL", GearGroup == "POT" ~ "POT"))|>
    filter(!is.na(Fleet))
}

# Summarizing the "Existing PacFIN" composition type in catch_reconstruction for the period 1981-2000
catch_recon_81_00 <- catch_reconstruction|>
  filter(CompositionType == "Existing PacFIN")|>
  filter(Year >= 1981 & Year <= 2000)|>
  map_fleet()|>
  group_by(Year, Fleet)|>
  summarise(catch_recon_lbs = sum(SpeciesPounds, na.rm = TRUE), .groups = "drop")

# Summarizing the PacFIN_FT_WA dataset for 1981-2000
pacfin_wa_81_00 <- PacFIN_FT_WA|>
  filter(LANDING_YEAR >= 1981 & LANDING_YEAR <= 2000)|>
  rename(GearGroup = PACFIN_GROUP_GEAR_CODE, Year = LANDING_YEAR)|>
  map_fleet()|>
  group_by(Year, Fleet)|>
  summarise(pacfin_lbs = sum(ROUND_WEIGHT_LBS, na.rm = TRUE), .groups = "drop")

# Comparing and extracting only positive differences (i.e., where PacFIN_FT > catch_reconstruction)
discrepancy <- full_join(catch_recon_81_00, pacfin_wa_81_00, by = c("Year", "Fleet"))|>
  mutate(catch_recon_lbs = ifelse(is.na(catch_recon_lbs), 0, catch_recon_lbs), pacfin_lbs = ifelse(is.na(pacfin_lbs), 0, pacfin_lbs),
  	diff_lbs = pacfin_lbs - catch_recon_lbs, add_lbs = pmax(0, diff_lbs)) 

# Inspecting the discrepancies before adding them up
discrepancy|>
  filter(diff_lbs > 0.01)|>
  print(n = 102)

# Summarizing all of the catch reconstruction after adding the discrepancies
updated_catch_reconstruction <- catch_reconstruction|>
  map_fleet()|>
  filter(Year <= 2000)|>
  group_by(Year, Fleet)|>
  summarise(species_lbs = sum(SpeciesPounds, na.rm = TRUE), .groups = "drop")|>
  full_join(discrepancy, by = c("Year", "Fleet"))|>
  mutate(species_lbs = ifelse(is.na(species_lbs), 0, species_lbs),
    Fleet = factor(Fleet, levels = c("HKL", "TWL", "POT")), add_lbs = ifelse(is.na(add_lbs), 0, add_lbs),
    lbs = species_lbs + add_lbs, mt = lbs * 0.000453592)|>
  select(Year, Fleet, lbs, mt)|>
  pivot_wider(names_from = Fleet, values_from = c(lbs, mt), names_glue = "{Fleet}_{.value}", names_expand = TRUE, values_fill = 0)|>
  select(Year, HKL_lbs, TWL_lbs, POT_lbs, HKL_mt, TWL_mt, POT_mt)|>
  arrange(Year)


print(updated_catch_reconstruction, n = 85)


  