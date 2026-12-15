## Fishery-independent data

###############################################################################
# Setup
###############################################################################
#### Load packages
library(nwfscSurvey)
library(pacfintools)
library(here)
library(readr)
#########################################################
#fleet structure

fleet_wcgbts <- 4
fleet_tri <- 5

dir_comps_wcgbts <- here::here("data/data_processed/survey_comps/wcgbts")
dir_comps_wcgbts_raw <- here::here("data/data_processed/survey_comps/wcgbts/raw")
dir_comps_wcgbts_expanded <- here::here("data/data_processed/survey_comps/wcgbts/expanded")

dir_comps_tri <- here::here("data/data_processed/survey_comps/triennial")
dir_comps_tri_early <- here::here("data/data_processed/survey_comps/triennial/early")
dir_comps_tri_late <- here::here("data/data_processed/survey_comps/triennial/late")

##########################################################

#### Pull fresh data, or load existing data from your local data-raw dir?
pull_fresh <- FALSE

#### Helper objects - Some holdover from 2021 script but keeping here.
#Can clean up later
text_40degrees10minutes <- "40\u00B010"
info_season <- 7
maxsurveydepth <- c(400, 350)
strata_lat <- c("WA-OR" = 46.0, "Conception" = 34.5)
breaks_lat <- c(
  "CAN-US" = 49.0,
  "40-10" = round(40 + 10 / 60, 6),
  "US-MX" = 32.0
)
distributions <- c("gamma", "lognormal", "compound")
nscutoff <- 3813.86734
scalemt <- 2 * 2 / 1000 # 2 x 2 km grid and converted from kg to tonnes
#data(SA3, package = "nwfscDeltaGLM") # this pkg is archived as of 2023

# Globally set whether you want composition data formatted for a stock synthesis 2-sex model
# Acts the same way as in nwfscSurvey; if FALSE, comps will be formatted for a single-sex model.
two_sex_comps_choice <- TRUE

#Bins for biological data
#some length is in mm, will have to convert
length_bins_wcgbts <- seq(8, 72, by = 2) #min and max of bio.WCGBTS$Length_cm
#age_bins_wcgbts <- seq(0, 67, by = 1) 

length_bins_tri <- seq(10, 66, by = 2) #min and max of bio.Triennial$length_data$Length_cm
#age_bins_tri 

###############################################################################
# Survey data
###############################################################################

load(file.path(
    "data",
    "data_processed",
    "survey_comps",
    "catch_redbanded rockfish_Triennial_2026-12-09.rdata"
  ))
catch.Triennial <- x

load(file.path(
    "data",
    "data_processed",
    "survey_comps",
    "catch_redbanded rockfish_NWFSC.Combo_2026-12-09.rdata"
  ))
catch.WCGBTS <- x

load(file.path(
    "data",
    "data_processed",
    "survey_comps",
    "bio_redbanded rockfish_Triennial_2026-12-09.rdata"
  ))
bio.Triennial <- x

load(file.path(
    "data",
    "data_processed",
    "survey_comps",
    "bio_redbanded rockfish_NWFSC.Combo_2026-12-09.rdata"
  ))
bio.WCGBTS <- x

  #### Catch data ##############################################################
  # Triennial catch data -------------------------------------------------------
  catch.Triennial <- nwfscSurvey::pull_catch(
    common_name = "redbanded rockfish",
#    years = c(1980, 2004),
    survey = "Triennial",
    dir = here::here("data/data_processed/survey_comps"
  ))

  # WCGBTS catch data ----------------------------------------------------------
  catch.WCGBTS <- nwfscSurvey::pull_catch(
    common_name = "redbanded rockfish",
    survey = "NWFSC.Combo",
    dir = here::here("data/data_processed/survey_comps"
    ))

  #### Bio data ##################################################################
  # Triennial bio data -----------------------------------------------------------
  bio.Triennial <- nwfscSurvey::pull_bio(
    common_name = "redbanded rockfish",
    survey = "Triennial",
#    years = c(1980, 2004),
    dir = here::here("data/data_processed/survey_comps"),
    standard_filtering = TRUE
  )

  # WCGBTS bio data ---------------------------------------------------------------
  bio.WCGBTS <- nwfscSurvey::pull_bio(
    common_name = "redbanded rockfish",
    survey = "NWFSC.Combo",
#    years = c(2003, 2026),
    dir = here::here("data/data_processed/survey_comps"),
    standard_filtering = TRUE
  )

#/ data download

###############################################################################
# Strata for index calculation and length/age comps ---------------------------
###############################################################################
# New suggested strata for 2027
# From north to south: *_wa, *_n, *_pc, *_s. The first two are 'north' and the latter two are 'south':
strata_wcgbts <- nwfscSurvey::create_strata(
  names = c(
    "shallow",
    "deep"
  ),
  depths_shallow = c(55, 183),
  depths_deep = c(183, 400),
  lats_south = c(32, 32),
  lats_north = c(49, 49)
)

# Split triennial survey into an "early" and a "late" period. 
strata_triennial_early <- nwfscSurvey::create_strata(
  names = c(
    "shallow",
    "deep"
  ),
  depths_shallow = c(55, 183),
  depths_deep = c(183, 350), # depth difference
  lats_south = c(37, 37),
  lats_north = c(49, 49)
)

strata_triennial_late <- nwfscSurvey::create_strata(
  names = c(
    "shallow",
    "deep"
  ),
  depths_shallow = c(55, 183),
  depths_deep = c(183, 400), # depth difference
  lats_south = c(32, 32),
  lats_north = c(49, 49)
)

strata_triennial <- nwfscSurvey::create_strata(
  names = c(
    "shallow",
    "deep"
  ),
  depths_shallow = c(55, 183),
  depths_deep = c(183, 400), # depth difference
  lats_south = c(32, 32),
  lats_north = c(49, 49)
)

# Plot depth by cpue for triennial to assess whether an additional strata would be worthwhile
grDevices::png(
  filename = file.path(
    "data",
    "data_processed",
    "survey_comps",
    "triennial",
    "Triennial_cpueXdepth.png"
  )
)
plot(
  x = catch.Triennial[which(catch.Triennial$cpue_kg_km2 != 0), ]$Depth_m,
  y = log(
    catch.Triennial[which(catch.Triennial$cpue_kg_km2 != 0), ]$cpue_kg_km2
  ),
  xlab = "Depth (m)",
  ylab = expression(Triennial ~ log[e] ~ CPUE ~ (kg %*% km^2))
)
abline(v = 183) #Previous assessments used this. Seems to be a break. Use again.
abline(v = 350, col = "red") #Cut off data
grDevices::dev.off()


grDevices::png(
  filename = file.path(
    "data",
    "data_processed",
    "survey_comps",
    "triennial",
    "Triennial_cpueXlatitude.png"
  )
)
par(mfrow = c(2, 1))
plot(
  x = catch.Triennial[
    which(catch.Triennial$cpue_kg_km2 != 0 & catch.Triennial$Year < 1989),
  ]$Latitude_dd,
  y = log(
    catch.Triennial[
      which(catch.Triennial$cpue_kg_km2 != 0 & catch.Triennial$Year < 1989),
    ]$cpue_kg_km2
  ),
  xlab = "Latitude (dd)",
  ylab = expression(Triennial ~ log[e] ~ CPUE ~ (kg %*% km^2)),
  xlim = c(34, 48.5),
  main = "Triennial early (1980-1986)"
)
abline(v = 37, col = 'red')

plot(
  x = catch.Triennial[
    which(catch.Triennial$cpue_kg_km2 != 0 & catch.Triennial$Year >= 1989),
  ]$Latitude_dd,
  y = log(
    catch.Triennial[
      which(catch.Triennial$cpue_kg_km2 != 0 & catch.Triennial$Year >= 1989),
    ]$cpue_kg_km2
  ),
  xlab = "Latitude (dd)",
  ylab = expression(Triennial ~ log[e] ~ CPUE ~ (kg %*% km^2)),
  xlim = c(34, 48.5),
  main = "Triennial late (1989-2004)"
)
abline(v = 34.5, col = 'red')
grDevices::dev.off()

###############################################################################
# Length and age comps --------------------------------------------------------
###############################################################################
#1. Need to redefine depth strata and latitude strata (right now WCGBTS and Triennial specific). DONE
#2. Need to define length bins (currently set to min/max of each dataset with binsize of 2). DONE
#3. Will need to specify survey timing (month 7), sex (currently 3 and 0), fleet number (triennial = 6, WCGBTS = 7) DONE
#4. For CAAL, nwfscSurvey functions dont do unsexed. Do we ignore unsexed? Yes DONE
#5. For CAAL can do expanded comps, but Im not doing (not standard to do so). Do we want to use expanded CAAL? No DONE
#6. Combine unsexed into sexed, using minimum sizes below which to assume 50:50 sex ratio based on L-A and L-W relationships

# Strata are defined above. get_raw_comps() function now does age and length comps.

# Raw length comps
#WCGBTS
wcgbts_raw_comps <- nwfscSurvey::get_raw_comps(
  data = bio.WCGBTS,
  comp_bins = length_bins_wcgbts,
  comp_column_name = "Length_cm",
  input_n_method = "stewart_hamel",
  two_sex_comps = TRUE,
  month = 7,
  fleet = fleet_wcgbts,
  dir = dir_comps_wcgbts_raw,
  verbose = FALSE
)

nwfscSurvey::plot_comps(
  data = wcgbts_raw_comps$sexed,
  dir = dir_comps_wcgbts_raw
)

nwfscSurvey::plot_comps(
  data = wcgbts_raw_comps$unsexed,
  dir = dir_comps_wcgbts_raw
)

wcgbts_expanded_comps <- nwfscSurvey::get_expanded_comps(
  bio_data = bio.WCGBTS,
  catch_data = catch.WCGBTS,
  comp_bins = length_bins_wcgbts,
  comp_column_name = "Length_cm",
  input_n_method = "stewart_hamel",
  two_sex_comps = TRUE,
  month = 7,
  fleet = fleet_wcgbts,
  strata = strata_wcgbts,
  dir = dir_comps_wcgbts_expanded,
  verbose = FALSE
)

nwfscSurvey::plot_comps(
  data = wcgbts_expanded_comps$sexed,
  dir = dir_comps_wcgbts_expanded
)

nwfscSurvey::plot_comps(
  data = wcgbts_expanded_comps$unsexed,
  dir = dir_comps_wcgbts_expanded
)

#Triennial
bio_tri_early <- bio.Triennial$length_data[bio.Triennial$length_data$Year <= 1986, ]
bio_tri_late <- bio.Triennial$length_data[bio.Triennial$length_data$Year >= 1989, ]

catch_tri_early <- catch.Triennial[catch.Triennial$Year <= 1986, ]
catch_tri_late <- catch.Triennial[catch.Triennial$Year >= 1989, ]

# Expand early tri comps using early tri strata
tri_early_expanded_comps <- nwfscSurvey::get_expanded_comps(
    bio_data = bio_tri_early,
    catch_data = catch_tri_early,
    comp_bins = length_bins_tri,
    comp_column_name = "Length_cm",
    input_n_method = "stewart_hamel",
    two_sex_comps = TRUE,
    month = 7,
    fleet = fleet_tri,
    strata = strata_triennial_early,
    dir = dir_comps_tri_early,
    verbose = FALSE
  )

# Expand early tri comps using early tri strata
tri_late_expanded_comps <- nwfscSurvey::get_expanded_comps(
    bio_data = bio_tri_late,
    catch_data = catch_tri_late,
    comp_bins = length_bins_tri,
    comp_column_name = "Length_cm",
    input_n_method = "stewart_hamel",
    two_sex_comps = TRUE,
    month = 7,
    fleet = fleet_tri,
    strata = strata_triennial_late,
    dir = dir_comps_tri_late, 
    verbose = FALSE
  )

tri_early_late_expanded_comps <- list(
  sexed = rbind(tri_early_expanded_comps$sexed, tri_late_expanded_comps$sexed),
  unsexed = rbind(tri_early_expanded_comps$unsexed, tri_late_expanded_comps$unsexed)
)
#save these files
write_csv(tri_early_late_expanded_comps$sexed, file = here::here("data/data_processed/survey_comps/triennial/tri_combined_sexed.csv"))
write_csv(tri_early_late_expanded_comps$unsexed, file = here::here("data/data_processed/survey_comps/triennial/tri_combined_unsexed.csv"))
#missing sample sizes csv

tri_expanded_comps <- nwfscSurvey::get_expanded_comps(
  bio_data = bio.Triennial$length_data,
  catch_data = catch.Triennial,
  comp_bins = length_bins_tri,
  comp_column_name = "Length_cm",
  input_n_method = "stewart_hamel",
  two_sex_comps = TRUE,
  month = 7,
  fleet = fleet_tri,
  strata = strata_triennial,
  dir = dir_comps_tri,
  verbose = FALSE
)

###############################################################################
# Exploratory figures ---------------------------------------------------------
###############################################################################

# CPUE vs depth ---------------------------------------------------------------
# * Triennial
nwfscSurvey::plot_cpue(
  data = catch.Triennial,
  dir = dir_comps_tri
)

# * WCGBTS
nwfscSurvey::plot_cpue(
  data = catch.WCGBTS,
  dir = dir_comps_wcgbts
)

# CPUE maps ---------------------------------------------------------------------
# * Triennial
nwfscSurvey::plot_cpue_map(
  data = catch.Triennial,
  dir = dir_comps_tri,
  main = "Triennial"
)

# * WCGBTS
nwfscSurvey::plot_cpue_map(
  data = catch.WCGBTS,
  dir = dir_comps_wcgbts,
  main = "WCGBTS"
)

# Bio patterns -------------------------------------------------------------------

# * WCGBTS
# Length
#note: 2018, Redbanded observed at deeper depths - are these true observations?
nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS,
  col_name = "Length_cm",
  dir = dir_comps_wcgbts
)

nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS[
    bio.WCGBTS$Depth_m < 400,
  ],
  col_name = "Length_cm",
  dir = dir_comps_wcgbts
)

# Age
nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS[
    bio.WCGBTS$Depth_m < 400,
  ],
  col_name = "Age",
  dir = dir_comps_wcgbts
)

nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS,
  col_name = "Age",
  dir = dir_comps_wcgbts
)

# * Triennial
# Length
nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$length_data,
  col_name = "Length_cm",
  dir = dir_comps_tri
)

nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$length_data[
    bio.Triennial$length_data$Depth_m < 350,
  ],
  col_name = "Length_cm",
  dir = dir_comps_tri
)

# Age
nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$age_data,
  col_name = "Age",
  dir = dir_comps_tri
)

nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$age_data[
      bio.Triennial$age_data$Depth_m < 350,
  ],
  col_name = "Age",
  dir = dir_comps_tri
)


# Length_age plots -------------------------------------------------------------
# * WCGBTS
nwfscSurvey::plot_length_age(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Depth_m < 400
    ),
  ],
  two_sex = FALSE,
  dir = dir_comps_wcgbts
)

# * Triennial
nwfscSurvey::plot_length_age(
  data = bio.Triennial$age_data[
    which(
        bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  two_sex = FALSE,
  dir = dir_comps_tri
)

# Sex ratio plots -------------------------------------------------------------
# * WCGBTS
# * WCGBTS
nwfscSurvey::plot_sex_ratio(
  data = bio.WCGBTS,
  dir = dir_comps_wcgbts,
  main = "WCGBTS"
)

nwfscSurvey::plot_sex_ratio(
  data = bio.WCGBTS[
    which(
     bio.WCGBTS$Depth_m < 400
    ),
  ],
  dir = dir_comps_wcgbts,
  main = "WCGBTS"
)

# * Triennial
nwfscSurvey::plot_sex_ratio(
  data = bio.Triennial$length_data,
  dir = dir_comps_tri,
  main = "Triennial"
)

nwfscSurvey::plot_sex_ratio(
  data = bio.Triennial$length_data[
    which(
      bio.Triennial$length_data$Depth_m < 350
    ),
  ],
  dir = dir_comps_tri,
  main = "Triennial"
)

# Var length at age plots -------------------------------------------------------
# * WCGBTS
nwfscSurvey::plot_var_length_at_age(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Depth_m < 400
    ),
  ],
  age_bins = age_bins_wcgbts,
  dir = dir_comps_wcgbts,
  main = "WCGBTS"
)

# * Triennial
nwfscSurvey::plot_var_length_at_age(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  age_bins = age_bins_tri,
  dir = dir_comps_tri,
  main = "Triennial"
)

# Weight length plots -------------------------------------------------------
# * WCGBTS
nwfscSurvey::plot_weight_length(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Depth_m < 400
    ),
  ],
  dir = dir_comps_wcgbts,
  add_save_name = "WCGBTS"
)

# * Triennial (weights are recorded in age_data)
nwfscSurvey::plot_weight_length(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  dir = dir_comps_tri,
  add_save_name = "Triennial"
)


###############################################################
#length freq plots and comparisons
wcgbts_length_comps_expanded_f <- read_csv(here::here("data/data_processed/survey_comps/wcgbts/expanded/length_cm_sexed_expanded_8_72_redbanded_rockfish_groundfish_slope_and_shelf_combination_survey.csv")) |>
  mutate(type = "survey") |>
  mutate(sex = "female") |>
  mutate(fleet = "wcgbts") |>
  dplyr::select(year, type, sex, fleet, `f8`:`f72`) |>
  tidyr::pivot_longer(cols = c(-year, -type, -sex, -fleet), names_to = "length", values_to = "freq") |>
  dplyr::mutate(length = gsub("f", "", length)) |>
  dplyr::group_by(year) |>
  dplyr::mutate(
    freq = freq / sum(freq),
    length = as.numeric(length)
  )

wcgbts_length_comps_expanded_m <- read_csv(here::here("data/data_processed/survey_comps/wcgbts/expanded/length_cm_sexed_expanded_8_72_redbanded_rockfish_groundfish_slope_and_shelf_combination_survey.csv")) |>
  mutate(type = "survey") |>
  mutate(sex = "male") |>
  mutate(fleet = "wcgbts") |>
  dplyr::select(year, type, sex, fleet, `m8`:`m72`) |>
  tidyr::pivot_longer(cols = c(-year, -type, -sex, -fleet), names_to = "length", values_to = "freq") |>
  dplyr::mutate(length = gsub("m", "", length)) |>
  dplyr::group_by(year) |>
  dplyr::mutate(
    freq = freq / sum(freq),
    length = as.numeric(length)
  )

wcgbts_length_comps_combined <- rbind(wcgbts_length_comps_expanded_f, wcgbts_length_comps_expanded_m) |>
  dplyr::group_by(year, type, fleet, length) %>%
  dplyr::summarise(freq_combined = mean(freq, na.rm = TRUE))

wcgbts_length_comps_combined <- wcgbts_length_comps_combined %>%
  dplyr::rename(freq = freq_combined)

plot_wcgbts_length_comps_combined <- wcgbts_length_comps_combined |>
  dplyr::filter(freq > 0)
p_wcgbts_combined <- 
  ggplot2::ggplot(plot_wcgbts_length_comps_combined, aes(x = year, y = length, col = fleet, size = freq)) +
  ggplot2::geom_point(position = position_dodge(1))+
  ggplot2::theme_bw()
##########################################################
#tri
tri_length_comps_expanded_f <- read_csv(here::here("data/data_processed/survey_comps/triennial/length_cm_sexed_expanded_10_66_redbanded_rockfish_groundfish_triennial_shelf_survey.csv")) |>
  mutate(type = "survey") |>
  mutate(sex = "female") |>
  mutate(fleet = "triennial") |>
  dplyr::select(year, type, sex, fleet, `f10`:`f66`) |>
  tidyr::pivot_longer(cols = c(-year, -type, -sex, -fleet), names_to = "length", values_to = "freq") |>
  dplyr::mutate(length = gsub("f", "", length)) |>
  dplyr::group_by(year) |>
  dplyr::mutate(
    freq = freq / sum(freq),
    length = as.numeric(length)
  )

tri_length_comps_expanded_m <- read_csv(here::here("data/data_processed/survey_comps/triennial/length_cm_sexed_expanded_10_66_redbanded_rockfish_groundfish_triennial_shelf_survey.csv")) |>
  mutate(type = "survey") |>
  mutate(sex = "male") |>
  mutate(fleet = "triennial") |>
  dplyr::select(year, type, sex, fleet, `m10`:`m66`) |>
  tidyr::pivot_longer(cols = c(-year, -type, -sex, -fleet), names_to = "length", values_to = "freq") |>
  dplyr::mutate(length = gsub("m", "", length)) |>
  dplyr::group_by(year) |>
  dplyr::mutate(
    freq = freq / sum(freq),
    length = as.numeric(length)
  )

tri_length_comps_combined <- rbind(tri_length_comps_expanded_f, tri_length_comps_expanded_m) |>
  dplyr::group_by(year, type, fleet, length) %>%
  dplyr::summarise(freq_combined = mean(freq, na.rm = TRUE))

tri_length_comps_combined <- tri_length_comps_combined %>%
  dplyr::rename(freq = freq_combined)

plot_tri_length_comps_combined <- tri_length_comps_combined |>
  dplyr::filter(freq > 0)
p_tri_combined <- 
  ggplot2::ggplot(plot_tri_length_comps_combined, aes(x = year, y = length, col = fleet, size = freq)) +
  ggplot2::geom_point(position = position_dodge(1))+
  ggplot2::theme_bw()

plot_survey_comps <- rbind(wcgbts_length_comps_combined, tri_length_comps_combined) |>
  dplyr::filter(freq > 0)
p_survey_comps <- 
  ggplot2::ggplot(plot_survey_comps, aes(x = year, y = length, col = fleet, size = freq)) +
  ggplot2::geom_point(position = position_dodge(0.5)) +
  theme_bw()

#wcgbts vs commercial trawl

com_length_comps_expanded_f <- read_csv(here::here("data/data_processed/com_length_age_comps/data-commercial-comps-lengths-catch-expanded.csv")) |>
  mutate(type = "landings") |>
  mutate(sex = "female") |>
  dplyr::select(year, type, sex, fleet, `f14`:`f78`) |>
  tidyr::pivot_longer(cols = c(-year, -type, -sex, -fleet), names_to = "length", values_to = "freq") |>
  dplyr::mutate(length = gsub("f", "", length)) |>
  dplyr::group_by(year) |>
  dplyr::mutate(
    freq = freq / sum(freq),
    length = as.numeric(length)
  )

com_length_comps_expanded_m <- read_csv(here::here("data/data_processed/com_length_age_comps/data-commercial-comps-lengths-catch-expanded.csv")) |>
  mutate(type = "landings") |>
  mutate(sex = "male") |>
  dplyr::select(year, type, sex, fleet, `m14`:`m78`) |>
  tidyr::pivot_longer(cols = c(-year, -type, -sex, -fleet), names_to = "length", values_to = "freq") |>
  dplyr::mutate(length = gsub("m", "", length)) |>
  dplyr::group_by(year) |>
  dplyr::mutate(
    freq = freq / sum(freq),
    length = as.numeric(length)
  )

com_length_comps_combined <- rbind(com_length_comps_expanded_f, com_length_comps_expanded_m) |>
  dplyr::group_by(year, type, fleet, length) %>%
  dplyr::summarise(freq_combined = mean(freq, na.rm = TRUE))

com_length_comps_combined <- com_length_comps_combined %>%
  dplyr::rename(freq = freq_combined)

plot_com_landing_TWL <- com_length_comps_combined |>
  dplyr::filter(fleet == "TWL")

plot_com_TWL_wcgbts_comps <- rbind(plot_com_landing_TWL, wcgbts_length_comps_combined) |>
  dplyr::filter(freq > 0)
p_com_TWL_wcgbts_comps <- 
  ggplot2::ggplot(plot_com_TWL_wcgbts_comps, aes(x = year, y = length, col = fleet, size = freq)) +
  ggplot2::geom_point(position = position_dodge(1)) +
  theme_bw()
