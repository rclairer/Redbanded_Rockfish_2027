## Fishery-independent data

###############################################################################
# Setup
###############################################################################
#### Load packages
library(nwfscSurvey)
library(pacfintools)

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

if (!pull_fresh) {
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
}

if (pull_fresh) {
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

} #/ data download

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
  fleet = 4,
  dir = here::here("data/data_processed/survey_comps"),
  verbose = FALSE
)

nwfscSurvey::plot_comps(
  data = wcgbts_raw_comps$sexed,
  dir = here::here("data/data_processed/survey_comps")
)

nwfscSurvey::plot_comps(
  data = wcgbts_raw_comps$unsexed,
  dir = here::here("data/data_processed/survey_comps")
)

wcgbts_expanded_comps <- nwfscSurvey::get_expanded_comps(
  bio_data = bio.WCGBTS,
  catch_data = catch.WCGBTS,
  comp_bins = length_bins_wcgbts,
  comp_column_name = "Length_cm",
  input_n_method = "stewart_hamel",
  two_sex_comps = TRUE,
  month = 7,
  fleet = 4,
  strata = strata_wcgbts,
  dir = here::here("data/data_processed/survey_comps"),
  verbose = FALSE
)

#rewrites previous plots
nwfscSurvey::plot_comps(
  data = wcgbts_expanded_comps$sexed,
  dir = here::here("data/data_processed/survey_comps")
)

#rewrites previous plots
nwfscSurvey::plot_comps(
  data = wcgbts_expanded_comps$unsexed,
  dir = here::here("data/data_processed/survey_comps")
)

#Trinnial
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
    fleet = 5,
    strata = strata_triennial_early,
    dir = here::here("data/data_processed/survey_comps"),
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
    fleet = 5,
    strata = strata_triennial_late,
    dir = here::here("data/data_processed/survey_comps"), #currently rewrites other files
    verbose = FALSE
  )

tri_early_late_expanded_comps <- list(
  sexed = rbind(tri_early_expanded_comps$sexed, tri_late_expanded_comps$sexed),
  unsexed = rbind(tri_early_expanded_comps$unsexed, tri_late_expanded_comps$unsexed)
)

tri_expanded_comps <- nwfscSurvey::get_expanded_comps(
  bio_data = bio.Triennial$length_data,
  catch_data = catch.Triennial,
  comp_bins = length_bins_tri,
  comp_column_name = "Length_cm",
  input_n_method = "stewart_hamel",
  two_sex_comps = TRUE,
  month = 7,
  fleet = 5,
  strata = strata_triennial,
  dir = here::here("data/data_processed/survey_comps"), #currently rewrites other files
  verbose = FALSE
)

###############################################################################
# Exploratory figures ---------------------------------------------------------
###############################################################################
# save to base_dir = "data_output/NOAA surveys"

# CPUE vs depth ---------------------------------------------------------------
# North
# * Triennial
nwfscSurvey::plot_cpue(
  data = catch.Triennial[catch.Triennial$Latitude_dd >= breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys"
)

f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^cpue_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_Triennial_", basename(f)))
)

# * WCGBTS
nwfscSurvey::plot_cpue(
  data = catch.WCGBTS[catch.WCGBTS$Latitude_dd >= breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys"
)
# rename files with north_WCGBTS prefix:
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^cpue_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_WCGBTS_", basename(f)))
)

# South
# * Triennial
nwfscSurvey::plot_cpue(
  data = catch.Triennial[catch.Triennial$Latitude_dd < breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^cpue_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_Triennial_", basename(f)))
)

# * WCGBTS
nwfscSurvey::plot_cpue(
  data = catch.WCGBTS[catch.WCGBTS$Latitude_dd < breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^cpue_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_WCGBTS_", basename(f)))
)

# CPUE maps ---------------------------------------------------------------------
# --------------------------------- NORTH --------------------------------------
# * Triennial
nwfscSurvey::plot_cpue_map(
  data = catch.Triennial[catch.Triennial$Latitude_dd >= breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys",
  main = "north_Triennial"
)

# * WCGBTS
nwfscSurvey::plot_cpue_map(
  data = catch.WCGBTS[catch.WCGBTS$Latitude_dd >= breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys",
  main = "north_WCGBTS"
)

# --------------------------------- SOUTH --------------------------------------
# * Triennial
nwfscSurvey::plot_cpue_map(
  data = catch.Triennial[catch.Triennial$Latitude_dd < breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys",
  main = "south_Triennial"
)

# * WCGBTS
nwfscSurvey::plot_cpue_map(
  data = catch.WCGBTS[catch.WCGBTS$Latitude_dd < breaks_lat["40-10"], ],
  dir = "data_output/NOAA surveys",
  main = "south_WCGBTS"
)


# Bio patterns -------------------------------------------------------------------
# --------------------------------- NORTH --------------------------------------

# * WCGBTS
# Length
nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS[
    bio.WCGBTS$Latitude_dd >= breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400,
  ],
  col_name = "Length_cm",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Length_cm_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_WCGBTS_", basename(f)))
)

# Age
nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS[
    bio.WCGBTS$Latitude_dd >= breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400,
  ],
  col_name = "Age",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Age_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_WCGBTS_", basename(f)))
)

# * Triennial
# Length
nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$length_data[
    bio.Triennial$length_data$Latitude_dd >= breaks_lat["40-10"] &
      bio.Triennial$length_data$Depth_m < 350,
  ],
  col_name = "Length_cm",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Length_cm_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_Triennial_", basename(f)))
)

# Age
nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$age_data[
    bio.Triennial$age_data$Latitude_dd >= breaks_lat["40-10"] &
      bio.Triennial$age_data$Depth_m < 350,
  ],
  col_name = "Age",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Age_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_Triennial_", basename(f)))
)

# No hook and line survey info for north.

# --------------------------------- SOUTH --------------------------------------

# * WCGBTS
# * * Length
nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS[
    bio.WCGBTS$Latitude_dd < breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400,
  ],
  col_name = "Length_cm",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Length_cm_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_WCGBTS_", basename(f)))
)

# * * Age
nwfscSurvey::plot_bio_patterns(
  data = bio.WCGBTS[
    bio.WCGBTS$Latitude_dd < breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400,
  ],
  col_name = "Age",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Age_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_WCGBTS_", basename(f)))
)

# * Triennial
# * * Length
nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$length_data[
    bio.Triennial$length_data$Latitude_dd < breaks_lat["40-10"] &
      bio.Triennial$length_data$Depth_m < 350,
  ],
  col_name = "Length_cm",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Length_cm_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_Triennial_", basename(f)))
)

# * * Age
nwfscSurvey::plot_bio_patterns(
  data = bio.Triennial$age_data[
    bio.Triennial$age_data$Latitude_dd < breaks_lat["40-10"] &
      bio.Triennial$age_data$Depth_m < 350,
  ],
  col_name = "Age",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Age_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_Triennial_", basename(f)))
)

# * Hook and Line (south only)
# * * Length
nwfscSurvey::plot_bio_patterns(
  data = bio.HKL$bio_data[
    which(
      bio.HKL$bio_data$Latitude_dd < breaks_lat["40-10"] &
        bio.HKL$bio_data$Depth_m < 400
    ),
  ],
  col_name = "Length_cm",
  dir = "data_output/NOAA surveys"
)

f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Length_cm_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_HKL_", basename(f)))
)

# * * Age
nwfscSurvey::plot_bio_patterns(
  data = bio.HKL$bio_data[which(
      bio.HKL$bio_data$Latitude_dd < breaks_lat["40-10"] &
      bio.HKL$bio_data$Depth_m < 400 &
      !is.na(bio.HKL$bio_data$age)
  ),
  ],
  col_name = "Age",
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^Age_by_",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_HKL_", basename(f)))
)

# Length_age plots -------------------------------------------------------------
# --------------------------------- NORTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_length_age(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd >= breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  two_sex = FALSE,
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^length_at_age",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_WCGBTS_", basename(f)))
)

# * Triennial
nwfscSurvey::plot_length_age(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Latitude_dd >= breaks_lat["40-10"] &
        bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  two_sex = FALSE,
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^length_at_age",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("north_Triennial_", basename(f)))
)


# --------------------------------- SOUTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_length_age(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd < breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  two_sex = FALSE,
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^length_at_age",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_WCGBTS_", basename(f)))
)

# * Triennial
nwfscSurvey::plot_length_age(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Latitude_dd < breaks_lat["40-10"] &
        bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  two_sex = FALSE,
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^length_at_age",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_Triennial_", basename(f)))
)


# * Hook and line
nwfscSurvey::plot_length_age(
  data = bio.HKL$bio_data[
    which(
      bio.HKL$bio_data$Latitude_dd < breaks_lat["40-10"] &
        bio.HKL$bio_data$Depth_m < 400
    ),
  ],
  two_sex = FALSE,
  dir = "data_output/NOAA surveys"
)
f <- list.files(
  "data_output/NOAA surveys",
  pattern = "^length_at_age",
  full.names = TRUE
)
file.rename(
  f,
  file.path("data_output/NOAA surveys", paste0("south_HKL_", basename(f)))
)

# Sex ratio plots -------------------------------------------------------------
# --------------------------------- NORTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_sex_ratio(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd >= breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  dir = "data_output/NOAA surveys",
  main = "north_WCGBTS"
)

# * Triennial
nwfscSurvey::plot_sex_ratio(
  data = bio.Triennial$length_data[
    which(
      bio.Triennial$length_data$Latitude_dd >= breaks_lat["40-10"] &
        bio.Triennial$length_data$Depth_m < 350
    ),
  ],
  dir = "data_output/NOAA surveys",
  main = "north_Triennial"
)

# --------------------------------- SOUTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_sex_ratio(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd < breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  dir = "data_output/NOAA surveys",
  main = "south_WCGBTS"
)


# * Triennial
nwfscSurvey::plot_sex_ratio(
  data = bio.Triennial$length_data[
    which(
      bio.Triennial$length_data$Latitude_dd < breaks_lat["40-10"] &
        bio.Triennial$length_data$Depth_m < 350
    ),
  ],
  dir = "data_output/NOAA surveys",
  main = "south_Triennial"
)

# * Hook and line
nwfscSurvey::plot_sex_ratio(
  data = bio.HKL$bio_data[
    which(
      bio.HKL$bio_data$Latitude_dd < breaks_lat["40-10"] &
        bio.HKL$bio_data$Depth_m < 400
    ),
  ],
  dir = "data_output/NOAA surveys",
  main = "south_HKL"
)

# Var length at age plots -------------------------------------------------------
# --------------------------------- NORTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_var_length_at_age(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd >= breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  age_bins = info_bins$age,
  dir = "data_output/NOAA surveys",
  main = "north_WCGBTS"
)

# * Triennial
nwfscSurvey::plot_var_length_at_age(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Latitude_dd >= breaks_lat["40-10"] &
        bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  age_bins = info_bins$age,
  dir = "data_output/NOAA surveys",
  main = "north_Triennial"
)

# --------------------------------- SOUTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_var_length_at_age(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd < breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  age_bins = info_bins$age,
  dir = "data_output/NOAA surveys",
  main = "south_WCGBTS"
)

# * Triennial
nwfscSurvey::plot_var_length_at_age(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Latitude_dd < breaks_lat["40-10"] &
        bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  age_bins = info_bins$age,
  dir = "data_output/NOAA surveys",
  main = "south_Triennial"
)

# * Hook and line
nwfscSurvey::plot_var_length_at_age(
  data = bio.HKL$bio_data[
    which(
      bio.HKL$bio_data$Latitude_dd < breaks_lat["40-10"] &
        bio.HKL$bio_data$Depth_m < 400
    ),
  ],
  age_bins = info_bins$age,
  dir = "data_output/NOAA surveys",
  main = "south_HKL"
)

# Weight length plots -------------------------------------------------------
# --------------------------------- NORTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_weight_length(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd >= breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  dir = "data_output/NOAA surveys",
  add_save_name = "north_WCGBTS"
)

# * Triennial (weights are recorded in age_data)
nwfscSurvey::plot_weight_length(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Latitude_dd >= breaks_lat["40-10"] &
        bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  dir = "data_output/NOAA surveys",
  add_save_name = "north_Triennial"
)

# --------------------------------- SOUTH --------------------------------------
# * WCGBTS
nwfscSurvey::plot_weight_length(
  data = bio.WCGBTS[
    which(
      bio.WCGBTS$Latitude_dd < breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400
    ),
  ],
  dir = "data_output/NOAA surveys",
  add_save_name = "south_WCGBTS"
)

# * Triennial (weights are recorded in age_data)
nwfscSurvey::plot_weight_length(
  data = bio.Triennial$age_data[
    which(
      bio.Triennial$age_data$Latitude_dd < breaks_lat["40-10"] &
        bio.Triennial$age_data$Depth_m < 350
    ),
  ],
  dir = "data_output/NOAA surveys",
  add_save_name = "south_Triennial"
)

# * Hook and line
nwfscSurvey::plot_weight_length(
  data = bio.HKL$bio_data[
    which(
      bio.HKL$bio_data$Latitude_dd < breaks_lat["40-10"] &
        bio.HKL$bio_data$Depth_m < 400
    ),
  ],
  dir = "data_output/NOAA surveys",
  add_save_name = "south_HKL"
)

# Sex ratio STRATA plots -------------------------------------------------------
# --------------------------------- NORTH --------------------------------------
# * WCGBTS
# nwfscSurvey::plot_sex_ratio_strata(data = bio.WCGBTS[
#     which(bio.WCGBTS$Latitude_dd >= breaks_lat["40-10"] & bio.WCGBTS$Depth_m < 400),],
#   strata = strata_wcgbts,
#   comp_column_name = "Age",
#   main = "north_WCGBTS")
