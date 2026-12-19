#remotes::install_github("pfmc-assessments/recfintools")
library(recfintools)

load(here::here("data/data_raw/recfin/RecFIN.REDBANDED.Catch.Recent_CTE501.24.Nov.2026.RData")) 
#CTE501 RECENT CATCH
catch_rec_2000 <- catch_recfin
catch_rec_2000 <- recfintools::clean_catch(data = catch_rec_2000, clean = FALSE)
catch_rec_2000_cleaned <- recfintools::clean_catch(data = catch_rec_2000, clean = TRUE)
#%>%
#  dplyr::mutate(Source = "RecFIN") %>%
#  dplyr::filter(!grepl("CAN|MEX|PUG", WATER_FISHED_COUNTRY_NAME)) 

#years
#2001 through 2026

#rec catch in 2020 was 0

#Summarize by year, state, and mode (even though mode will be combined)
catch_rec_2000_processed_mode <- catch_rec_2000_cleaned |> 
  dplyr::group_by(year, state, mode) |>
  dplyr::summarize("total_mt" = sum(TOTAL_MORTALITY_MT, na.rm = TRUE),
                   "retain_mt" = sum(RETAINED_MT, na.rm = TRUE),
                   "dead_discard_mt" = sum(RELEASED_DEAD_MT, na.rm = TRUE)) |>
  dplyr::mutate(source = "recfin", 
                fleet = paste0(state,"_rec")) |>
  data.frame()

#Summarize by year and state
catch_rec_2000_processed_state <- catch_rec_2000_cleaned |> 
  dplyr::group_by(year, state) |>
  dplyr::summarize("total_mt" = sum(TOTAL_MORTALITY_MT, na.rm = TRUE),
                   "retain_mt" = sum(RETAINED_MT, na.rm = TRUE),
                   "dead_discard_mt" = sum(RELEASED_DEAD_MT, na.rm = TRUE)) |>
  dplyr::mutate(source = "recfin",
                fleet = paste0(state,"_rec")) |>
  data.frame()

plot_rec_recent_catch <- ggplot(catch_rec_2000_processed_state, aes(x = year, y = total_mt, fill = fleet)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "Fleet",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_rec_recent_catch,
  filename = here::here(
    "data","data_processed","rec_catch_recent",
    "rec_catch_recent_byyear_bystate.png"
  ),
  width = 10,
  height = 8
)

#Summarize by year
catch_rec_2000_processed_year <- catch_rec_2000_cleaned |> 
  dplyr::group_by(year) |>
  dplyr::summarize("total_mt" = sum(TOTAL_MORTALITY_MT, na.rm = TRUE),
                   "retain_mt" = sum(RETAINED_MT, na.rm = TRUE),
                   "dead_discard_mt" = sum(RELEASED_DEAD_MT, na.rm = TRUE)) |>
  dplyr::mutate(source = "recfin",
                fleet = "rec") |>
  data.frame()

save(catch_rec_2000_processed_year, file = here::here("data/data_processed/rec_catch_recent/recfin_catch_aggregated.rda"))

####################################################################################
load(here::here("data/data_raw/recfin/RecFIN.REDBANDED.Catch.MRFSS.24.Nov.2026.RData")) 
#CTE008 MRFSS
catch_rec_1980 <- catch_recfin 
catch_rec_1980 <- recfintools::clean_catch(data = catch_rec_1980, clean = FALSE)
catch_rec_1980_cleaned <- recfintools::clean_catch(data = catch_rec_1980, clean = TRUE)
#%>%
#  dplyr::mutate(Source = "RecFIN")

#years
#1980 through 2000 (2004 doesnt have any landings data)
#only CA

#Summarize by year and state
catch_rec_1980_processed_state <- catch_rec_1980_cleaned |> 
  dplyr::group_by(year) |>
  #dplyr::summarize("total_mt" = sum(TOTAL_MORTALITY_MT, na.rm = TRUE), #need to figure out what the column names mean
  #                 "retain_mt" = sum(RETAINED_MT, na.rm = TRUE), #need to figure out what the column names mean
  #                 "dead_discard_mt" = sum(RELEASED_DEAD_MT, na.rm = TRUE)) |> #need to figure out what the column names mean
  dplyr::mutate(source = "recfin",
                fleet = paste0("CA_rec")) |>
  data.frame()


load(here::here("data/data_raw/recfin/RecFIN.REDBANDED.Catch.Hist.24.Nov.2026.RData")) 
#historical catch reconstructions (CTE503, CTE507, CTE508)
catch_rec_historical <- catch_recfin
catch_rec_historical <- recfintools::clean_catch(data = catch_rec_historical, clean = FALSE)
catch_rec_historical_cleaned <- recfintools::clean_catch(data = catch_rec_historical, clean = TRUE)


catch_rec_historical_WA_cleaned <- catch_rec_historical_cleaned$WA
catch_rec_historical_OR_cleaned <- catch_rec_historical_cleaned$OR
catch_rec_historical_CA_cleaned <- catch_rec_historical_cleaned$CA









############################################################################
#rec bio data

#probably not going to use, because rec won't be a separate fleet, so don't need to estimate selectivity
load(here::here("data/data_raw/RecFIN.REDBANDED.BDS.Recent_SD501.24.Nov.2026.RData")) 
#SD501 (length) RECENT LENGTH
bio_rec_recfin_length <- bio_recfin %>%
  dplyr::rename(Year = "RECFIN_YEAR") %>%
  dplyr::mutate(
    AGENCY_WEIGHT_KG = dplyr::case_when(
      grepl("^G", AGENCY_WEIGHT_UNITS) ~ AGENCY_WEIGHT / 1000,
      TRUE ~ AGENCY_WEIGHT,
    ),
    sex = dplyr::case_when(
      RECFIN_SEX_CODE %in% c(2, "F") ~ "F",
      RECFIN_SEX_CODE %in% c(1, "M") ~ "M",
      RECFIN_SEX_CODE %in% c(3, 8, "U") ~ "U"
    )
  ) 

# Mean length to convert numbers to weight
bio_rec_recfin_meanlength <- bio_rec_recfin_length %>%
  dplyr::group_by(STATE_NAME, IS_RETAINED) %>%
  dplyr::summarize(
    mean_length = mean(RECFIN_LENGTH_MM, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "keep"
  )

#currently no age data
load(here::here("data/data_raw/RecFIN.REDBANDED.BDS.Recent_SD506.24.Nov.2026.RData")) 
#SD506 (age) RECENT AGE
bio_rec_recfin_age <- bio_recfin %>%
  dplyr::rename(Year = "SAMPLE_YEAR") %>%
  dplyr::mutate(
    sex = dplyr::case_when(
      RECFIN_SEX_CODE %in% c(2, "F") ~ "F",
      RECFIN_SEX_CODE %in% c(1, "M") ~ "M",
      RECFIN_SEX_CODE %in% c(3, 8, "U") ~ "U"
    )
  ) 

#not going to use, because rec is not a separate fleet
load(here::here("data/data_raw/RecFIN.REDBANDED.BDS.MRFSS_SD517.24.Nov.2026.RData")) 
#SD517 MRFSS
bio_rec_mrfss <- bio_recfin %>%
  dplyr::rename(Year = "YEAR")
################################################################