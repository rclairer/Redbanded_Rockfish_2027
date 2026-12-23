#remotes::install_github("pfmc-assessments/recfintools")
library(recfintools)
library(tidyverse)
library(here)
library(readr)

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

plot_rec_recent_catch <- ggplot(catch_rec_2000_processed_state, aes(x = year, y = total_mt, fill = state)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "State",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_rec_recent_catch,
  filename = here::here(
    "data","data_processed","rec_catch_all", "rec_catch_recent",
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

save(catch_rec_2000_processed_year, file = here::here("data/data_processed/rec_catch_all/rec_catch_recent/recfin_catch_aggregated.rda"))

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
  dplyr::filter(year < 2001) |>
  dplyr::group_by(year) |>
  dplyr::summarize("total_mt" = sum(WGT_AB1, na.rm = TRUE)/1000) |>
  dplyr::mutate(source = "mrfss", state = "CA",
                fleet = paste0("CA_rec")) |>
  data.frame()

plot_rec_mrfss_catch <- ggplot(catch_rec_1980_processed_state, aes(x = year, y = total_mt, fill = state)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "State",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_rec_mrfss_catch,
  filename = here::here(
    "data","data_processed","rec_catch_all", "rec_catch_mrfss",
    "rec_catch_mrfss_byyear_bystate.png"
  ),
  width = 10,
  height = 8
)

#do we need to interpolate catch in years with no info?

######################################################

load(here::here("data/data_raw/recfin/RecFIN.REDBANDED.Catch.Hist.24.Nov.2026.RData")) 
#historical catch reconstructions (CTE503, CTE507, CTE508)
catch_rec_historical <- catch_recfin
catch_rec_historical <- recfintools::clean_catch(data = catch_rec_historical, clean = FALSE)
catch_rec_historical_cleaned <- recfintools::clean_catch(data = catch_rec_historical, clean = TRUE)

load(here::here("data/data_raw/recfin/RecFIN.REDBANDED.BDS.MRFSS_SD517.24.Nov.2026.RData")) 
#SD517 MRFSS

bds_mrfss <- recfintools::clean_bds(data = bio_recfin, clean = FALSE, verbose = TRUE)
bds_mrfss_cleaned <- recfintools::clean_bds(data = bio_recfin, clean = TRUE, verbose = TRUE)

mrfss_mean_lengths <- bds_mrfss_cleaned |>
  group_by(ST_NAME) |>
  summarise(mean_length = mean(T_LEN, na.rm = TRUE) / 10, 
            n = n())
#no washington, #use the same as Oregon
mean_len_wa <- mrfss_mean_lengths %>%
  dplyr::filter(ST_NAME == "OREGON")
mean_len_or <- mrfss_mean_lengths %>%
  dplyr::filter(ST_NAME == "OREGON")
mean_len_ca <- mrfss_mean_lengths %>%
  dplyr::filter(ST_NAME == "CALIFORNIA")

load(here::here("data/data_processed/survey_length_weight/length_weight_parameters.rda"))#should this always be the parameters form the survey? or could it be ODFW parameters?
lw_wcgbts <- pars

###WASHINGTON
catch_rec_historical_WA_cleaned <- catch_rec_historical_cleaned$WA

#Summarize by year, and state. Note the mode is UNK here
catch_rec_historical_WA_processed <- catch_rec_historical_WA_cleaned |>
  dplyr::group_by(year, state, mode) |>
  dplyr::summarize("total_n" = sum(RETAINED_NUM, na.rm = TRUE)) |>
  dplyr::mutate(
    calc_w_mt = lw_wcgbts[lw_wcgbts$sex == "all", "A"] * 
      (mean_len_wa$mean_length)^(lw_wcgbts[lw_wcgbts$sex == "all", "B"]) / 1000,
    retained_mt = total_n * calc_w_mt,
    source = "histWA",
    fleet = paste0(state, "_rec")
  ) |>
  data.frame()

#Add discard lengths?

#OREGON

catch_rec_historical_OR_cleaned <- catch_rec_historical_cleaned$OR

#Use recfintools::getWeightHist() for pulling in Oregon MRFSS data to use as
#weight calculations. Provides weights in kg by year and mode. When mode isn't
#available, aggregates across all records. When weight data isn't available,
#takes overall average across all records. 
bds_mrfss_cleaned <- recfintools::clean_bds(data = bio_recfin, clean = TRUE, verbose = TRUE)
bds_mrfss_oregon <- bds_mrfss_cleaned %>%
  dplyr::filter(ST_NAME == "OREGON")

catch_rec_historical_OR_processed <- recfintools::getWeightHist(
  catch_data = catch_rec_historical_OR_cleaned,
  bds_data = bds_mrfss_oregon,
  figure = TRUE,
  state = "OR",
  verbose = TRUE
)

#Summarize by year, state, and mode and add stock split. Historical estimates 
#are retained only. 
hist_or_catch <- catch_rec_historical_OR_processed |>
  dplyr::group_by(year, state, mode) |>
  dplyr::mutate(retained_mt = NUMBER_OF_FISH * calc_wgt_kg/1000) |>
  dplyr::summarize("total_n" = sum(NUMBER_OF_FISH, na.rm = TRUE),
                   "retained_mt" = sum(retained_mt, na.rm = TRUE)) |>
  dplyr::mutate(source = "histOR",
                fleet = paste0(state, "_rec")) |>
  data.frame()

#Now combine over mode since total in weight in provided. Historical estimates 
#are retained only.
hist_or_catch <- hist_or_catch |>
  dplyr::group_by(year, state) |>
  dplyr::summarize("retained_mt" = sum(retained_mt, na.rm = TRUE)) |>
  dplyr::mutate(source = "histOR",
                fleet = paste0(state, "_rec")) |>
  data.frame()

#Add dead discard estimates? 

catch_rec_historical_CA_cleaned <- catch_rec_historical_cleaned$CA

hist_ca_catch <- catch_rec_historical_CA_cleaned |>
  dplyr::group_by(year, state) |>
  dplyr::summarize("retained_mt" = sum(RETAINED_MT, na.rm = TRUE)) |>
  dplyr::mutate(source = "histCA",
                fleet = paste0(state, "_rec")) |>
  data.frame()

##############################################################################
#combine all datasets

var_names <- c("year", "fleet", "state", "catch", "source")

catch_rec <- dplyr::bind_rows(
  hist_ca_catch |>
    dplyr::rename(catch = retained_mt)|>
    dplyr::select(all_of(var_names)),
  catch_rec_historical_WA_processed |> 
    dplyr::rename(catch = retained_mt) |>
    dplyr::select(all_of(var_names)),
  hist_or_catch |> 
    dplyr::rename(catch = retained_mt) |>
    dplyr::select(all_of(var_names)),
  catch_rec_1980_processed_state |> #mrfss
    dplyr::filter(year > 1980) |> #what to do with 1980
    dplyr::rename(catch = total_mt) |>
    dplyr::select(all_of(var_names)),
  catch_rec_2000_processed_state |> 
    dplyr::rename(catch = total_mt) |>
    dplyr::select(all_of(var_names))
) |>  
  dplyr::arrange(fleet, year)


#Now add across sources that have the same year
out <- catch_rec %>%
  dplyr::group_by(year, fleet) %>%
  dplyr::summarise(
    catch = sum(catch, na.rm = TRUE),
    source = paste(unique(source), collapse = "_")
  ) |>
  dplyr::arrange(fleet, year) |>
  data.frame()

catch_historical_state <- catch_rec |>
  dplyr::filter(source == "histCA" | source == "histOR" | source == "histWA")

plot_rec_catch_historical_state <- ggplot(catch_historical_state, aes(x = year, y = catch, fill = state)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Catch (mt)",
    fill = "State",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_rec_catch_historical_state,
  filename = here::here(
    "data","data_processed","rec_catch_all",
    "rec_catch_hist_byyear_bystate.png"
  ),
  width = 10,
  height = 8
)


plot_rec_catch_all <- ggplot(catch_rec, aes(x = year, y = catch, fill = state)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Catch (mt)",
    fill = "State",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_rec_catch_all,
  filename = here::here(
    "data","data_processed","rec_catch_all",
    "rec_catch_all_byyear_bystate.png"
  ),
  width = 10,
  height = 8
)

catch_source_state <- catch_rec |>
  dplyr::group_by(source, fleet) |>
  dplyr::mutate(source_state = paste0(source, "_", fleet)) 

plot_rec_catch_source_state <- ggplot(catch_source_state, aes(x = year, y = catch, fill = source_state)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Catch (mt)",
    fill = "Source and state",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_rec_catch_source_state,
  filename = here::here(
    "data","data_processed","rec_catch_all",
    "rec_catch_all_byyear_bysource_bystate.png"
  ),
  width = 10,
  height = 8
)


#Replace the 2004 estimates from MRFSS with an interpolated estimate from 2003 and 2005
#The reason is that the MRFSS 2004 estimate is not complete. 
#however, no 2003 or 2005 estimate, so not changing anything
#out[which(out$year == 2004 & out$fleet == "CA_rec"), "catch"] <- out |>
#  dplyr::filter(year %in% c(2003, 2005), fleet == "CA_rec") |>
#  dplyr::summarize(interp = mean(catch)) |>
#  dplyr::select(interp)
#out[which(out$year == 2004 & out$fleet == "CA_rec"), "source"] <- "interpolate"


##
#Add discards
##

#TO DO: Add discards to estimates that dont have discards included. Just for HistOr and HistWA



#Save the overall catch file as an .rda and .csv
readr::write_csv(catch_rec, file = here::here("data/data_processed/rec_catch_all/catch_recreational_all.csv"))
save(catch_rec, file = here::here("data/data_processed/rec_catch_all/catch_recreational_all.rda"))


