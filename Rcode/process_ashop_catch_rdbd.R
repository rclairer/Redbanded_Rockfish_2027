library(tidyverse)
library(here)
library(readr)

#ashop_catch <- bind_rows(
#  readxl::read_excel(
#    here::here("data/data_raw/ashop/Redbanded_catch_Rosemond-Cope_1975-2026_112026.xlsx"), 
#    sheet = 'Redbanded_For_1975-1990'),
#  readxl::read_excel(
#    here("Data/Confidential/ASHOP/Oken_YLT_Catch data_2024_020425.xlsx"), 
#    sheet = '2024_Summary Table')
#)|>
#  mutate(catch_mt = EXPANDED_SumOfEXTRAPOLATED_2SECTOR_WEIGHT_KG / 1000) 

colnames <- c("year", "date", "haul_join", "extrapolated_wt_kg", "extrapolated_num", "state")

ashop_catch_early <- 
  readxl::read_excel(
    here::here("data/data_raw/ashop/Redbanded_catch_Rosemond-Cope_1975-2026_112026.xlsx"), 
    sheet = 'Redbanded_For_1975-1990') |>
  dplyr::select(YEAR, HAUL_DATE, HAUL_JOIN, LATITUDE, REDBANDED_EXTRAPOLATED_WT_KG, REDBANDED_EXTRAPOLATED_NUM) |>
  dplyr::mutate(
    degrees = LATITUDE %/% 100,
    minutes = LATITUDE %% 100,
    decimal_degrees = degrees + (minutes / 60)
  ) |>
  dplyr::mutate(state = case_when(decimal_degrees <= 42 ~ "CA",
                decimal_degrees > 42 & decimal_degrees <= 46.25 ~ "OR",
                decimal_degrees > 46.25 ~ "WA")) |>
  dplyr::select(-LATITUDE, -degrees, -minutes, -decimal_degrees)
colnames(ashop_catch_early) <- colnames

ashop_catch_late <- 
  readxl::read_excel(
    here::here("data/data_raw/ashop/Redbanded_catch_Rosemond-Cope_1975-2026_112026.xlsx"), 
    sheet = 'Redbanded_Dom_1990-2026') |>
  dplyr::select(YEAR, DEPLOYMENT_DATE, HAUL_JOIN, LATDD_END, EXTRAPOLATED_WEIGHT_KG, EXTRAPOLATED_NUMBER) |> #there is also percent_retained, but not sure what to do with it
  dplyr::mutate(state = case_when(LATDD_END <= 42 ~ "CA",
                                  LATDD_END > 42 & LATDD_END <= 46.25 ~ "OR",
                                  LATDD_END > 46.25 ~ "WA")) |>
  dplyr::select(-LATDD_END)
colnames(ashop_catch_late) <- colnames

ashop_catch <- rbind(ashop_catch_early, ashop_catch_late) |>
  dplyr::group_by(year, state) |>
  dplyr::summarise(catch_wt_kg = sum(extrapolated_wt_kg, na.rm = TRUE),
                    catch_num = sum(extrapolated_num, na.rm = TRUE)) |>
  dplyr::mutate(catch_mt = catch_wt_kg/1000) |>
  dplyr::select(-catch_wt_kg, -catch_num) |>
  dplyr::mutate(source = "ashop", fleet = "MID")


plot_ashop_catch <- ggplot(ashop_catch, aes(x = year, y = catch_mt)) +
  geom_col() +
  labs(
    x = "Year",
    y = "Catch (mt)"
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_ashop_catch,
  filename = here::here(
    "data","data_processed","com_catch_ashop",
    "com_catch_ashop_byyear.png"
  ),
  width = 10,
  height = 8
)

plot_ashop_catch <- ggplot(ashop_catch, aes(x = year, y = catch_mt, fill = state)) +
  geom_col() +
  labs(
    x = "Year",
    y = "Catch (mt)",
    fill = "State"
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_ashop_catch,
  filename = here::here(
    "data","data_processed","com_catch_ashop",
    "com_catch_ashop_byyear_bystate.png"
  ),
  width = 10,
  height = 8
)

readr::write_csv(ashop_catch, file = here::here("data/data_processed/com_catch_ashop/catch_commercial_ashop.csv"))
save(ashop_catch, file = here::here("data/data_processed/com_catch_ashop/catch_commercial_ashop.rda"))

