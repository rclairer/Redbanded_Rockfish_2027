library(here)
library(readr)

#CA historical
CA_historical_processed <- read_csv(here::here("data/data_processed/com_catch_reconstructions/Historical_CA_RDBD_Landings_1916-1980.csv")) |>
    dplyr::select(-1) |>
    tidyr::pivot_longer(
    cols = c(OTH, TWL, UNK, HKL, NET),
    names_to = "fleet",
    values_to = "landings_mt"
  ) |>
  dplyr::rename(year = Year) |>
  dplyr::mutate(source = "hist_recon", state = "CA") |>
  dplyr::filter(year <= 1980) 

plot_com_ca_hist <- ggplot(CA_historical_processed, aes(x = year, y = landings_mt, fill = fleet)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "Fleet",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_com_ca_hist,
  filename = here::here(
    "data","data_processed","com_catch_reconstructions",
    "com_catch_ca_hist_byyear_byfleet.png"
  ),
  width = 10,
  height = 8
)

#WA historical
WA_historical_processed <- read_csv(here::here("data/data_processed/com_catch_reconstructions/updated_wa_catch_reconstruction.csv")) |>
  dplyr::select(Year, HKL_mt, TWL_mt, POT_mt) |>
  dplyr::rename(HKL = HKL_mt, TWL = TWL_mt, POT = POT_mt) |>
  tidyr::pivot_longer(
    cols = c(HKL, TWL, POT),
    names_to = "fleet",
    values_to = "landings_mt"
  ) |>
  rename(year = Year) |>
  dplyr::mutate(source = "hist_recon", state = "WA") |>
  dplyr::filter(year <= 1980) 
  
plot_com_wa_hist <- ggplot(WA_historical_processed, aes(x = year, y = landings_mt, fill = fleet)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "Fleet",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_com_wa_hist,
  filename = here::here(
    "data","data_processed","com_catch_reconstructions",
    "com_catch_wa_hist_byyear_byfleet.png"
  ),
  width = 10,
  height = 8
)

#OR historical
OR_historical_processed <- read_csv(here::here("data/data_processed/com_catch_reconstructions/OR_comm_landings_summary_MW.csv")) |>
  dplyr::select(YEAR, FLEET, TOTAL_MTS) |>
  dplyr::rename(year = YEAR, fleet = FLEET, landings_mt = TOTAL_MTS) |>
  dplyr::mutate(fleet = 
                dplyr::recode(fleet, "MWT" = "MID", "NTWL" = "NONTWL"))|> #MWT was after 1980
  dplyr::mutate(source = "hist_recon", state = "OR") |>
  dplyr::filter(year <= 1980) 

plot_com_or_hist <- ggplot(OR_historical_processed, aes(x = year, y = landings_mt, fill = fleet)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "Fleet",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_com_or_hist,
  filename = here::here(
    "data","data_processed","com_catch_reconstructions",
    "com_catch_or_hist_byyear_byfleet.png"
  ),
  width = 10,
  height = 8
)

com_hist_all <- rbind(WA_historical_processed, OR_historical_processed, CA_historical_processed)

plot_com_hist_all <- ggplot(com_hist_all, aes(x = year, y = landings_mt, fill = state)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "State",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_com_hist_all,
  filename = here::here(
    "data","data_processed","com_catch_reconstructions",
    "com_catch_all_hist_byyear_bystate.png"
  ),
  width = 10,
  height = 8
)

plot_com_hist_fleet <- ggplot(com_hist_all, aes(x = year, y = landings_mt, fill = fleet)) + 
  geom_col() +
  labs(
    x = "Year",
    y = "Landings (mt)",
    fill = "Fleet",
  )+
  theme_bw()

ggplot2::ggsave(
  plot = plot_com_hist_fleet,
  filename = here::here(
    "data","data_processed","com_catch_reconstructions",
    "com_catch_all_hist_byyear_byfleet.png"
  ),
  width = 10,
  height = 8
)

###############################################################
#ASHOP
load(here::here("data/data_processed/com_catch_ashop/catch_commercial_ashop.rda"))

ashop_landings_state <- ashop_catch |>
  dplyr::rename(landings_mt = catch_mt)

#PacFIN
load(here::here("data/data_processed/com_catch_recent/pacfin_catch_aggregated_breakupNONTWL_state.rda"))

pacfin_landings_state <- pacfin_catch
###############################################################################
# Summarize the commercial catches three ways
# this information is helpful for future runs and for building the document
# 1. For the models: year, area, fleet
# 2. For the document and pacfin bds expansion: year, area, state, fleet
###############################################################################

#### # 1
data_landings_commercial <- dplyr::bind_rows(
  CA_historical_processed,
  OR_historical_processed,
  WA_historical_processed,
  ashop_landings_state,
  pacfin_landings_state
) |>
  dplyr::summarize(
    .by = c(year, fleet),
    landings_mt = sum(landings_mt)
  ) |>
  dplyr::ungroup() |>
  data.frame()

#### # 2 Table 1. Catches by state x fleet
data_landings_commercial_by_state <- dplyr::bind_rows(
  CA_historical_processed,
  OR_historical_processed,
  WA_historical_processed,
  ashop_landings_state,
  pacfin_landings_state
) |>
  dplyr::summarize(
    .by = c(year, state, fleet, source),
    landings_mt = sum(landings_mt)
  ) |>
  dplyr::ungroup() |>
  data.frame()

###############################################################################
# Save the data
###############################################################################
readr::write_csv(data_landings_commercial, file = here::here("data/data_processed/com_catch_all/landings_commercial.csv"))
save(data_landings_commercial, file = here::here("data/data_processed/com_catch_all/landings_commercial.rda"))
readr::write_csv(data_landings_commercial_by_state, file = here::here("data/data_processed/com_catch_all/landings_commercial_bystate.csv"))
save(data_landings_commercial_by_state, file = here::here("data/data_processed/com_catch_all/landings_commercial_bystate.rda"))
###############################################################################
# Make select figures for commercial landings
###############################################################################
gg <- ggplot2::ggplot(
  data_landings_commercial_by_state,
  ggplot2::aes(year, landings_mt, fill = source)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_grid("fleet", scales = "free_y") +
  ggplot2::theme_bw() +
  ggplot2::theme(strip.background = ggplot2::element_rect(fill = NA)) +
  ggplot2::ylab("Landings (mt)") #+
#  ggplot2::scale_color_manual(
#    values = unlist(
#      t(get_fleet(value = "Comm")[, c("col.n")]),
#      use.names = FALSE
#    )
#  )
ggplot2::ggsave(
  gg,
  filename = here::here(
    "data", "data_processed", 
    "com_catch_all",
    "landings-com-source.png"
  ),
  width = 6.5,
  height = 4
)

gg <- ggplot2::ggplot(
  data_landings_commercial_by_state,
  ggplot2::aes(year, landings_mt, fill = state)
) +
  ggplot2::geom_bar(stat = "identity") +
  ggplot2::facet_grid("fleet", scales = "free_y") +
  ggplot2::theme_bw() +
  ggplot2::theme(strip.background = ggplot2::element_rect(fill = NA)) +
  ggplot2::ylab("Landings (mt)") #+
#  ggplot2::scale_color_manual(
#    values = unlist(
#      t(get_fleet(value = "Comm")[, c("col.n")]),
#      use.names = FALSE
#    )
#  )
ggplot2::ggsave(
  gg,
  filename = here::here(
    "data", "data_processed", 
    "com_catch_all",
    "landings-com-state.png"
  ),
  width = 6.5,
  height = 4
)
