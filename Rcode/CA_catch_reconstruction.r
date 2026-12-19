library(DBI)
library(odbc)
library(tidyverse)
#Must be on the network/VPN

# Connect to the California Groundfish Catch Reconstructions database and retrieve data
con <- DBI::dbConnect(
  odbc::odbc(),
  Driver = "ODBC Driver 18 for SQL Server",
  Server = "swc-estrella-g",
  Database = "California_Groundfish_Catch_Reconstructions",
  Trusted_Connection = "Yes",
  TrustServerCertificate = "Yes",
  Encrypt = "Optional"
)

#dbGetQuery(con, "SELECT name FROM sys.databases;")

CA_Recon_comm_data <- DBI::dbGetQuery(
  con,
  "SELECT * FROM RECON_COMM_ALL_SPECIES_1916_1968"
)
CA_Recon_rockfish_rec_north_data <- DBI::dbGetQuery(
  con,
  "SELECT * FROM RECON_REC_ROCKFISH_1928_1980_NORTH_BY_MODE"
)
CA_Recon_rockfish_rec_south_data <- DBI::dbGetQuery(
  con,
  "SELECT * FROM RECON_REC_ROCKFISH_1928_1980_SOUTH_BY_MODE"
)

commercial_landings_pre_1978_data <- DBI::dbGetQuery(
  con,
  "SELECT * FROM commercial_landings_pre_1978"
)

DBI::dbDisconnect(con)
####################################################################################

#####################################
#####################################
## Start here when processing data ##
#####################################
#####################################

##############
## Pre-1968 ##
##############
ca_comm_recon_data_rdbd <- readr::read_rds(
  ("G:/Shared drives/NMFS NWC FRAM Population Ecology/Assessment Data (contains PII)/2027 Assessment Cycle/Redbanded Rockfish/Historical reconstruction/CA databases/ca_comm_recon_data.rds")
) |>
  dplyr::filter(species == "RDBD") |>
  dplyr::mutate(
    species = dplyr::recode_values(
      species,
      "RDBD" ~ "redbanded rockfish"
    )
  )

###################################
# Create the pivot table
names(ca_comm_recon_data_rdbd)[1] <- "Year"
pivot_table_pre69 <- ca_comm_recon_data_rdbd %>%
  filter(species == "redbanded rockfish") %>%
  group_by(Year, gear) %>%
  summarise(
    Total = sum(0.000453592 * pounds, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = gear, # Turns unique values into column headers
    values_from = Total, # Fills the cells with your summarized values
    values_fill = 0 # Replaces empty combinations (NAs) with 0
  )

# View the result
print(pivot_table_pre69)
################################

ca_comm_recon_data_69 <- readRDS(
  "G:/Shared drives/NMFS NWC FRAM Population Ecology/Assessment Data (contains PII)/2027 Assessment Cycle/Redbanded Rockfish/Historical reconstruction/CA databases/commercial_landings_1969_1977_data.rds"
)

##############################
#  1969-1977
# Create the pivot table

names(ca_comm_recon_data_69)[1] <- "Year"
pivot_table_69 <- ca_comm_recon_data_69 %>%
  filter(Species == "RDBD") |>
  group_by(Year, Gear) %>%
  summarise(
    Total = sum(0.000453592 * Pounds, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = Gear, # Turns unique values into column headers
    values_from = Total, # Fills the cells with your summarized values
    values_fill = 0 # Replaces empty combinations (NAs) with 0
  )

# View the result
print(pivot_table_69)
#################################

# ca_comm_recon_data_69_rdbd <- ca_comm_recon_data_69 |>
#   dplyr::filter(Species == "RDBD") |>
#   dplyr::mutate(
#     year = Year,
#     species = dplyr::recode_values(
#       Species,
#       "RDBD" ~ "redbanded rockfish"
#     ),
#     landings_mt = 0.000453592 * Pounds,
#     state = "california",
#     fleet = "commercial"
#   )

#############
# 1978-1980 #
#############
CA_Recon_comm_data_78_80 <- read.csv(
  file = file.path(
    "G:/Shared drives/NMFS NWC FRAM Population Ecology/Assessment Data (contains PII)/2027 Assessment Cycle/Redbanded Rockfish/Historical reconstruction/CA databases",
    "CALCOM_COM_LANDS_1978-1980_all_species.csv"
  )
)

# Create the pivot table
names(CA_Recon_comm_data_78_80)[1] <- "Year"
pivot_table_78_80 <- CA_Recon_comm_data_78_80 %>%
  dplyr::filter(SPECIES == "RDBD") |>
  group_by(Year, GEAR_GRP) %>%
  summarise(
    Total = sum(0.000453592 * POUNDS, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = GEAR_GRP, # Turns unique values into column headers
    values_from = Total, # Fills the cells with your summarized values
    values_fill = 0 # Replaces empty combinations (NAs) with 0
  )

# View the result
print(pivot_table_78_80)


# ca_comm_recon_data_79 <- CA_Recon_comm_data_78_80 |>
#   dplyr::filter(SPECIES %in% species_abr) |>
#   dplyr::mutate(
#     year = YEAR,
#     species = dplyr::recode_values(
#       SPECIES,
#       "RDBD" ~ "redbanded rockfish"
#     ),
#     landings_mt = 0.000453592 * POUNDS,
#     state = "california",
#     fleet = "commercial"
#   )

Historical_CA_RDBD_Landings <- dplyr::bind_rows(
  pivot_table_pre69,
  pivot_table_69,
  pivot_table_78_80
)

write.csv(
  Historical_CA_RDBD_Landings,
  file = "C:\\Users\\Jason.Cope\\Documents\\Github\\Redbanded_Rockfish_2027\\data\\data_processed\\com_catch_reconstructions\\Historical_CA_RDBD_Landings_1916-1980.csv"
)

#Old code for reference with different filtering. Also allows for combining gears
#START HERE TO READ IN FILES from Gdrive
#ca_comm_recon_data<-readRDS("G:/Shared drives/NMFS NWC FRAM Population Ecology/Assessment Data (contains PII)/2027 Assessment Cycle/Redbanded Rockfish/Historical reconstruction/CA databases/ca_comm_recon_data.rds")
#ca_comm_recon_data_79<-read.csv("G:/Shared drives/NMFS NWC FRAM Population Ecology/Assessment Data (contains PII)/2027 Assessment Cycle/Redbanded Rockfish/Historical reconstruction/CA databases/CALCOM_COM_LANDS_1978-1980_all_species.csv")

#commercial_reconstruction_ca_rdbd <- ca_comm_recon_data |>
#  dplyr::mutate(
#    species = "RDBD"
#    gear = dplyr::if_else(gear %in% c("ALL", "TWL", "UNK"), "TWL", "FG")
#  ) |>
#  dplyr::summarise(
#    .by = c(species, gear, year),
#    source = "ca_reconstruction",
#    state = "california",
#    landings_mt = round(sum(catch_mt, na.rm = TRUE), 4),
#    discard_mt = 0
#  ) |>
#  as.data.frame()

# ca_comm_recon_data_rdbd_summary <- ca_comm_recon_data_rdbd |>
#   filter(species == "redbanded rockfish") |>
#   dplyr::mutate(
#   gear = dplyr::if_else(gear %in% c("ALL", "TWL", "UNK"), "TWL", "FG")
# ) |>
# dplyr::summarise(
#   .by = c(gear, year),
#   source = "ca_reconstruction",
#   state = "california",
#   landings_mt = round(sum(catch_mt, na.rm = TRUE), 4),
#   discard_mt = 0
# ) |>
# as.data.frame()

###
