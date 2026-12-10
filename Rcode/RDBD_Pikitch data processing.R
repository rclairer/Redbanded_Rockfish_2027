

# processing Pikitch discards for RDBD 2027 assessment 
# created by A Whitman on 11/24/2026
# updated on 11/24/2026

# data from raw Pikitch data 

#load some libraries 
library(easypackages)
libraries("readxl","dplyr","tidyr","here", "ggplot2","stringr")

# confirm where your working directory is 
here()

# my species = rebanded
species <- 30475

# load the csv and do a summary for redbanded

# PULL IN DATA AND FILTER FOR OUR SPECIES
data<-read.csv(here("DiscardMeshExtCatch_29June2015.csv"))
names(data)
head(data)
summary(data)

unique(data$Study)
unique(data$Strategy)
unique(data$Gear)
sort(unique(data$CommonName))

table(data$Year, data$Strategy)

table(data$Gear, data$Year)

# other assessments have calculated gear-specific discard rates 
# the rates have been previously defined as discards divided by total catch (discards + landings) for each gear type

# RDBD is a coastwide species, so no area filters (unless we have some Mexico or more likely Canadian tows)
# but gears should probably be lumped into midwater and bottom trawl (and then include a combined all trawl gear) 

data_RDBD <- data %>%
  filter(SpCode == species) %>%
  filter(Study == "Discard") %>% # using years 1986 - 1988
  filter(!is.na(ARID)) # removed data with no area information to be sure that we were not including any Canadian or Mexican tows

head(data_RDBD)
unique(data_RDBD$ARID)
table(data_RDBD$Gear)

# overall discard rate for RDBD
overall_discard_rate <- sum(data_RDBD$DiscWtExt.lb, na.rm = TRUE) / sum(data_RDBD$DiscWtExt.lb + data_RDBD$UtilWtExt.lb, na.rm = TRUE)
overall_discard_rate

# overall by year discard rate for RDBD
yearly_discard_rates <- data_RDBD %>%
  group_by(Year) %>%
  summarise(discard_rate = sum(DiscWtExt.lb, na.rm = TRUE) / sum(DiscWtExt.lb + UtilWtExt.lb, na.rm = TRUE))
yearly_discard_rates

# need to figure out what the gears mean and how the strategies play into this
# strategies =  BRF = bottom rockfish, DWD = deepwater dover, NSM = nearshore mixed, SHR = shrimp 
# gears = S1 and S2 = must be shrimp, lingcod defined all bottom trawl gears as c(MG, RG, CB) BUT WHAT DO THEY MEAN???
# looking at the original Pikitch et al 1988 - MG = mud gear, RG = roller gear, CB must be combination mud/roller gear

# so all we can get is bottom trawl gear by year
table(data_RDBD$Gear, data_RDBD$Year)

data_RDBD_BTonly <- data_RDBD %>%
  filter(Gear %in% c("MG", "RG", "CB")) # bottom trawl only

table(data_RDBD_BTonly$Year)
#1985 1986 1987 
#57   76   58 

# bottom trawl by year discard rate for RDBD
yearly_discard_rates_BTonly <- data_RDBD_BTonly %>%
  group_by(Year) %>%
  summarise(discard_rate = sum(DiscWtExt.lb, na.rm = TRUE) / sum(DiscWtExt.lb + UtilWtExt.lb, na.rm = TRUE))
yearly_discard_rates_BTonly

# A tibble: 3 × 2
#    Year discard_rate
#   <int>        <dbl>
# 1  1985       0.0529
# 2  1986       0.126 
# 3  1987       0.0858

#overall for bottom trawl only
overall_discard_rate_BTonly <- sum(data_RDBD_BTonly$DiscWtExt.lb, na.rm = TRUE) / 
    sum(data_RDBD_BTonly$DiscWtExt.lb + data_RDBD_BTonly$UtilWtExt.lb, na.rm = TRUE)
overall_discard_rate_BTonly

#[1] 0.1002147

# merge the overall (all years) and yearly bottom trawl rates and samples into a single table for export to csv
merged_data <- yearly_discard_rates_BTonly %>%
  left_join(data_RDBD_BTonly %>%
              group_by(Year) %>%
              summarise(samples = n()), by = "Year")
merged_data <- bind_rows(
  merged_data %>% mutate(Year = as.character(Year)),
  data.frame(
    Year = "All years",
    discard_rate = overall_discard_rate_BTonly,
    samples = nrow(data_RDBD_BTonly)
  )
)
merged_data 

#export to csv
write.csv(merged_data, here("RDBD_Pikitch_discard_rates.csv"), row.names = FALSE)
