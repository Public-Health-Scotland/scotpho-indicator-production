## Sourcing 3 year life expectancy data for Scotland, NHS Board, Council area



###############################################.
## Packages/Filepaths/Functions ----
###############################################.

source("functions/main_analysis.R") # source functions & libraries to run script
library(readxl) # additional package since LE data being sourced from Excel file until SG open data platform updated.


# Prepared a geography lookup that allows matching of geography names to GSS codes
#  use the profiles tool geography lookup - should 


#read in geography lookup which allows mapping of parent/child areas (e.g. which CA are within which NHS board etc)
hb_lookup <- readRDS("/PHI_conf/ScotPHO/Profiles/Data/Lookups/Geography/HBdictionary.rds")
ca_lookup <- readRDS("/PHI_conf/ScotPHO/Profiles/Data/Lookups/Geography/CAdictionary.rds") 

###############################################.
## Read in & format LE data ----

# Exactly where to source this data has changed over time : sometimes excel file supplied by NRS , sometimes from NRS publication webpage, sometimes
# from open data platform. so much change and so many delays that i'm leaving in the old scripts just commented out as ive no idea
# what method i'll want to use next time the data is updated.

# If data coming from csv file which has been manually constructed then use lines below
# NRS_data <- read_csv(paste0(source_network,"NRS LE data with CI 2001 to 2023_corrected LA codes.csv")) %>%
#   arrange(code, time_period, sex_grp)

# Read in 3 year,abridged life expectancy estimates sourced from NRS (Via SG open data platform)
# NRS_statsgov <- readRDS(paste0("/PHI_conf/ScotPHO/Life Expectancy/Data/Source Data/NRS_statistics_gov 2001 to 2024.rds"))

###############################################.
# December 2026 - data not available in data.gov.scot so sourcing from Excel file published by NRS 
# https://www.nrscotland.gov.uk/publications/life-expectancy-in-scotland-2023-2025/
# https://www.nrscotland.gov.uk/media/3yqh0ac0/life-expectancy-2023-2025-tables.xlsx
 
# Extracts for Life Expectancy data saved in life expectancy network folder.
source_network <- "/PHI_conf/ScotPHO/Life Expectancy/Data/Source Data/NRS data/"

# read in scotland overall data
le_scotland_3yr_abrdiged <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                                    sheet = "Table 3",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2002 ) |>
  mutate(code="S00000001",
         areaname="Scotland",
         split_name="Urban/Rural",  #add splitname/value to make easier processing of popgroup file later on
         split_value="All")

# read in scotland urban/rural data (feeds into popgroup file)
le_scotland_3yr_abrdiged_urban <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                                       sheet = "Table 9",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2002 ) |>
  mutate(code="S00000001",
         areaname="Scotland",
         split_name="Urban/Rural")|>  #add splitname/value to make easier processing of popgroup file later on
  rename(split_value=urban_rural_class_name) |>
  select(-urban_rural_class)


# read in NHS board data
le_board_3yr <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                               sheet = "Table 4",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2002) |>
  # NRS seem to have changed the format of NHS board names - some are missing "NHS" prefix
  mutate(
    split_value="All",#add splitname/value to make easier processing of popgroup file later on
    nhs_health_board = if_else(
    startsWith(nhs_health_board, "NHS"),
    nhs_health_board,
    paste0("NHS ", nhs_health_board)))

#ensure all areas are matched to a code
le_board_3yr <- left_join(le_board_3yr, hb_lookup, by = c("nhs_health_board" = "areaname")) |>
  rename(areaname=nhs_health_board)
  

# read in council data
le_ca_3yr <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                       sheet = "Table 5",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2002 )|>
  mutate(split_value="All") #add splitname/value to make easier processing of popgroup file later on

#ensure all areas are matched to a code
le_ca_3yr <- left_join(le_ca_3yr, ca_lookup, by = c("council_area" = "areaname")) |>
  rename(areaname=council_area)


# Bind scotland, board and council data plus urban/rural split (which is only available at scotland level)
NRS_subnational_3yr <- bind_rows(le_scotland_3yr_abrdiged,le_board_3yr,le_ca_3yr,le_scotland_3yr_abrdiged_urban) |>
  rename(lowci=life_expectancy_lower_95_percent_confidence_interval,
         upci=life_expectancy_upper_95_percent_confidence_interval,
         rate=life_expectancy,
         ref_period=year) |>
  mutate(sex_grp=case_when(sex=="Males" ~ "1", sex=="Females" ~ "2", TRUE ~ "3"))|>
  select(-age_group, -sex)


# Save 
saveRDS(NRS_subnational_3yr, file="/PHI_conf/ScotPHO/Life Expectancy/Data/temporary/NRS_subnational_3yr.rds")




########################################################################################################################.
## DEPRIVATION DATA (5 year figures based on abridged life tables)
## Note this is different to the single year headline Scotland LE by deprivation figures that feed into LTMHI report
## For the main profiles tool we present 5 year LEs split by deprivation since we want to provide comparable data for smaller geographies.
## NHS board and Council LE by deprivation require 5 years of data to give robust estimates.

# Data sourced from NRS website (not loaded into data.gov.scot)
#https://www.nrscotland.gov.uk/media/rxznc42q/life-expectancy-in-council-areas-by-local-simd-quintile.xlsx

# Provide url to data to download
url <- "https://www.nrscotland.gov.uk/media/rxznc42q/life-expectancy-in-council-areas-by-local-simd-quintile.xlsx"

download.file(url, "temp.xlsx", mode = "wb")
#specify what part of excel to read into dataframe
df <- readxl::read_excel("temp.xlsx", sheet = "Table 1",skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1")


#missing nhs board data - emailed to ask if its coming 



