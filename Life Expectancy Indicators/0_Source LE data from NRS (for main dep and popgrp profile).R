## Sourcing 3 year life expectancy data for Scotland, NHS Board, Council area



###############################################.
## Packages/Filepaths/Functions ----
###############################################.

source("functions/main_analysis.R") # source functions & libraries to run script
library(readxl) # additional package since LE data being sourced from Excel file until SG open data platform updated.




## Prepared a geography lookup that allows matching of geography names to GSS codes
#  use the profiles tool geography lookup - should 


#read in geography lookup which allows mapping of parent/child areas (e.g. which CA are within which NHS board etc)
hb_lookup <- readRDS("/PHI_conf/ScotPHO/Profiles/Data/Lookups/Geography/HBdictionary.rds")
ca_lookup <- readRDS("/PHI_conf/ScotPHO/Profiles/Data/Lookups/Geography/CAdictionary.rds") 

###############################################.
## Read in & format LE data ----
###############################################.

# Extracts for Life Expectancy data saved in life expectancy network folder.
source_network <- "/PHI_conf/ScotPHO/Life Expectancy/Data/Source Data/NRS data/"

# read in scotland overall data
scotland_overall <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                                    sheet = "Table 3",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2002 ) 


# read in NHS board data
nhs_board<- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                               sheet = "Table 4",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2002) |>
  # NRS seem to have changed the format of NHS board names - some are missing "NHS" prefix
  mutate(nhs_health_board = if_else(
    startsWith(nhs_health_board, "NHS"),
    nhs_health_board,
    paste0("NHS ", nhs_health_board)))

#ensure all areas are matched to a code
nhs_board <- left_join(nhs_board, hb_lookup, by = c("nhs_health_board" = "areaname"))
  

# read in council data
ca <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                       sheet = "Table 5",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2002 )

#ensure all areas are matched to a code
ca <- left_join(ca, ca_lookup, by = c("council_area" = "areaname"))



















