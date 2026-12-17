##########################################################.
## Reading in Scotland level only 3 year life expectancy data for deprivation quintile and decile
## This series comes from NRS publication excel file which accompanied 2023-2025 release
## uses abridged methodology so slightly different scotland total figures may be seen to headline scotland figures
## https://www.nrscotland.gov.uk/publications/life-expectancy-in-scotland-2023-2025/

## only the quintile level data loaded in to SG open data platform so this data is being read in from publication excel files
## also delay between NRS publication and data being made available in data.gov.scot so more timely update requires using excel tables

## This indicator is only used in the LTMHI profile - 
## It includes the 3 year life expectancy for scotland and split by decile/quintile
## All estimates are based on abridged life tables
## These figures will differ from the life expectancy by deprivation indicator in main profiles which are 5 year figures
## in the main profile we present the 5 year scotland figures as sub-national deprivation split need to be 5 years to ensure
## sufficient data to calculate robust estimates.


###############################################.
## Packages/Filepaths/Functions ----
###############################################.

source("functions/main_analysis.R") # source functions & libraries to run script
source("functions/deprivation_analysis.R") # source functions & libraries to run script
library(readxl) # additional package since LE data being sourced from Excel file until SG open data platform updated.

###############################################.
## Read in & format LE data ----
###############################################.

# Extracts for Life Expectancy data saved in life expectancy network folder.
source_network <- "/PHI_conf/ScotPHO/Life Expectancy/Data/Source Data/NRS data/"

# read in scotland overall data (source for comparison data should be the sourced from abdriged life tables - so not strictly speaking the same as the headline figures)
scotland_overall_quin <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
  sheet = "Table 3",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2009 ) |>
  mutate(quintile="Total",
         quint_type="sc_quin")

# repeat the same file but prepare it tobe the totals column for decile data (not very efficient but possibly easiest solution)
scotland_overall_dec <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                               sheet = "Table 3",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1", year >2009 ) |>
  mutate(quintile="Total",
         quint_type="sc_decile")


# read in quintile data
scotland_quintile <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                              sheet = "Table 8",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1") |>
  mutate(quint_type="sc_quin",
         quintile=as.character(simd_quintile))|>
  select(-simd_quintile)

# read in decile data
scotland_decile <- read_excel(paste0(source_network,"life-expectancy-2023-2025-tables.xlsx"),
                              sheet = "Table 7",  skip = 3,  col_names = TRUE) |>
  clean_names() |>
  filter(age_group=="<1") |>
  mutate(quint_type="sc_decile",
         quintile=as.character(simd_decile))|>
  select(-simd_decile)


# Bind scotland, decile and quintile data
le_data_depr <- bind_rows(scotland_overall_quin,scotland_overall_dec,scotland_decile,scotland_quintile) |>
  rename(lowci=life_expectancy_lower_95_percent_confidence_interval,
         upci=life_expectancy_upper_95_percent_confidence_interval,
         rate=life_expectancy) |>
  mutate(code="S00000001", #add a scotland geography code
         sex=case_when(sex=="Males" ~ 1, sex=="Females" ~ 2, TRUE ~3)) |>
  select(-age_group)


# clean up dataframes
rm(scotland_overall_quin,scotland_overall_dec,scotland_decile,scotland_quintile)


###############################################.
## Read in & format population denominator data ----
## required for SII/RII calculation
## not straightforward to use scotpho functions to add population denominators for this specific indicator (which is split by sex but not age)
## also more appropriate to use 3 year population sums than 3 year averages.
###############################################.

# read in the simd population lookup, filter by age group and summarise to get annual populations by sex, simd quintile & decile
population_lookup <- readRDS(file.path(profiles_data_folder, "Lookups", "Population", "basefile_deprivation.rds"))|> #new file with PD, HSCP in it (revert to simd_population_lookup once that file has these geogs in)
  filter(year >= 2009, #filter for year 2009 onwards as this is earliest time year used
         quint_type %in% c("sc_decile","sc_quin")) |> #we have data for both decile and quintile
  group_by(year, quint_type, quintile,sex_grp) |>
  summarise(denominator=sum(denominator)) |>
  ungroup() 

# Because SAPE 2025 are not available apply 2024 population as if it was 2024 (2023 is in fact 2022 population reapplied) 
population_lookup2025 <- population_lookup |>
  filter(year==2024) |>
  mutate(year=2025)
# bind assumed 2025 population to main lookup 
population_lookup<- bind_rows(population_lookup,population_lookup2025) 

# convert populations to rolling 3 year totals (2009-2011 onwards) roll_sumr (will right align ie output on last year in series)
var_order <- c("quintile","quint_type","sex_grp")

population_lookup  <-population_lookup |>
  arrange(quint_type, quintile,sex_grp,year)|>
  group_by(across(all_of(setdiff(var_order, "year")))) |>
  mutate(rolling=across(any_of(c("denominator")), ~ RcppRoll::roll_sumr(., 3))) |>
  ungroup()|>
  mutate(year2=paste0(year-2,"-",year)) |>  #label full 3 year time period (required for matching to le data)
  filter(!is.na(denominator)) |>
  select(year2,quint_type,quintile,sex_grp,denominator) |>
  rename(year=year2,
         sex=sex_grp)

###############################################.
## Join population and LE data & generate inequalities data ----
###############################################.


le_data <-left_join(le_data_depr, population_lookup, by = c("year","quintile","sex","quint_type")) |>
  select(code,year,quint_type,quintile,sex,rate,lowci,upci, denominator) |>
  #arrange(sex, code, year, quint_type,quintile) |>
  calculate_inequality_measures()


###############################################.
## Finalise file for Profiles tool app & QA report ----
###############################################.


# select final columns
le_data <- le_data |>
  mutate(
    numerator = "", #add a numerator column even though its blank, this column expected by app
    trend_axis = year, #simple description of years covered for use in chart labels
    def_period = paste0(year," (3 year rolling average)"), #full time period description for metadata
    year = as.numeric(substr(year,1,4)) + 1)|> # adjusts year column needs to be a single year value which represents midpoint of 3 year average
  select(-c(overall_rate, total_pop, proportion_pop, most_rate, least_rate, par_rr, count))


le_data_male <- le_data |>
  filter(sex==1)|>
  select(-sex)|>
  mutate(ind_id=99148)

le_data_female <- le_data |>
  filter(sex==2)|>
  select(-sex)|>
  mutate(ind_id=99149)



# Save Shiny data files

# male indicator
write_rds(le_data_male, file = paste0(profiles_data_folder, "/Data to be checked/life_expectancy_male(LTMHI_99148)_ineq.rds"))
write.csv(le_data_male, file = paste0(profiles_data_folder, "/Data to be checked/life_expectancy_male(LTMHI_99148)_ineq.csv"), row.names = FALSE)

# female indicator
write_rds(le_data_female, file = paste0(profiles_data_folder, "/Data to be checked/life_expectancy_female(LTMHI_99149)_ineq.rds"))
write.csv(le_data_female, file = paste0(profiles_data_folder, "/Data to be checked/life_expectancy_female(LTMHI_99149)_ineq.csv"), row.names = FALSE)


# # save the data as both an RDS and CSV file
# saveRDS(le_data, paste0(profiles_data_folder, "/Data to be checked/LTMHI_LE_by_depr_scot3yr_ineq.rds"))
# write.csv(le_data, paste0(profiles_data_folder, "/Data to be checked/LTMHI_LE_by_depr_scot3yr_ineq.csv"), row.names = FALSE)


run_qa(type = "deprivation", filename="life_expectancy_male(LTMHI_99148)",test_file=FALSE)
run_qa(type = "deprivation", filename="life_expectancy_female(LTMHI_99149)",test_file=FALSE)

