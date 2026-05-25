#Scotland 

# what is the size of the population for each of the within scotland SIMD deciles - 
# tell me how many datazones, what is the size/proportion of the population in each of the deprivation deciles

# taken from population deprive script but edited to generate deciles not quintiles


# ~~~~~~~~~~~~~~~~~~~~~~~~
# Dependencies ----
# ~~~~~~~~~~~~~~~~~~~~~~~~
source("functions/main_analysis.R")
library(phslookups) # for get_simd_datazone() function to read in SIMD versions from cl-out

# uncomment and run below to install phslookups package:
# remotes::install_github("Public-Health-Scotland/phslookups")



# ~~~~~~~~~~~~~~~~~~~~~~~
# SIMD versions ----
# ~~~~~~~~~~~~~~~~~~~~~~~

# Details about each version of SIMD - matches Table 4 of PHS deprivation guidance:
# https://publichealthscotland.scot/media/24056/2023-12-phs-deprivation-guidance-v35.pdf

# dz_year = whether datazones are 2001/2011 based
# pop_year = year of population used in the index
# trend_years = period each version of SIMD should be applied to

simd_info <- list(
  # SIMD 2004 pop_year should be 2001 but our pop lookups only start at 2002
  "2004" = list(dz_year = "2001", pop_year = 2002, trend_years = 2002:2003),
  "2006" = list(dz_year = "2001", pop_year = 2004, trend_years =  2004:2006),
  "2009v2" = list(dz_year = "2001", pop_year = 2007, trend_years = 2007:2009),
  "2012" = list(dz_year = "2001", pop_year = 2010, trend_years = 2010:2013),
  "2016" = list(dz_year = "2011", pop_year = 2014, trend_years = 2014:2016),
  "2020v2" = list(dz_year = "2011", pop_year = 2017, trend_years = 2017:2023)
)



# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Get population estimates data ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Early versions of SIMD are based on 2001 DZs and more recent versions are based on 2011 DZs
# Therefore use pop estimates based on both 2001 and 2011 DZs for different years of this indicators time series
pop_data <- list(
  "2001" = "DZ01_pop_basefile.rds",
  "2011" = "DZ11_pop_basefile.rds"
)


# read in both pop files, aggregate to get totals per DZ and year for different age groups 
# might take a few secs as files are massive!
pop_data <- imap(pop_data, ~ {
  
  # x. refers to the filename from 'pop_data' list above
  readRDS(file.path(profiles_data_folder, "Lookups/Population/", .x)) |>
    group_by(across(contains("datazone")), year) |>
    summarise(
      all_ages = sum(denominator), # total pop
      under26 = sum(denominator[age >= 0 & age <= 25]), # 0-25 pop (i.e. 'young people')
      working_age = sum(denominator[age >= 16 & age <= 64]), # 16-64 pop (i.e. 'working age')
      .groups = "drop"
    ) |>
    rename(datazone = 1)
})


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Get HSCP localities -----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# localities are not an  official geography with set of standard codes 
# so are not part of any of the SIMD lookups - have to add them on as a column 
localities <- readRDS(file.path(profiles_data_folder, "Lookups", "Geography", "DataZone11_HSCLocality_Lookup.rds")) |>
  select(datazone = datazone2011, hscp_locality)


# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Read in SIMD lookups  ----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


# Read in each SIMD version and save into a named list of dataframes
# For each version:
simd_data <- imap(simd_info, ~ {
  
  
  ## get SIMD lookup from cl-out
  # '.y' refers to the SIMD version e.g. "2020v2"
  phslookups::get_simd_datazone(simd_version = .y) |>
    select(
      # select geography cols
      datazone = 1,
      any_of(c(
        "intzone2011" = matches("^intzone2011$", ignore.case = TRUE),
        "ca2019" = matches("^CA2019$", ignore.case = TRUE),
        "hscp2019" = matches("^HSCP2019$", ignore.case = TRUE),
        "hb2019" = matches("^HB2019$", ignore.case = TRUE)
      )),
      # select overall SIMD rank col and individual domain rank cols
      any_of(c(
        "overall" = matches(paste0("^simd", .y, "_?rank$")),
        "access" = ends_with("_access_rank"),
        "income" = ends_with("_inc_rank"),
        "crime" = ends_with("_crime_rank"),
        "employment" = ends_with("_emp_rank"), 
        "education" = ends_with("educ_rank"), # not currently being used
        "housing" = ends_with("house_rank"), # not currently being used
        "health" = ends_with("hlth_rank")
      ))
    ) |>
    # add localities column 
    left_join(localities, by = "datazone") |>
    # add scotland column 
    mutate(scotland = "S00000001") |>
    # move columns so all geo cols next to eachother
    relocate(c("hscp_locality", "scotland"), .after = "hb2019")
  
})




# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Calculate population weighted quintiles: -----
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# We calculate population weighted quintiles separately for each SIMD version, domain and age group.
# For example, in SIMD2020v2 the 'access' domain will have quintiles calculated 3 different ways:
# 20% of the total population are each in each quintile
# 20% of 0-64 population are in each quintile
# 20% of 0-25 are in each quintile

## Step 1 ----
# For each SIMD version, get pop estimates for the year that SIMD is based on 
# e.g. for SIMD2020v2: 
# a. take pop estimates based on 2011 datazones (.x$dz_year == 2011)
# b. filter on 2017 (.x$pop_year == 2017)
simd_index_pop <- imap(simd_info, ~ {
  
  pop_data[[.x$dz_year]] |>
    filter(year == .x$pop_year) |>
    rename(index_year = year)
})




## Step 2 ----
# For each SIMD, join with pop index year data
# e.g. for SIMD 2020v2
# join simd data (.x == "2020v2") with the index pop for that simd version (.y == "2020v2")
# so that the 3 population columns are added on to the SIMD 
simd_data <- imap(simd_data, ~ {
  left_join(.x, simd_index_pop[[.y]], by = "datazone")
})


## Step 3 ----
# For each SIMD pop index data, divide the total population into 5 equal intervals for 3 different age groups:
# These are used as break points when calculating quintiles based on different age groups

# e.g. for SIMD2020v2:
# create intervals between 0 and 5,424,800 (total population in 2017)
# create intervals between 0 and 3,494,791 (total 16-64 population in 2017)
# create intervals between 0 and 1,589,458 (total 0-25 population in 2017)
decile_breaks <- map(simd_data, ~ {
  list(
    "all_ages" = seq(from = 0, to = sum(.x$all_ages), length.out = 11),
    "working_age" = seq(from = 0, to = sum(.x$working_age), length.out = 11),
    "under26" = seq(from = 0, to = sum(.x$under26), length.out = 11)
  )
})



## Step 4 ----
# For each SIMD version, calculate quintiles for each domain using breaks created above for different age groups

# e.g for SIMD2020v2, go through each of the 5 domain rank cols one at a time and:
# order data from most (rank number 1) to least deprived for that particular domain
# calculate quintiles based on total population:
# calculate quintiles based on 0-25 population:
# calculate quintiles based on 16-64 population:
simd_deciles <- imap(simd_data, ~ {
  
  # take each domain column in turn and:
  reduce(
    c("overall", "access", "income", "crime", "employment","health","education","housing"
    ),
    function(df, domain) {
      
      # check if domain exists first (e.g. SIMD2004 doesn't have crime domain)
      # if the column exists then:
      if (domain %in% names(df)) {
        df |>
          
          # a. order domain col from most-least deprived 
          arrange(!!sym(domain)) |> 
          
          # b. calculate that domains quintiles based on all ages 
          mutate("{domain}_centile_all_ages" := cut(cumsum(all_ages),
                                                    breaks = decile_breaks[[.y]]$all_ages,
                                                    labels = 1:10,
                                                    include.lowest = TRUE)) |>
          
          # calculate that domains quintiles based on working age population (16-64)
          mutate("{domain}_centile_working_age" := cut(cumsum(working_age),
                                                       breaks = decile_breaks[[.y]]$working_age,
                                                       labels = 1:10,
                                                       include.lowest = TRUE)) |>
          
          # calculate that domains quintiles based on young population (0-25)
          arrange(!!sym(domain)) |>
          mutate("{domain}_centile_under26" := cut(cumsum(under26),
                                                   breaks = decile_breaks[[.y]]$under26,
                                                   labels = 1:10,
                                                   include.lowest = TRUE)) |>
          # remove domain rank col
          select(-!!sym(domain))
      } else {
        df 
      }
      
    },
    .init = .x
  ) |>
    select(-c(under26, all_ages, working_age))
  
})


## Step 5 ----
# apply correct versions of SIMD to correct population data
# e.g. e.g. for SIMD2020v2, take 2011 pop estimates and filter from years 2017 - 2023
# and join pop data with that version of SIMD
simd_pop_data <- imap(simd_info, ~ {
  
  pop_data[[.x$dz_year]] |>
    filter(year %in% .x$trend_years) |>
    left_join(simd_deciles[[.y]], by = "datazone")
  
})



# Uncomment code below for a run through of steps 1-5:
# Example run through for SIMD2020v2:
# simd2020v2_index_pop <- simd_index_pop[["2020v2"]] # Step 1 result: get 2017 pop estimates (DZ11 based)
# simd2020v2_data <- simd_data[["2020v2"]] # Step 2 result: join SIMD2020v2 with 2017 pop estimates
# simd2020v2_quint_breaks <- quint_breaks[["2020v2"]] # Step 3 result: calculate population breakpoints 
# simd2020v2_quintiles <- simd_quintiles[["2020v2"]] # Step 4 result: calculate quintiles
# simd2020v2_pop_data <- simd_pop_data[["2020v2"]] # Step 5 result: use new SIMD2020v2 lookup with pop estimates from 2017-2023 (DZ11 based)
# rm(list = ls(pattern = 'simd2020v2'))


# tidy global env:
rm(localities, pop_data, decile_breaks, simd_data, simd_index_pop, simd_deciles, simd_info)



## Step 6: Convert data list into a single dataframe
# and add a column to signify which SIMD version has been applied
# note there will be NAs for SIMD2004 crime domain as doesn't exist
# and NAs for IZs/localities until 2015 as they cannot be mapped to 2001 dzs
result_decile <- imap_dfr(simd_pop_data, ~ mutate(.x, simd_version = .y))


#####################################################################################################.
## end of common processing - after this point the files can be processed in different ways
## to provide different insights around deprivation and populations living in deprived areas/

## you can choose to look at an area and see how the populations living in deciles has changed (ie monitor populations living in deprivation over time)
## you can choose to look at areas and see how specific datazones in that area change over time (ie look for areas of persistent deprivation over time)

#####################################################################################################.


#drop some of the fields so its easier to explore what we have
result_filtered <- result_decile |>
  select(datazone, year, all_ages, ca2019,hb2019,hscp2019,hscp_locality, index_year,overall_centile_all_ages, simd_version)


#pivot wider gives df which lists all dz, what organisations they belong to and which deprivation decile they are for each year
filter_wider <- result_filtered |>
  arrange(datazone,year) |>
  select(-index_year, -simd_version, -all_ages)|>
  pivot_wider(names_from = year,names_prefix = "y",values_from = overall_centile_all_ages) |>
  select(datazone:hscp_locality,y2004,y2006,y2009,y2012,y2016,y2020)
  
  
filter_wider <-filter_wider |>
  select(datazone:hscp_locality,y2016,y2020) |>
  filter(as.numeric(str_extract(datazone, "\\d+")) > 1006506)|> #filter for the dz11 only (anything above 6506 is a 2011 datazone)
  mutate(across(y2016:y2020, as.numeric)) |> # Convert the decile values to numeric across all columns
  mutate(decile_sum=rowSums(across(y2016:y2020), na.rm = TRUE)) # total of deciles across all the years, can be used to indicate of how many years in most deprived decile




#which are the datazones in most deprived decile in both iterations of the SIMD (2016 and 2020 - the only versions that are )
persistent_most_deprived <- filter_wider |>
  filter(decile_sum==20)



# Explore how simd classification for each dz has changed over time.
# 
# #which datazones have been in the most deprived decile since 2011 (thats as far as we can go since dz2011 start then)
# persistent_deprivation <- filter_wider|>
#   select(-(y2002:y2013)) |> # deselect earlier years since these are 2001 datazone
#   filter(as.numeric(str_extract(datazone, "\\d+")) > 1006506)|> #filter for the dz11 only (anything above 6506 is a 2011 datazone)
#   mutate(across(y2014:y2023, as.numeric)) %>% # Convert the decile values to numeric across all columns
#   mutate(decile_sum=rowSums(across(y2014:y2023), na.rm = TRUE)) # total of deciles across all the years, can be used to indicate of how many years in most deprived decile


persistent_most_deprived <- persistent_deprivation |>
  filter(decile_sum==10)


result_council <- persistent_most_deprived %>%
  group_by(ca2019) %>% 
  summarize(persistent_deprived_dz = paste(datazone, collapse = ", "),
            count_dz=n())

result_hb <- persistent_most_deprived %>%
  group_by(hb2019) %>% 
  summarize(persistent_deprived_dz = paste(datazone, collapse = ", "),
            count_dz=n())

result_hscp <- persistent_most_deprived %>%
  group_by(hscp2019) %>% 
  summarize(persistent_deprived_dz = paste(datazone, collapse = ", "),
            count_dz=n())

result_locality <- persistent_most_deprived %>%
  group_by(hscp_locality) %>% 
  summarize(persistent_deprived_dz = paste(datazone, collapse = ", "),
            count_dz=n())








#currently deprived - but previously less deprived
p_increasing_deprivation <- persistent_deprivation |>
  filter(y2020==1) |>
  filter(decile_sum !=10)

#currently less deprived - but previously was more deprived
p_decreasing_deprivation <- persistent_deprivation |>
  filter(y2014==1) |>
  filter(decile_sum !=10)

# Assuming 'var1' and 'var2' each have 10 unique categories
contingency_table <- table(persistent_deprivation$y2014, persistent_deprivation$y2023)

# View it
print(contingency_table)


library(reactable)
library(dplyr)
library(tibble)

# 1. Create the table and convert to data frame
# 'as.data.frame.matrix' preserves the 10x10 shape
ct_data <- as.data.frame.matrix(table(presistent_deprivation$y2014, presistent_deprivation$y2023))%>%
  rownames_to_column("SIMD decile")

# 2. Render in reactable
reactable(ct_data, 
          rownames = TRUE, # Shows the "Smoke" categories
          columns = list(
            # Customize the row names column header
            .rownames = colDef(name = "SIMD 2014", style = list(fontWeight = "bold"))
          ),
          columnGroups = list(
            # Add a header spanning all exercise columns
            colGroup(name = "SIMD 2023", columns = colnames(ct_data))
          ),
          compact = TRUE, 
          bordered = TRUE, 
          striped = TRUE,
          defaultPageSize = 10)

ctab_total <- addmargins(ct_data)

ctab_total_df <- as.data.frame.matrix(ctab_total)

reactable(ctab_total_df, rownames = TRUE)


