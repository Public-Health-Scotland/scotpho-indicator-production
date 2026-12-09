create_trend_axis_column <- function(data, year_type = c("calendar", "financial", "school", "survey", "snapshot"), 
                                  agg){
  # check function arguments
  year_type <- rlang::arg_match(year_type)
  
  if (year_type %in% c("calendar", "survey", "snapshot")){
    
    # data |>
    #   mutate(
    #     trend_axis = case_when(agg == 1 ~  as.character(year), 
    #                            TRUE ~ paste0(year - (agg - 1), "-", year)))
    
    data |>
      mutate(
        trend_axis = if (agg == 1) {
          as.character(year) # if indicator for a single year then trend_axis same as the year
        } else {
          paste0(year - (agg - 1), "-", year)  # if indicator covers multiple years then trend_axis needs to reflect all years included
        }
      )
    
    
  } else if(year_type %in% c("financial", "school")){
    
    # data |>
    #   mutate(
    #     trend_axis = case_when(agg == 1 ~ paste0(year, "/", substr(year + 1, 3, 4)),
    #                            TRUE ~ paste0(year - (agg - 1), "/", substr(year - (agg - 2), 3, 4), " - ", year,"/",substr((year + 1), 3, 4)))
    #   )
    
    data |>
      mutate(
        trend_axis = if (agg == 1) {
          paste0(year, "/", substr(year + 1, 3, 4))
        } else {
          paste0(
            year - (agg - 1), "/",
            substr(year - (agg - 2), 3, 4),
            " - ",
            year, "/",
            substr(year + 1, 3, 4)
          )
        }
      )
    
    
    
  }
  
}