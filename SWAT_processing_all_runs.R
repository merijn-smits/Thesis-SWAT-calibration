#### processing of SWATrunR output ####

library(dplyr)
library(tibble)
library(zoo)
library(stringr)

SWATrunR_processing <- function(et_modelled, Wapor_long_df, SWAT_dir){
  
  # Extract the simulation list
  et_list <- et_modelled$simulation
  
  # Initialize list to store output
  long_list <- list()
  
  # Loop through the list elements
  for (hru_name in names(et_list)) {
    hru_data <- et_list[[hru_name]]
    
    # Extract only the number from the name
    hru_id <- as.integer(sub("ET_mon_", "", hru_name))
    
    # Find the run columns (those starting with "run_")
    run_cols <- grep("^run_0*[0-9]+$", names(hru_data), value = TRUE)
    
    # Rename them to run_X
    new_names <- vapply(run_cols, function(x) {
      digits <- sub("^run_", "", x)              # extract numeric part
      width  <- nchar(digits)                    # preserve original width
      sprintf(paste0("run_%0", width, "d"), as.integer(digits))
    }, character(1))
    names(hru_data)[match(run_cols, names(hru_data))] <- new_names
    
    # Select only date and renamed ET_run_* columns
    hru_df <- hru_data %>%
      select(date, all_of(new_names)) %>%
      mutate(HRUS = hru_id) 
    
    # Store in list
    long_list[[length(long_list) + 1]] <- hru_df
  }
  
  # Combine into long dataframe
  SWAT_long_df <- bind_rows(long_list) %>%
    relocate(HRUS, date)  # make HRUS + date the first two columns
  
  # Join Wapor and modelled data
  combined_data <- inner_join(SWAT_long_df, Wapor_long_df, by = c("HRUS", "date"))
  
  # Join with LULC and soil data
  HRU_data <- read.delim(file.path(SWAT_dir, "hru-data.hru"), skip = 1, sep = "") %>%
    select(HRUS = id, LULC = lu_mgt, soil)
  HRU_data$LULC <- substr(HRU_data$LULC, 1, 4)
  combined_data <- inner_join(combined_data, HRU_data, by = "HRUS")
  
  # Join with HRU area
  HRU_Area <- read.delim(file.path(SWAT_dir, "hru.con"), skip = 1, sep = "") %>%
    select(HRUS = id, area)
  combined_data <- inner_join(combined_data, HRU_Area, by = "HRUS")
  
  et_per_LULC <- list()
  
  for (LU in unique(combined_data$LULC)) {
  
  # select just one landuse and coerce date to date format
  selected_data <- combined_data %>%
    filter(LULC == LU) %>%
    mutate(Date = as.yearmon(date))
  
  # get all available run columns
  run_cols <- grep("^run_\\d+$", names(selected_data), value = TRUE)
  runs_to_plot <- sub('run_', "",run_cols)
  
  # subset run columns based on user input
  selected_runs <- paste0("run_", runs_to_plot)
  selected_runs <- intersect(selected_runs, run_cols)  # safeguard

  # compute weighted averages
  ET_per_LULC <- selected_data %>%
    group_by(date) %>%
    summarise(
      ET_Wapor_weighted = sum(ET_Wapor * area) / sum(area),
      across(all_of(selected_runs), 
             ~ sum(.x * area) / sum(area), 
             .names = "{.col}"),
      .groups = "drop"
    )
  
  

  #save to the dataframe
  et_per_LULC[[LU]] <- ET_per_LULC
  }
  return(et_per_LULC)
}
 