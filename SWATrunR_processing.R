 #### processing of SWATrunR output ####
 
library(dplyr)
library(tibble)
library(zoo)
 
SWATrunR_processing <- function(et_modelled, Wapor_long_df, SWAT_dir){

  # Extract the simulation list
  et_list <- et_modelled$simulation
  
  # Initialize list to store output
  long_list <- list()
  
  # Loop through the list elements
  for (hru_name in names(et_list)) {
    hru_data <- et_list[[hru_name]]
    
    
    # Extract only the number from the name
    hru_id <- as.integer(sub("et_", "", hru_name))
    
    
    # Select the data from the tibble to a dataframe
    hru_df <- hru_data %>%
        select(date, ET_SWAT = run_01) %>%       #select ET data FROM ONE RUN??
        mutate(HRUS = hru_id) %>%
        mutate(date = as.yearmon(date))         #mutate datatype to be the same as in WAPOR_processed.
      
    
    # Paste the data to the list    
      long_list[[length(long_list) + 1]] <- hru_df
  }
  
  # Combine into long dataframe
  SWAT_long_df <- bind_rows(long_list) %>%
    select(HRUS, date, ET_SWAT)
  
  #join Wapor and modelled data
  combined_data <- inner_join(SWAT_long_df,Wapor_long_df, by = c("HRUS", "date"))
  
  #join with LULC and soil data
  HRU_data <- read.delim(paste0(modelled_dir,"/hru-data.hru"),skip = 1, sep = "") %>%
    select(c(HRUS = id, LULC = lu_mgt, soil ))
  HRU_data$LULC <- substr(HRU_data$LULC, 1,4)
  combined_data <- inner_join(combined_data,HRU_data, by = "HRUS")
  
  #join with hru area
  HRU_Area <- read.delim(paste0(modelled_dir,"/hru.con"),skip = 1, sep ="") %>%
    select(c(HRUS = id, area))
  combined_data <- inner_join(combined_data,HRU_Area, by = "HRUS")
  
  return(combined_data)
  
}

