
SWAT_processing <- function(sim, Wapor_zonal_stat, no_cal){
  
  #Load the part of the list containing the simulations and create an empty list
  simulation <- sim$simulation
  sim_list <- list()
  
  #Loop through each HRU result and store these in a list
  for (hru_name in names(simulation)) {
    #get the hru number from the long name
    hru_id   <- as.integer(sub('ET_mon_','',hru_name))
    
    # load the data for the hru and add a column with 
    hru_sim <- simulation[[hru_name]] %>%
      mutate(HRU = hru_id) %>%
      mutate(date = as.yearmon(date)) %>%
      relocate(HRU,date)
    
    sim_list[[length(sim_list)+1]] <- hru_sim
    
    
  }
  # Bind list into a dataframe and join with Wapor data
  sim_long <- bind_rows(sim_list)
  combined_data <- inner_join(Wapor_zonal_stat, sim_long, by = c("HRUS" = "HRU", "date" = "date"))%>%
    inner_join(no_cal, by = c("HRUS" = "gis_id", "date" = "date"))%>%
    rename(run_11 = et)

    
  
  #Calculate the area average ET per landuse type
  ET_per_landuse <- combined_data %>%
    group_by(Landuse,date) %>%
    summarise(weighted_mean = sum(ET_Wapor*Area)/sum(Area),
              across(all_of(grep("^run_\\d+$", names(combined_data), value = TRUE)), 
                     ~ sum(.x * Area) / sum(Area), 
                     .names = "{.col}"),
              .groups = 'drop')%>%
    mutate(date = as.Date(date))
  
  return(ET_per_landuse)
}
