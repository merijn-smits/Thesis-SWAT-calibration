# Load required libraries
library(dplyr)
library(readr)
library(tidyr)
library(stringr)
library(tools)
library(zoo)






Wapor_processing <- function(input_dir, hru_col = "HRUS") {
  #Make a list of all Wapor CSVs
  input <- list.files(path = input_dir, full.names = TRUE)
  # Initialize empty list to store results
  result_list <- list()
  
  for (file in input) {
    # Extract month from file name
    month <- paste0(file_path_sans_ext(basename(file)),'-01')
    
    # Read file
    df <- read_csv(file, show_col_types = FALSE)
    
    # Identify ET column ending with mean
    et_col <- names(df)[str_ends(names(df), "mean")]
    
    # Subset and add date
    df_sub <- df %>%
      select({{ hru_col }}, ET_Wapor = all_of(et_col)) %>%
      mutate(date = month)
    df_sub$date <- as.Date(df_sub$date, '%Y-%m-%d')-1
    # Add to list
    result_list[[length(result_list) + 1]] <- df_sub
  }
  
  # Combine all
  result_df <- bind_rows(result_list) 
  
  

  return(result_df)
}
