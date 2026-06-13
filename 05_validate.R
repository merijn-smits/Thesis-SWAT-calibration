# -------------------------------------------------------------------------
# Step 5: Validating SWAT model
# -------------------------------------------------------------------------

# Load required R packages (if not yet done)-------------------------------
library(SWATrunR)
library(SWATtunR)
library(hydroGOF)
library(tidyverse)


# Path to the SWAT+ project folder.
model_path <- '../Chilobwe_calibrated/Scenarios/Default/TxtInOut'


# Start date of the simulation for the validation period.
# This should be at least 2 years before 'start_date_print' and the start of the
# validation period to ensure the model reaches a steady state.
start_date <- split-3*365
# End date of simulation of validation period
end_date <- '2024-11-29'
# Start date for printing of validation simulation outputs
start_date_print <- split

# Number of cores used for parallel simulation runs
n_cores <- 5

# Name of the folder where simulation results will be saved incrementally.
# To continue writing to existing saved runs, replace by the name of the
# existing save_file.
save_file_name <- paste0(format(Sys.time(), '%Y%m%d%H%M'), '_sim_val_',lu_cal)

# Path where the simulation results are saved.
# Default the simulations are saved in the calibration project
# in the sub-folder /simulation
save_path <- '../simulation'

## The main step in validation is to run only selected parameter sets
parameter_set_valid <- cal_result[2:3]
names(parameter_set_valid) <- names(parameter_boundaries)




# Perform simulation runs
et_mod_valid <-  run_swatplus( project_path     = model_path,
                               output           = outputs,
                               parameter        = parameter_set_valid,
                               start_date       = start_date,
                               end_date         = end_date,
                               n_thread         = n_cores,
                               split_units      = TRUE, # better set TRUE for large number of units
                               save_file        = save_file_name,
                               save_path        = save_path,
                               start_date_print = start_date_print
)

 # Parameter definition ----------------------------------------------------
# Paths to simulation and observation data
# E.g. load the simulations with the last time stamp, if default
# save_file names in simulation runs is used.


sims <- list.files('../simulation/', pattern = paste0('[0-9]{12}_sim_val_',lu_cal))
sim_path <- paste0('../simulation/', sims[length(sims)])
et_mod_valid <- load_swat_run(sim_path)
  

# Join observations and simulations and select only one landuse
SWAT_processed_valid <- SWAT_processing(et_mod_valid, Wapor_zonal_stat)%>%
  filter(Landuse == lu_cal)


# Extract parameter set

par_valid <- et_mod_valid$parameter$values




# # Extract relevant output variables

et_sim_valid <- SWAT_processed_valid[c(-3,-1)] %>%
  filter(date > split)
# 
# 
# # E.g. if FDC segments should be evaluated, calculate the
# # FDC for the simulated discharges
# flow_fdc_sim <- calc_fdc(flow_sim)


# Load and prepare observations -------------------------------------------
# E.g. discharge observations
et_obs_valid <- SWAT_processed_valid[c(2,3)] %>%
  filter(date > split)

# # E.g. if FDC segments should be evaluated, calculate the
# # FDC for the simulated discharges
# flow_fdc_obs <- calc_fdc(flow_obs)
# 


# Calculate goodness-of-fit values ----------------------------------------
# E.g. to calculate typical indices such as NSE, KGE, pbias, etc. for discharge
gof_et_valid <- calc_gof(sim = et_sim_valid, obs = et_obs_valid,
                     funs = list(nse_et = NSE, kge_et = KGE, pb_et = pbias, mae_et = mae
                     ))

# # Calculate RSR for different discharge FDC sections (as proposed in
# # Pfannerstill et al., 2014 (https://doi.org/10.1016/j.jhydrol.2013.12.044))
# gof_fdc <- calc_fdc_rsr(fdc_sim = flow_fdc_sim, fdc_obs = flow_fdc_obs,
#                         quantile_splits = c(5, 20, 70, 95))


# E.g. if all calculated GOF tables should be joined to one table
gof_all_val <- list(gof_et_valid) %>%
  reduce(., left_join, by = 'run')

# Visual analysis of goodness-of-fit --------------------------------------
# A very useful tool to assess multiple criteria at the same time is to
# plot a parameter identifiability plot.
# I recommend to look at goodness-of-fit indices of different variables
# at the same time to identify trade offs in parameter ranges. Too many
# indices in one plot may be hard to assess. Therefore, a selection of
# indices for plotting is recommended.
gof_sel_val <- select(gof_all_val, run, nse_et, kge_et, pb_et, mae_et)

summary(gof_sel_val)

# Ranking simulations runs based on ranks or normalized values of
# goodness-of-fit indices. Careful here that ranking is always done from smallest
# to largest value. Therefore the indices must be modified before.
gof_adj_val <- gof_sel_val %>%
  mutate(nse_et = - nse_et,
         pb_et =  abs(pb_et),
         kge_et = - kge_et,
         mae_et =  mae_et
         
  )

# Ranking could be done with two different types of ranking either type = 'rank'
# which uses absolute ranks, or with type = 'norm' which uses normalized
# goodness-of-fit values and therefore accounts for differences in the
# performances.
gof_rank_val <- rank_gof(gof_adj_val, type = 'norm') %>%
  mutate(rank = row_number(),
         run = run,
         .keep = 'used')

# Plot all the validation runs and the Wapor ET in one graph.

valid_long <- pivot_longer(SWAT_processed_valid,
                           cols = c(grep('run_', names(SWAT_processed_valid)),'weighted_mean'),
                           names_to = 'runs',
                           values_to = 'ET')%>%
  filter(date> split)

ggplot(valid_long, aes(x=date, y = ET, color = runs))+
  geom_line(size = 0.5)+
  geom_point(size = 1)



  # Paste the GOF values, GOF ranks, and parameter values  togeter and save to file.
joined <- inner_join(bind_cols(gof_sel_val,
                               par_valid),
                     gof_rank_val,
                     by = 'run')%>%
  rename(nse_val = nse_et, kge_val = kge_et, mae_val= mae_et, pb_val = pb_et, run_val = run)

cal_val_result = bind_cols(cal_result, joined[c(2:5,8)])

write.csv(cal_val_result,paste0('../results/validation_result_',lu_cal,'.csv'))

#params_result[[lu_cal]] <-cal_val_result[1,2:3]

 # Print the mean GOF values for all runs
#gof_sel_val[names(gof_sel_val)[names(gof_sel_val) != "run"]] %>% summarise_all(mean)

# For plotting options or extension to different variables, etc., see the the
# 04_analyze_results.R script.
