# -------------------------------------------------------------------------
# Step 4: Analyze simulation results
# -------------------------------------------------------------------------

# Load required R packages ------------------------------------------------
library(SWATrunR)
library(SWATtunR)
library(hydroGOF)
library(tidyverse)
library(zoo)
source("SWAT_processing.R")

# Parameter definition ----------------------------------------------------

# Set land use to calibrate
lu_cal <- 'frst'


# Paths to simulation and observation data
# E.g. load the simulations with the last time stamp, if default
# save_file names in simulation runs is used.
sims <- list.files('../simulation/', pattern = '_sim$')
sim_path <- paste0('../simulation/', sims[length(sims)])


# Path to simulation for calibration per land use
Wapor_zonal_stat_file <- "C:/Users/31638/Documents/Studie/Msc_Thesis/Calibration_data/Chilobwe_WAPOR/Zonal_stat/HRU_zonal_wapor.csv"
modelled_dir <- ("../Chilobwe_3.0/Scenarios/Default/TxtInOut")


# Define time period to analyze (E.g. calibration or validation period)
# Periods for different variables can be different, but calibration and
# validation should not be mixed.
# Define split between calibration and validation
split <- as.Date("2021-12-31")


# Load and prepare simulation results
sim <- load_swat_run(sim_path)


#load and prepare WAPOR observations
Wapor_zonal_stat <- read.csv(Wapor_zonal_stat_file) %>%
  mutate(date = as.yearmon(date))

# Join observations and simulations and select only one landuse
SWAT_processed <- SWAT_processing(sim, Wapor_zonal_stat)%>%
  filter(Landuse == lu_cal)

# ggplot(SWAT_processed, aes(x = date, y = weighted_mean, color = Landuse))+
#   geom_line(size = 1) +
#   geom_point(size = 2) +
#   labs(
#     title = "Area-weighted mean value per Land Use over Time",
#     x = "Date",
#     y = "Area-weighted mean value",
#     color = "Land Use"
#   ) +
#   theme_bw() +
#   theme(
#     plot.title = element_text(hjust = 0.5),
#     legend.position = "bottom"
#   )

 # Extract parameter set
par_vals <- sim$parameter$values



# # Extract relevant output variables

 et_sim <- SWAT_processed[c(-3,-1)] %>%
   filter(date <= split)
# 
# 
# # E.g. if FDC segments should be evaluated, calculate the
# # FDC for the simulated discharges
# flow_fdc_sim <- calc_fdc(flow_sim)


# Load and prepare observations -------------------------------------------
# E.g. discharge observations
 et_obs <- SWAT_processed[2:3] %>%
   filter(date <= split)


# # E.g. if FDC segments should be evaluated, calculate the
# # FDC for the simulated discharges
# flow_fdc_obs <- calc_fdc(flow_obs)
# 


# Calculate goodness-of-fit values ----------------------------------------
# E.g. to calculate typical indices such as NSE, KGE, pbias, etc. for discharge
gof_et <- calc_gof(sim = et_sim, obs = et_obs,
                     funs = list(nse_cal = NSE, kge_cal = KGE, pb_cal = pbias, mae_cal = mae
                                 ))

# # Calculate RSR for different discharge FDC sections (as proposed in
# # Pfannerstill et al., 2014 (https://doi.org/10.1016/j.jhydrol.2013.12.044))
# gof_fdc <- calc_fdc_rsr(fdc_sim = flow_fdc_sim, fdc_obs = flow_fdc_obs,
#                         quantile_splits = c(5, 20, 70, 95))


# E.g. if all calculated GOF tables should be joined to one table
gof_all <- list(gof_et) %>%
  reduce(., left_join, by = 'run')

# Visual analysis of goodness-of-fit --------------------------------------
# A very useful tool to assess multiple criteria at the same time is to
# plot a parameter identifiability plot.
# I recommend to look at goodness-of-fit indices of different variables
# at the same time to identify trade offs in parameter ranges. Too many
# indices in one plot may be hard to assess. Therefore, a selection of
# indices for plotting is recommended.
gof_sel <- select(gof_all, run, nse_cal, kge_cal, pb_cal, mae_cal)

# It is always good to get a general overview of the summary statistics of the
# calculated GOF indices.
summary(gof_sel)

# plot_parameter_identifiability(parameters = par_vals,
#                                objectives = gof_sel,
#                                run_fraction = 0.2)

# Another typical approach to analyze goodness-of-fit to parameter changes is
# to plot dotty plots. Here is just one example, to get a full picture of
# how to update parameter ranges the assessment of multiple dotty plots may
# be neccesary.
plot_dotty(par = par_vals, gof_all$kge_cal, n_col = 5, trend = TRUE)

# If the model performance must be improved and e.g. the parameter
# identifiability plot clearly suggests to update parameter ranges for relevant
# parameters it is recommended to go back to step 1, update the parameter
# boundaries, perform simulations for the new parameter combinations and again
# analyze them with this script.

# Selection of parameter sets ---------------------------------------------
# If the model performance is acceptable there are different approaches to select
# acceptable parameter sets, e.g. by defining thresholds for goodness-of-fit
# indices, or by ranking model runs. The following gives 3 examples to
# identify an ensemble of acceptable parameter combinations.

# Ranking simulations runs based on ranks or normalized values of
# goodness-of-fit indices. Careful here that ranking is always done from smallest
# to largest value. Therefore the indices must be modified before.
gof_adj <- gof_sel %>%
  mutate(nse_cal = - nse_cal,
         pb_cal =  abs(pb_cal),
         kge_cal = - kge_cal,
         mae_cal = mae_cal

        )

# Ranking could be done with two different types of ranking either type = 'rank'
# which uses absolute ranks, or with type = 'norm' which uses normalized
# goodness-of-fit values and therefore accounts for differences in the
# performances.
gof_rank <- rank_gof(gof_adj, type = 'norm')
# Here just the first 10 runs of the ranked GOF indices are selected.
run_sel <- gof_rank$run[1:10]
run_ids <- run_to_id(run_sel)


# Extract parameter sets from the then best runs and add optimized values based on visual inspection of the graphs
par_sel <- par_vals[run_ids,]
cal_result <- run_sel%>%
  bind_cols(run = par_vals[run_ids,])%>%
  rename(run = ...1)%>%
  inner_join(gof_sel)

# # The parameters    esco,awc,cn2,cn3 ,latq,bd  ,perco,alpha
# par_sel_vis <- data.frame(alpha    =  0.05,
#                           awc      =  0.1,
#                           bd       =  -0.1,
#                           bf_max   =  1.2,
#                           canmax   =  10,
#                           cn2      =  -0,05,
#                           cn3_swf  =  0,8,
#                           esco     =  0,9,
#                           k        =  0,
#                           lat_ttime=  0,
#                           latq_co  =  0.01,
#                           perco    =  0,25,
#                           revap_co =  ,
#                           revapmin =  , 
#                           )
# par_vis_set <- data.frame(par_sel_vis)
#names(par_vis_set) <- names(parameter_boundaries)

# #run the parameter set from the visual calibration
# # Perform simulation runs
# extra_set <- run_swatplus(project_path     = model_path,
#                          output           = outputs,
#                          parameter        = par_vis_set,
#                          start_date       = start_date,
#                          end_date         = end_date,
#                          start_date_print = start_date_print,
#                          n_thread         = n_cores,
#                          save_path        = save_path,
#                          save_file        = "visual_inspect_urbn",
#                          split_units      = TRUE, # better set TRUE for large number of units
# )
# #post process the data
# SWAT_processed <- SWAT_processing(extra_set, Wapor_zonal_stat)%>%
#   filter(Landuse == lu_cal)
# 
# et_extra <- SWAT_processed[c(-3,-1)] %>%
#   filter(date <= split)
# 
# et_obs <- SWAT_processed[2:3] %>%
#   filter(date <= split)
# 
# #calculate the GOF for the visual run and add to the cal_result df
# gof_vis <- calc_gof(sim = et_extra,
#                     obs = et_obs,
#                     funs = list(nse_cal = NSE, kge_cal = KGE, pb_cal = pbias, mae_cal = mae
#                     ))
# vis_result <- data.frame("run_1001", par_sel_vis, gof_vis[2:5])
# names(vis_result) <- names(cal_result)
# cal_result <- rbind(cal_result,vis_result)





# The second approach is to select parameter combinations based on threshold
# values for GOF indices. Here e.g. for NSE and pbias for discharge and N loads.
# run_sel <- which(gof_sel$nse_et> 0.5 & gof_sel$nse_n > 0.7 &
#                  abs(gof_sel$pb_q) < 5 & abs(gof_sel$pb_n) < 20)
# run_ids <- run_to_id(run_sel)

# View simulated time series ----------------------------------------------
# The simulated time series should be plotted to analyze the strengths and
# weaknesses of the model simulations. SWATtunR offers some interactive
# plot view functions.

et_sel <- et_sim[,c(1,1+run_ids)]%>%
  inner_join(et_obs, by = 'date')%>%
  rename(Wapor = weighted_mean)%>%
  pivot_longer(cols = 2:12, values_to = 'ET', names_to = 'run')

ggplot(et_sel, aes(x=date, y = ET, color = run))+
  geom_line(size = 0.5)+
  geom_point(size = 1)

view_timeseries(et_sim, et_obs, run_ids = run_ids, y_label = 'ETa (mm/month)')


## Add parameter change definitions to the parameter change data frame
colnames(par_vals) <- substr(sim$parameter$definition$full_name,1,nchar(sim$parameter$definition$full_name)-18)

 ## Write multiple or a single 'calibration.cal' file
write_cal_file(par = par_vals,
               write_path = modelled_dir,
               i_run = c(1)) ## For single i_run = 1

