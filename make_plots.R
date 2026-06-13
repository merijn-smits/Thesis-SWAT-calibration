##code to create full plots of the selected runs
#libs
library(SWATrunR)
library(SWATtunR)
library(hydroGOF)
library(tidyverse)
library(lubridate)
source("SWAT_processing_no_cal.r")


#landuse to calibrate
lu_cals <- c("agrl", "rnge","frst","urbn")

#load wapor
Wapor_zonal_stat_file <- "C:/Users/31638/Documents/Studie/Msc_Thesis/Calibration_data/Chilobwe_WAPOR/Zonal_stat/HRU_zonal_wapor.csv"
Wapor_zonal_stat <- read.csv(Wapor_zonal_stat_file) %>%
  mutate(date = as.yearmon(date))


#load parameters
params_list <- list()

for (lu_cal in lu_cals) {
params <- read.csv(paste0("../results/validation_result_", lu_cal,".csv"))[c(3:4)]
colnames(params) <- paste0(colnames(parameter_boundaries)," | landuse = ",lu_cal)
params <- params[,grep("esco|cn3_swf",names(params))]
params_list[[lu_cal]] <- params
}

full_params <- bind_cols(params_list)


#start and end time
start_date <- "2016-01-01"
start_date_print <- "2018-01-01"
end_date <- "2024-12-31"

colnames(full_params) <- paste0(sub("\\..*","_",colnames(full_params)),sub("^.*(.{4})$","\\1",colnames(full_params)),"::",colnames(full_params))

  
full_run <- run_swatplus( project_path     = model_path,
                          output           = outputs,
                          parameter        = full_params,
                          start_date       = start_date,
                          end_date         = end_date,
                          n_thread         = n_cores,
                          split_units      = TRUE, # better set TRUE for large number of units
                          save_file        = "plotting_run",
                          save_path        = "../simulation",
                          start_date_print = start_date_print
)

for (lu_vis in lu_cals) {
  

#load the no_cal data
full_run <- load_swat_run("../simulation/urbn_urld")
 
no_cal <- read.delim(paste0(model_path,"/hru_wb_mon.txt"), skip = 1, sep = "")[-1,]%>%
  select(gis_id,mon,yr,
         et)%>%
  mutate(date = as.yearmon(make_date(year = yr,month = mon, day = 1), "%Y-%m"))%>%
  select(!c(mon,yr))%>%
  mutate(et = as.numeric(et),
         gis_id = as.numeric(gis_id))
 
#process and pivot to long format
processed <- SWAT_processing(full_run, Wapor_zonal_stat, no_cal)%>%
  filter(Landuse == lu_vis)%>%
  rename(Wapor = weighted_mean, no_cal = run_11)



processed <- processed%>%
  pivot_longer(cols = c(Wapor, starts_with("run")),
               names_to = "run",
               values_to= "ET")

# create plot and save image
ggplot(processed, aes(x = date, y = ET))+
  geom_line(aes(color = run))+
  labs(title = (paste0("10 best calibration runs for ", lu_vis, " ")),
       y = "ET(mm/month)")+
  theme_bw()+
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1 ),
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5)
  )+
  guides(color = guide_legend(nrow = 1))
ggsave(paste0("../results/cal_plot_",lu_vis,"_final_3.png"))
}
#create a table with all GOF values combined
result_list <- list()
for (lu_cal in lu_cals) {
  params <- read.csv(paste0("../results/validation_result_", lu_cal,".csv"))[3:13]%>%
    filter(rank == 1)%>%
    mutate(landuse = lu_cal)
  result_list[[lu_cal]] <- params
  }
full_result <- bind_rows(result_list,)
write.csv(full_result,"../results/calibration_results.csv")

  