#read csv
joined <- read.csv('../results/validation_result_urbn.csv')%>%
  rename(nse_val = nse_et, kge_val = kge_et, mae_val= mae_et, pb_val = pb_et, run_val = run)
#select the best runs from the calibration and fetch the actual gof values, also create an extra row for the visual results
gof_sel_rank <- gof_rank[1:10,1]
gof_vals <- inner_join(gof_sel_rank, gof_all, by = 'run')
gof_vals[11,] <- NA

cal_val <- bind_cols(gof_vals,joined)

write.csv(cal_val,paste0('../results/calval_',lu_cal,'.csv'))



