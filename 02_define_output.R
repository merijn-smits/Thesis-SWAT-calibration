# -------------------------------------------------------------------------
# Step 2: Define the simulation outputs which are returned in the SWAT runs
#
# This is a template and must be adjusted to the individual SWAT project
# -------------------------------------------------------------------------

# Load required R packages ------------------------------------------------
library(SWATrunR)

# Parameter definition ----------------------------------------------------
# Channel IDs for which simulation outputs are returned.
cha_ids <- 9
# HRU IDs for which simulation outputs are returned. E.g. all HRUs
hru_ids <- 1:305

# Output definition -------------------------------------------------------
outputs <- list(
  # Daily discharge
  flo_day = define_output(file = 'channel_sd_day',
                         variable = 'flo_out',
                         unit = cha_ids),
  # Monthly ET
  ET_mon = define_output(file = 'hru_wb_mon',
                          variable = 'et',
                          unit = hru_ids)
)
