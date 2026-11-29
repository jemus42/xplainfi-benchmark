# Reduce this lane's registry into the result store (results/calibration/<run_id>.rds).
# Analysis reads the store via latest_results("calibration"), never the registry.
library(data.table)

source(here::here("calibration", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

collected <- collect_registry(conf$reg_path, lane = "calibration")
collected[, .N, by = .(provider, algorithm)]
