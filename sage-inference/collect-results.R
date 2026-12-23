# Reduce this lane's registry into the result store (results/sage-inference/<run_id>.rds).
# Analysis reads the store via latest_results("sage-inference"), never the registry.
library(data.table)

source(here::here("sage-inference", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

collected <- collect_registry(conf$reg_path, lane = "sage-inference")
collected[, .N, by = .(provider, algorithm)]
