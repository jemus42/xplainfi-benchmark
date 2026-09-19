# Reduce this lane's registry into the result store (results/runtime/<run_id>.rds).
# Analysis reads the store via latest_results("runtime"), never the registry.
library(data.table)

source(here::here("runtime", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

collected <- collect_registry(conf$reg_path, lane = "runtime")
collected[, .N, by = .(provider, algorithm)]
