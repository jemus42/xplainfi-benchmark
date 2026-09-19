# Reduce this lane's registry into the result store (results/importance/<run_id>.rds).
# Analysis reads the store via latest_results("importance"), never the registry.
library(data.table)

source(here::here("importance", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

collected <- collect_registry(conf$reg_path, lane = "importance")
collected[, .N, by = .(provider, algorithm)]
