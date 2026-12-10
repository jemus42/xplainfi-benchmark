# Reduce this lane's registry into the result store (results/cfi/<run_id>.rds).
# Analysis reads the store via latest_results("cfi"), never the registry.
library(data.table)

source(here::here("cfi", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

collected <- collect_registry(conf$reg_path, lane = "cfi")
collected[, .N, by = .(provider, algorithm)]
