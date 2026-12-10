#! /usr/bin/env Rscript
# Estimate runtimes from completed jobs -> eta-cfi.rds; see importance/eta.R.
library(batchtools)
source(here::here("cfi", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

write_estimates(conf$reg_path, prefix = "cfi")
