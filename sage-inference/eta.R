#! /usr/bin/env Rscript
# Estimate runtimes from completed jobs -> eta-sage-inference.rds; see importance/eta.R.
library(batchtools)
source(here::here("sage-inference", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

write_estimates(conf$reg_path, prefix = "sage-inference")
