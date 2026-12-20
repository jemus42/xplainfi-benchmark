# Prepare and submit the CFI lane.
#
# Designed to be run interactively: source down to `report_groups()`, eyeball
# the plan, then run `submit_groups()`. Sourcing the whole file submits.
#
# Cluster configuration comes from batchtools.conf.R -- do not override
# reg$cluster.functions here. QoS is derived from walltime by the Slurm template.
#
# Typical staged workflow (resource estimates come from *completed* jobs):
#   1. Pilot one replication to measure real runtime/memory:
#        ids <- todo(repls = 1)
#   2. When it finishes, run cfi/eta.R to write eta-cfi.rds.
#   3. Submit the rest, now with estimates (the default `ids` below).
library(batchtools)
source(here::here("cfi", "config.R"))
source(here::here("setup-common.R")) # pkg check + all R/ helpers via source_r()

reg <- loadRegistry(conf$reg_path, writeable = TRUE)
getStatus()

# Everything outstanding and not already in flight (picks up failed/expired too).
# todo() is defined in R/submit-helpers.R.
ids <- todo()
# Pilot first pass instead:  ids <- todo(repls = 1)

# Estimates from completed jobs (eta-cfi.rds from eta.R; mem-cfi.rds
# from the external slurm-memcheck utility, if materialised). Absent on the pilot
# pass -> chunk by job count / default memory.
est <- read_estimates("cfi")

# Double the memory of any expired (OOM/walltime-killed) job being resubmitted, so
# it does not just fail the same way. A group requests the max of its members, so a
# bumped job lifts its whole chunk (safe over-provisioning).
groups <- plan_submission(
	ids = ids,
	runtimes = est$runtimes,
	memory = escalate_memory(base = est$memory),
	# Jobs run for hours: without runtime estimates (pilot), one job per chunk.
	chunk_size = 1L,
	# R2 review: peak RSS up to 0.73 GB in finished jobs, 0.92 GB in an unfinished n = 3000, p = 30 one.
	mem_default = 3 * 1024
)
report_groups(groups)

# Inspect `groups` above, then submit (comment out to prepare-only):
submit_groups(groups)
