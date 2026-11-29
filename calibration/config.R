# Configuration for the SAGE calibration lane: kernel (and permutation) SAGE against the
# exact estimator on fixed games. See algo_SAGECalibration() in R/algorithms.R.

source(here::here("R", "provenance.R"))

conf <- list(
	reg_path = here::here("registries", "calibration", run_id()),
	providers = "xplainfi",
	seed = 2026,
	# Independent games (data set, split, model) per design cell
	repls = 5,
	n_samples = 1500,
	learner_types = "rf",
	# sage_stress dials: AR(1) correlation and interaction strength (0 = additive game)
	stress_correlation = c(0, 0.5, 0.8),
	stress_interaction = c(0, 1, 2),
	samplers = c("gaussian", "arf"),
	sage_n_samples = c(20, 100),
	# Runs are not early-stopped; stopping rules are replayed from their histories.
	kernel_max = 32768,
	permutation_max = 64,
	n_runs = 10
)
