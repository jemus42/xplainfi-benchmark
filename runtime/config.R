# Configuration file for batchtools experiment
# Experiment settings

# run_id() (R/provenance.R) keys the registry by installed xplainfi version +
# git SHA; sourced here directly since workers and scripts load config.R first.
source(here::here("R", "provenance.R"))

# Which implementations to include: "xplainfi", "reference", or "all".
# Comma-separated. Use "xplainfi" to re-run only the package under test after a
# version bump without re-running the (frozen) reference implementations.
providers <- trimws(strsplit(
	Sys.getenv("XPLAINFI_BENCH_PROVIDERS", unset = "all"),
	","
)[[1]])

conf <- list(
	# General batchtools settings
	reg_path = here::here("registries", "runtime", run_id()),
	providers = providers,
	seed = 2025,
	repls = 20, # see importance/config.R: cheap to raise later on the same run_id
	# Samples to generate
	n_samples = c(100, 250, 1000, 5000, 10000),
	# Only one task with variable number of features
	n_features = c(5, 10, 25, 50),
	# Affects PFI, CFI, and LOCO iterations
	n_repeats = c(1, 50),
	# For SAGE permutations
	n_permutations = c(10, 20, 50, 100),
	# Kernel SAGE coalition budget. Draws evaluate one test row each, so cost scales with
	# n_coalitions * sage_n_samples but not with n_samples; see n_rows in the results.
	n_coalitions = c(50, 250, 1000),
	sage_early_stopping = FALSE,
	# Size of sampled data used for Monte Carlo integration in SAGE methods
	sage_n_samples = c(10, 20, 100, 200),
	# Types of learners to use for each method, uses create_learner helper
	learner_types = c("linear"),
	# Conditional samplers for CFI and ConditionalSAGE
	samplers = c(
		"arf",
		"gaussian",
		"knn",
		"ctree"
	)
)
