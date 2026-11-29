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
	reg_path = here::here("registries", "importance", run_id()),
	providers = providers,
	seed = 2025,
	# 20 to start; bumping later and re-sourcing setup-batchtools.R on the same
	# run_id only adds the new repls (instances are seeded by repl, jobs are deduped)
	repls = 20,
	# Samples to generate
	n_samples = 5000,
	# Affects correlation task
	correlation = c(0.2, 0.5, 0.7, 0.9),
	# PFI/CFI perturbation repeats. Per-repeat scores are kept in the store
	# ($scores(), n_iters x n_repeats x feature), so adequacy can be checked post hoc.
	n_repeats = 50,
	# SAGE permutations with convergence detection (across all implementations);
	# 100 is sufficient in practice.
	n_permutations = 100,
	min_permutations = 20,
	# Kernel SAGE coalition budget (an upper bound under early stopping). Each draw evaluates
	# one test row, so a draw costs 2 * sage_n_samples model rows against n_test * sage_n_samples
	# per permutation coalition; compare estimators via n_rows, not budgets.
	# 2048 is the xplainfi default.
	n_coalitions = c(100, 500, 2048),
	sage_early_stopping = TRUE,
	# Size of sampled data used for Monte Carlo integration in SAGE methods, 200 was usually sufficient
	# increases RAM usage a lot if set too high, and returns are diminishing somewhat quickly
	sage_n_samples = c(100),
	# Types of learners to use for each method, uses create_learner helper
	learner_types = c("linear", "rf", "mlp", "boosting"),
	# Conditional samplers for CFI and ConditionalSAGE
	# All four: ctree/knn need validation here in particular
	samplers = c("arf", "gaussian", "knn", "ctree")
)
