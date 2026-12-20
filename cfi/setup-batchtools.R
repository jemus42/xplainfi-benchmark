# Registry for the CFI lane. Every job draws one data set, fits one model and runs every
# conditional sampler on it, so methods are compared on the same model and test set.
library(batchtools)
library(mlr3)
library(data.table)

source(here::here("setup-common.R"))
source(here::here("cfi", "config.R"))

# Fail here rather than in hundreds of jobs: the design needs ConditionalARFSampler's
# unbounded fallback (xplainfi branch arf-local-bounds) and the knockoff package.
if (!"psi_unbounded" %in% names(xplainfi::ConditionalARFSampler$public_fields)) {
	cli::cli_abort(c(
		"The installed xplainfi lacks the ConditionalARFSampler unbounded fallback.",
		i = "Lock an xplainfi ref that contains branch {.val arf-local-bounds}, then {.code rv sync}."
	))
}
# The registry's provenance reads the SHAs from rv.lock, so the library must match it exactly
# (arf speed and behaviour differ between commits, and run_id only carries xplainfi's SHA).
rv_plan <- tryCatch(system2("rv", "plan", stdout = TRUE, stderr = TRUE), error = function(e) {
	conditionMessage(e)
})
if (!any(grepl("Nothing to do", rv_plan, fixed = TRUE))) {
	cli::cli_abort(c(
		"The project library does not match {.file rv.lock}.",
		i = "Run {.code rv sync}, then check that {.code rv plan} reports nothing to do.",
		i = "{.code rv plan} said: {rv_plan}"
	))
}
if (!requireNamespace("knockoff", quietly = TRUE)) {
	cli::cli_abort("Package {.pkg knockoff} is missing; it is in rproject.toml, run {.code rv sync}.")
}

# R/cfi.R uses data.table unqualified, so workers attach it.
reg <- open_registry(
	conf$reg_path,
	lane = "cfi",
	seed = conf$seed,
	packages = c("mlr3learners", "xplainfi", "data.table")
)

# Offset so problem streams (seed + repl - 1) never coincide with job streams (seed + job.id).
addProblem(name = "cfi", data = NULL, fun = prob_cfi, seed = conf$seed + 100000L)
addAlgorithm(name = "CFIStudy", fun = algo_CFIStudy)

prob_designs <- list(
	cfi = conf$cells[,
		CJ(
			n_samples = conf$n_samples,
			n_features = n_features,
			learner_type = conf$learner_types,
			correlation = correlation,
			marginal = marginal,
			outcome = outcome
		),
		by = seq_len(nrow(conf$cells))
	][, seq_len := NULL][
		# A linear model cannot use the step effect, which is even in x_j: its CFI is exactly 0
		# for every feature, so these cells would hold no power or position information.
		!(learner_type == "linear" & outcome == "step")
	]
)
algo_designs <- list(
	CFIStudy = data.table(
		method_set = conf$method_set,
		n_repeats = conf$n_repeats,
		n_trees = conf$n_trees,
		n_eval = conf$n_eval
	)
)

addExperiments(prob.designs = prob_designs, algo.designs = algo_designs, repls = conf$repls)
findExperiments(algo.name = "CFIStudy") |> addJobTags(tags = "xplainfi")

prov <- write_provenance(conf$reg_path, providers = conf$providers)
cli::cli_alert_info(
	"Provenance: xplainfi {.val {prov$xplainfi_version}} @ {.val {substr(prov$xplainfi_sha, 1, 10)}}"
)

tab <- unwrap(getJobTable())
cli::cli_alert_info("Stage {.val {conf$stage}}: {.strong {nrow(tab)}} jobs")
print(tab[, .N, by = .(marginal, outcome, correlation, n_features, n_samples, learner_type)])
cli::cli_alert_success("Experiment registry created at: {.path {fs::path_rel(conf$reg_path)}}")
