# Registry for the SAGE calibration lane. Every job decomposes one fixed game with the
# exact estimator and with repeated full-budget kernel and permutation runs.
library(batchtools)
library(mlr3)
library(data.table)

source(here::here("setup-common.R"))
source(here::here("calibration", "config.R"))

if (!fs::dir_exists(conf$reg_path)) {
	cli::cli_alert_info("Creating registry at {.file {fs::path_rel(conf$reg_path)}}")
	reg <- makeExperimentRegistry(
		file.dir = conf$reg_path,
		packages = c("mlr3learners", "xplainfi"),
		seed = conf$seed,
		source = c(
			list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE),
			here::here("calibration", "config.R")
		)
	)
} else {
	cli::cli_alert_warning("Loading existing registry at {.file {fs::path_rel(conf$reg_path)}}")
	reg <- loadRegistry(conf$reg_path, writeable = TRUE)
}

addProblem(name = "sage_stress", data = NULL, fun = prob_sage_stress, seed = conf$seed)
addProblem(name = "ewald", data = NULL, fun = prob_ewald, seed = conf$seed)
addProblem(name = "interactions", data = NULL, fun = prob_interactions, seed = conf$seed)

addAlgorithm(name = "SAGECalibration", fun = algo_SAGECalibration)

prob_designs <- list(
	sage_stress = CJ(
		n_samples = conf$n_samples,
		learner_type = conf$learner_types,
		correlation = conf$stress_correlation,
		interaction = conf$stress_interaction
	),
	ewald = CJ(n_samples = conf$n_samples, learner_type = conf$learner_types),
	interactions = CJ(n_samples = conf$n_samples, learner_type = conf$learner_types)
)

budgets <- list(
	kernel_max = conf$kernel_max,
	permutation_max = conf$permutation_max,
	n_runs = conf$n_runs
)
algo_designs <- list(
	SAGECalibration = rbind(
		CJ(sage_type = "marginal", sage_n_samples = conf$sage_n_samples),
		CJ(
			sage_type = "conditional",
			sampler = setdiff(conf$samplers, "arf"),
			sage_n_samples = conf$sage_n_samples
		),
		# forge dominates ARF jobs and scales with sage_n_samples: smallest K only.
		if ("arf" %in% conf$samplers) {
			CJ(sage_type = "conditional", sampler = "arf", sage_n_samples = min(conf$sage_n_samples))
		},
		fill = TRUE
	)[, names(budgets) := budgets][]
)

addExperiments(prob.designs = prob_designs, algo.designs = algo_designs, repls = conf$repls)
findExperiments(algo.name = "SAGECalibration") |> addJobTags(tags = "xplainfi")

prov <- write_provenance(conf$reg_path, providers = conf$providers)
cli::cli_alert_info(
	"Provenance: xplainfi {.val {prov$xplainfi_version}} @ {.val {substr(prov$xplainfi_sha, 1, 10)}}"
)

tab <- unwrap(getJobTable())
cli::cli_alert_info("Total jobs: {.strong {nrow(tab)}}")
print(tab[, .N, by = .(problem, sage_type, sampler)])
cli::cli_alert_success("Experiment registry created at: {.path {fs::path_rel(conf$reg_path)}}")
