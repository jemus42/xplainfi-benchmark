# Registry for the SAGE inference lane. A job of the fixed-model studies is one model with
# its truths and repeated test sets, a job of the resampling study is one data set.
library(batchtools)
library(mlr3)
library(data.table)

source(here::here("setup-common.R"))
source(here::here("sage-inference", "config.R"))

# Fail here rather than in every job.
if (!"background" %in% names(formals(xplainfi::MarginalSAGE$public_methods$initialize))) {
	cli::cli_abort(c(
		"The installed xplainfi lacks {.code ci_method = \"loss_shap\"} and the {.arg background} argument.",
		i = "Lock an xplainfi ref that contains branch {.val sage-obs-inference}, then {.code rv sync}."
	))
}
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

# R/cfi.R and R/sage-inference.R use data.table unqualified, so workers attach it.
reg <- open_registry(
	conf$reg_path,
	lane = "sage-inference",
	seed = conf$seed,
	packages = c("mlr3learners", "xplainfi", "data.table")
)

# Offset so problem streams (seed + repl - 1) never coincide with job streams (seed + job.id).
addProblem(name = "sinf", data = NULL, fun = prob_sinf, seed = conf$seed + 100000L)
addAlgorithm(name = "SAGEInference", fun = algo_SAGEInference)
addAlgorithm(name = "SAGEInferenceCV", fun = algo_SAGEInferenceCV)

shared <- list(
	n_sets = conf$n_sets,
	n_eval = conf$n_eval,
	n_eval_sampler = conf$n_eval_sampler,
	method_set = conf$method_set
)
fixed_model <- function(prob_design, algo_design) {
	addExperiments(
		prob.designs = list(sinf = prob_design),
		algo.designs = list(SAGEInference = algo_design[, names(shared) := shared][]),
		repls = conf$repls
	)
}

# Marginal study: all outcomes, default measure.
fixed_model(
	CJ(
		n_train = conf$n_train,
		correlation = conf$correlation,
		outcome = conf$outcomes,
		learner_type = conf$learner_types,
		n_trees = conf$n_trees
	),
	data.table(
		study = "marginal",
		sage_n_samples = conf$marginal$sage_n_samples,
		measure_id = NA_character_,
		n_test = conf$marginal$n_test
	)
)
# Classification error has discrete observation-wise values: binary outcome only.
if ("binary" %in% conf$outcomes) {
	fixed_model(
		CJ(
			n_train = conf$n_train,
			correlation = conf$correlation,
			outcome = "binary",
			learner_type = conf$learner_types,
			n_trees = conf$n_trees
		),
		data.table(
			study = "marginal",
			sage_n_samples = conf$marginal$sage_n_samples,
			measure_id = "classif.ce",
			n_test = conf$marginal$n_test
		)
	)
}
# Conditional study: regression at the high correlation.
fixed_model(
	CJ(
		n_train = conf$n_train,
		correlation = conf$conditional$correlation,
		outcome = "regr",
		learner_type = conf$learner_types,
		n_trees = conf$n_trees
	),
	data.table(
		study = "conditional",
		sage_n_samples = conf$conditional$sage_n_samples,
		measure_id = NA_character_,
		n_test = conf$conditional$n_test
	)
)
# Resampling study.
addExperiments(
	prob.designs = list(
		sinf = CJ(
			n_train = conf$cv$n,
			correlation = conf$cv$correlation,
			outcome = "regr",
			learner_type = conf$learner_types,
			n_trees = conf$n_trees
		)
	),
	algo.designs = list(
		SAGEInferenceCV = data.table(
			resampling_id = conf$cv$resampling_ids,
			sage_n_samples = conf$cv$sage_n_samples,
			n_eval = conf$cv$n_eval
		)
	),
	repls = conf$cv$repls
)
findExperiments() |> addJobTags(tags = "xplainfi")

prov <- write_provenance(conf$reg_path, providers = conf$providers)
cli::cli_alert_info(
	"Provenance: xplainfi {.val {prov$xplainfi_version}} @ {.val {substr(prov$xplainfi_sha, 1, 10)}}"
)

tab <- unwrap(getJobTable())
cli::cli_alert_info("Stage {.val {conf$stage}}: {.strong {nrow(tab)}} jobs")
print(tab[, .N, by = .(algorithm, study, resampling_id, outcome, learner_type, measure_id)])
cli::cli_alert_success("Experiment registry created at: {.path {fs::path_rel(conf$reg_path)}}")
