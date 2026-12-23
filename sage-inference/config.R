# Configuration for the SAGE inference lane: ci_method = "loss_shap" against known truths.
# See sage-inference/DESIGN.md for the ADEMP design and R/sage-inference.R for the algorithms.
#
# XPLAINFI_BENCH_SINF_STAGE selects the design: "smoke" (cheapest corner, 2 jobs), "pilot",
# or "full". The stage labels the registry (<run_id>-<stage>) unless XPLAINFI_BENCH_RUN is set.

library(data.table)
source(here::here("R", "provenance.R"))

stage <- Sys.getenv("XPLAINFI_BENCH_SINF_STAGE", "pilot")
stopifnot(stage %in% c("smoke", "pilot", "full"))
if (!nzchar(Sys.getenv("XPLAINFI_BENCH_RUN"))) {
	Sys.setenv(XPLAINFI_BENCH_RUN = stage)
}
smoke <- stage == "smoke"

conf <- list(
	reg_path = registry_path("sage-inference"),
	providers = "xplainfi",
	seed = 2028,
	stage = stage,
	method_set = stage,
	n_train = if (smoke) 300 else 1000,
	n_trees = if (smoke) 20 else 100,
	correlation = if (smoke) 0.8 else c(0, 0.8),
	learner_types = if (smoke) "linear" else c("linear", "rf"),
	outcomes = if (smoke) "regr" else c("regr", "binary", "multiclass"),
	# Jobs (games) per cell and test sets per job and test size
	repls = switch(stage, smoke = 2, pilot = 20, full = 40),
	n_sets = if (smoke) 2 else 25,
	n_eval = if (smoke) 2000 else 50000,
	# Sampler truths cost a conditional draw per row: fewer rows, smaller test sets.
	n_eval_sampler = if (smoke) 1000 else 20000,
	marginal = list(
		sage_n_samples = if (smoke) 10 else c(30, 100),
		n_test = if (smoke) "50,100" else "200,1000"
	),
	conditional = list(
		sage_n_samples = if (smoke) 10 else 30,
		n_test = if (smoke) "50,100" else "200,500",
		correlation = 0.8
	),
	# Resampling study: one interval per job, so many small jobs.
	cv = list(
		repls = switch(stage, smoke = 2, pilot = 200, full = 1000),
		n = if (smoke) 200 else c(300, 1000),
		resampling_ids = c("holdout", "cv5"),
		sage_n_samples = if (smoke) 10 else 30,
		n_eval = if (smoke) 2000 else 20000,
		correlation = 0.8
	)
)
