# Configuration for the CFI lane: conditional samplers for CFI and CPI against known truths.
# See cfi/DESIGN.md for the ADEMP design and algo_CFIStudy() in R/cfi.R.
#
# XPLAINFI_BENCH_CFI_STAGE selects the design: "smoke" (cheapest corner, 2 replications)
# or "pilot" (screening, see DESIGN.md). The stage labels the registry
# (<run_id>-<stage>) unless XPLAINFI_BENCH_RUN is set.

source(here::here("R", "provenance.R"))

stage <- Sys.getenv("XPLAINFI_BENCH_CFI_STAGE", "pilot")
stopifnot(stage %in% c("smoke", "pilot"))
# Stages are different designs: label the registry by stage unless a label is given.
if (!nzchar(Sys.getenv("XPLAINFI_BENCH_RUN"))) {
	Sys.setenv(XPLAINFI_BENCH_RUN = stage)
}

conf <- list(
	reg_path = registry_path("cfi"),
	providers = "xplainfi",
	seed = 2027,
	stage = stage,
	repls = switch(stage, smoke = 2, pilot = 100),
	# DGP cells: latent AR(1) correlation x marginal x outcome. The pilot screens the ARF
	# grid on the two cells where conditional and marginal importance differ most.
	cells = switch(
		stage,
		smoke = data.table::data.table(correlation = 0.8, marginal = "gaussian", outcome = "linear"),
		pilot = data.table::data.table(
			correlation = 0.8,
			marginal = c("gaussian", "beta"),
			outcome = "linear"
		)
	),
	n_samples = switch(stage, smoke = 300, pilot = 1000),
	n_features = 10L,
	learner_types = switch(stage, smoke = "linear", pilot = c("linear", "rf")),
	method_set = switch(stage, smoke = "smoke", pilot = "pilot"),
	n_repeats = "1,20",
	n_trees = 500,
	# Evaluation rows for the Monte Carlo truth
	n_eval = switch(stage, smoke = 5000, pilot = 50000)
)
