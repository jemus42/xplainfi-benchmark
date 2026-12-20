# Configuration for the CFI lane: conditional samplers for CFI and CPI against known truths.
# See cfi/DESIGN.md for the ADEMP design and algo_CFIStudy() in R/cfi.R.
#
# XPLAINFI_BENCH_CFI_STAGE selects the design: "smoke" (cheapest corner, 2 replications),
# "pilot" (screening), or "full" (factorial run after the pilot), see DESIGN.md. The stage
# labels the registry (<run_id>-<stage>) unless XPLAINFI_BENCH_RUN is set.

library(data.table)
source(here::here("R", "provenance.R"))

stage <- Sys.getenv("XPLAINFI_BENCH_CFI_STAGE", "pilot")
stopifnot(stage %in% c("smoke", "pilot", "full"))
# Stages are different designs: label the registry by stage unless a label is given.
if (!nzchar(Sys.getenv("XPLAINFI_BENCH_RUN"))) {
	Sys.setenv(XPLAINFI_BENCH_RUN = stage)
}

# DGP cells (DESIGN.md): D1 Gaussian linear with p in {10, 30}, D2 step outcome, D4 copula
# marginals with a linear outcome, each at both correlations.
full_cells <- rbind(
	CJ(
		correlation = c(0.5, 0.8),
		marginal = "gaussian",
		outcome = "linear",
		n_features = c(10L, 30L)
	),
	CJ(correlation = c(0.5, 0.8), marginal = "gaussian", outcome = "step", n_features = 10L),
	CJ(correlation = c(0.5, 0.8), marginal = c("beta", "lnorm"), outcome = "linear", n_features = 10L)
)

conf <- list(
	reg_path = registry_path("cfi"),
	providers = "xplainfi",
	seed = 2027,
	stage = stage,
	repls = switch(stage, smoke = 2, pilot = 100, full = 1000),
	# The pilot screens the ARF grid on the two cells where conditional and marginal
	# importance differ most.
	cells = switch(
		stage,
		smoke = data.table(
			correlation = 0.8,
			marginal = "gaussian",
			outcome = "linear",
			n_features = 10L
		),
		pilot = data.table(
			correlation = 0.8,
			marginal = c("gaussian", "beta"),
			outcome = "linear",
			n_features = 10L
		),
		full = full_cells
	),
	n_samples = switch(stage, smoke = 300, pilot = 1000, full = c(300, 1000, 3000)),
	learner_types = switch(stage, smoke = "linear", c("linear", "rf")),
	method_set = stage,
	n_repeats = "1,20",
	n_trees = 500,
	# Evaluation rows for the Monte Carlo truth
	n_eval = switch(stage, smoke = 5000, 50000)
)
