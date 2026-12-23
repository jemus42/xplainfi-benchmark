# Analysis of the SAGE inference lane (sage-inference/DESIGN.md). Per cell, method, feature,
# and truth: coverage of the "loss_shap" interval, SE calibration, bias, and the rejection
# rate of the one-sided test. A job holds several test sets for one model, so measures are
# computed per job first and their Monte Carlo SEs are taken over jobs.
library(data.table)

source(here::here("setup-common.R"))

sinf_cell_cols <- c(
	"study",
	"outcome",
	"learner_type",
	"correlation",
	"n_train",
	"sage_n_samples",
	"measure_id"
)
sinf_method_cols <- c("background", "sampler", "fit", "estimator_id")

# Results of one run (default: the most recently set up), never several stacked: runs of
# different stages share problem seeds.
sinf_results <- function(run = NULL) {
	dt <- load_results("sage-inference")
	if (is.null(run)) {
		run <- dt[order(-setup_time)][1L, run_id]
	}
	if (!run %in% dt$run_id) {
		cli::cli_abort("No results for run {.val {run}}, available: {.val {unique(dt$run_id)}}")
	}
	cli::cli_alert_info("Run {.val {run}}")
	dt[run_id == run]
}

# The truth an interval is meant to cover. A fixed set that is redrawn for every test set
# has no truth of its own and is judged against the per-observation value.
sinf_intended_truth <- function(long) {
	long[, fifelse(
		study == "marginal",
		fifelse(background == "fixed", "fixed", "observation"),
		fifelse(fit == "none", "oracle", sampler)
	)]
}

# One row per (job, test set, method, feature, truth) of the fixed-model studies.
sinf_long <- function(res) {
	res <- res[algorithm == "SAGEInference"]
	keys <- c("job.id", "repl", sinf_cell_cols)
	long <- rbindlist(
		lapply(seq_len(nrow(res)), function(i) {
			est <- merge(
				res$sinf_estimates[[i]],
				res$sinf_truth[[i]],
				by = "feature",
				allow.cartesian = TRUE
			)
			cbind(res[i, ..keys], est)
		}),
		fill = TRUE
	)
	for (col in setdiff(sinf_method_cols, names(long))) {
		long[, (col) := NA_character_]
	}
	long[, intended := truth_id == sinf_intended_truth(long)]
	long[]
}

sinf_interval_summary <- function(long) {
	by <- c(sinf_cell_cols, sinf_method_cols, "n_test", "feature", "truth_id", "intended")
	per_job <- long[
		estimator_id != "kernel",
		{
			half <- (conf_upper - conf_lower) / 2
			# Widened by the truth's own error, for cells where it is not negligible.
			half_adj <- half * sqrt(se^2 + truth_se^2) / se
			shift <- mean(est) - truth
			.(
				coverage = mean(abs(est - truth) <= half),
				coverage_be = mean(abs(est - truth - shift) <= half),
				coverage_adj = mean(abs(est - truth) <= half_adj),
				reject = mean(p_greater < 0.05),
				bias = shift[1L],
				var_est = stats::var(est),
				mean_se2 = mean(se^2),
				truth = truth[1L],
				truth_se = truth_se[1L],
				budget_used = mean(budget_used),
				time = mean(time)
			)
		},
		by = c(by, "job.id")
	]
	mcse <- function(x) stats::sd(x) / sqrt(length(x))
	per_job[,
		.(
			n_jobs = .N,
			coverage = mean(coverage),
			coverage_mcse = mcse(coverage),
			coverage_be = mean(coverage_be),
			coverage_adj = mean(coverage_adj),
			reject = mean(reject),
			reject_mcse = mcse(reject),
			# RMS, since mean(se) / sd understates a calibrated SE whose size varies.
			se_ratio = sqrt(mean(mean_se2) / mean(var_est)),
			bias_se = mean(bias) / sqrt(mean(mean_se2)),
			bias_se_mcse = mcse(bias) / sqrt(mean(mean_se2)),
			# Spread of the job-level bias: what a truth that varies between jobs adds.
			bias_sd_se = stats::sd(bias) / sqrt(mean(mean_se2)),
			truth = mean(truth),
			truth_positive = mean(truth > 0),
			truth_se_ratio = sqrt(mean(truth_se^2) / mean(mean_se2)),
			budget_used = mean(budget_used),
			time = mean(time)
		),
		by = by
	]
}

# Kernel against the exact estimator on the same test set, both with per-observation
# background sets: they share the target only in expectation, so the mean difference is tested.
sinf_kernel_summary <- function(long) {
	sub <- long[
		study == "marginal" &
			background == "observation" &
			truth_id == "observation" &
			estimator_id %in% c("kernel", "exact")
	]
	if (!"kernel" %in% sub$estimator_id) {
		return(data.table())
	}
	id <- c("job.id", sinf_cell_cols, "n_test", "set", "feature")
	wide <- dcast(
		sub,
		stats::as.formula(paste(paste(id, collapse = "+"), "~ estimator_id")),
		value.var = "est"
	)
	conv <- sub[estimator_id == "kernel", c(id, "conv_se", "converged", "budget_used"), with = FALSE]
	wide <- merge(wide, conv, by = id)
	per_job <- wide[,
		.(
			diff = mean(kernel - exact),
			sd_diff = stats::sd(kernel - exact),
			conv_se = sqrt(mean(conv_se^2)),
			spread = mean(exact),
			converged = mean(converged),
			budget_used = mean(budget_used)
		),
		by = c("job.id", sinf_cell_cols, "n_test", "feature")
	]
	per_job[,
		.(
			n_jobs = .N,
			diff = mean(diff),
			diff_t = mean(diff) / (stats::sd(diff) / sqrt(.N)),
			sd_diff = sqrt(mean(sd_diff^2)),
			conv_se = sqrt(mean(conv_se^2)),
			exact = mean(spread),
			converged = mean(converged),
			budget_used = mean(budget_used)
		),
		by = c(sinf_cell_cols, "n_test", "feature")
	]
}

# Bias of order 1 / n_samples: per-observation truths of the same model at the two
# n_samples levels (jobs of one replication share the model).
sinf_n_samples_summary <- function(res) {
	res <- res[algorithm == "SAGEInference" & study == "marginal" & is.na(measure_id)]
	cell <- setdiff(sinf_cell_cols, c("sage_n_samples", "measure_id", "study"))
	truths <- rbindlist(lapply(seq_len(nrow(res)), function(i) {
		keys <- c("repl", cell, "sage_n_samples")
		cbind(res[i, ..keys], res$sinf_truth[[i]][truth_id == "observation"])
	}))
	if (uniqueN(truths$sage_n_samples) < 2L) {
		return(data.table())
	}
	lo <- min(truths$sage_n_samples)
	hi <- max(truths$sage_n_samples)
	wide <- merge(
		truths[sage_n_samples == lo],
		truths[sage_n_samples == hi],
		by = c("repl", cell, "feature"),
		suffixes = c("_lo", "_hi")
	)
	wide[,
		.(
			n_jobs = .N,
			n_samples_lo = lo,
			n_samples_hi = hi,
			truth_lo = mean(truth_lo),
			truth_hi = mean(truth_hi),
			diff = mean(truth_lo - truth_hi),
			diff_mcse = stats::sd(truth_lo - truth_hi) / sqrt(.N),
			diff_se = sqrt(mean(truth_se_lo^2 + truth_se_hi^2))
		),
		by = c(cell, "feature")
	]
}

# Resampling study: one interval per job. `model` is the mean truth of the job's models,
# `learner` the mean of that over the jobs of a cell, i.e. the value for the learner.
sinf_resampling_summary <- function(res) {
	res <- res[algorithm == "SAGEInferenceCV"]
	if (nrow(res) == 0L) {
		return(data.table())
	}
	cell <- c("outcome", "learner_type", "correlation", "n_train", "sage_n_samples", "resampling_id")
	long <- rbindlist(lapply(seq_len(nrow(res)), function(i) {
		truth <- res$sinf_truth[[i]][,
			.(truth = mean(truth), truth_se = sqrt(sum(truth_se^2)) / .N),
			by = feature
		]
		keys <- c("job.id", cell)
		cbind(res[i, ..keys], merge(res$sinf_estimates[[i]], truth, by = "feature"))
	}))
	long[, truth_learner := mean(truth), by = c(cell, "estimator_id", "feature")]
	prop_mcse <- function(x) sqrt(mean(x) * (1 - mean(x)) / length(x))
	long[,
		{
			cov <- conf_lower <= truth & truth <= conf_upper
			cov_learner <- conf_lower <= truth_learner & truth_learner <= conf_upper
			rej <- p_greater < 0.05
			.(
				n_jobs = .N,
				coverage_model = mean(cov),
				coverage_model_mcse = prop_mcse(cov),
				coverage_learner = mean(cov_learner),
				coverage_learner_mcse = prop_mcse(cov_learner),
				reject = mean(rej),
				reject_mcse = prop_mcse(rej),
				se_ratio_model = sqrt(mean(se^2)) / stats::sd(est - truth),
				se_ratio_learner = sqrt(mean(se^2)) / stats::sd(est),
				bias_se = mean(est - truth) / sqrt(mean(se^2)),
				truth = mean(truth),
				truth_se_ratio = sqrt(mean(truth_se^2) / mean(se^2)),
				time = mean(time)
			)
		},
		by = c(cell, "estimator_id", "feature")
	]
}

sinf_summarise <- function(res) {
	long <- sinf_long(res)
	list(
		intervals = sinf_interval_summary(long),
		kernel = sinf_kernel_summary(long),
		n_samples = sinf_n_samples_summary(res),
		resampling = sinf_resampling_summary(res)
	)
}

write_sinf_summary <- function(summary, run_id) {
	dir <- here::here("results", "sage-inference", "summary", run_id)
	dir.create(dir, recursive = TRUE, showWarnings = FALSE)
	for (nm in names(summary)) {
		if (nrow(summary[[nm]]) > 0L) {
			fwrite(summary[[nm]], file.path(dir, paste0(nm, ".csv")))
		}
	}
	cli::cli_alert_success("Wrote {.file {dir}}")
}

if (sys.nframe() == 0L) {
	# Optional argument: the run_id to analyse.
	args <- commandArgs(trailingOnly = TRUE)
	res <- sinf_results(if (length(args) > 0L) args[1L] else NULL)
	summary <- sinf_summarise(res)
	write_sinf_summary(summary, unique(res$run_id))

	fmt <- function(x, se) sprintf("%.3f (%.3f)", x, se)
	range_fmt <- function(x) sprintf("%.3f-%.3f", min(x), max(x))

	cli::cli_h1("Coverage of the intended truth, range over features and cells")
	print(summary$intervals[
		intended == TRUE,
		.(
			coverage = range_fmt(coverage),
			coverage_be = range_fmt(coverage_be),
			se_ratio = range_fmt(se_ratio),
			worst_truth_se_ratio = round(max(truth_se_ratio), 2)
		),
		keyby = c("study", "outcome", "measure_id", sinf_method_cols, "n_test")
	])

	cli::cli_h1("Null feature x5, marginal study")
	print(summary$intervals[
		intended == TRUE & study == "marginal" & feature == "x5" & estimator_id == "exact",
		.(
			reject = fmt(mean(reject), sqrt(mean(reject_mcse^2))),
			truth_positive = round(mean(truth_positive), 2)
		),
		keyby = .(outcome, learner_type, background, n_test)
	])

	if (nrow(summary$resampling) > 0L) {
		cli::cli_h1("Resampling study")
		print(summary$resampling[,
			.(
				coverage_model = range_fmt(coverage_model),
				coverage_learner = range_fmt(coverage_learner)
			),
			keyby = .(learner_type, n_train, resampling_id, estimator_id)
		])
	}
}
