# Analysis of the SAGE calibration lane. Every job is one fixed game with an exact
# referee and `n_runs` full-budget histories per estimator, so stopping rules are
# replayed offline: a rule stops at the first checkpoint whose convergence ratio
# max(se) / spread(importance) falls below its threshold.
library(data.table)

source(here::here("setup-common.R"))

# Job keys that identify one game (problem cell x replication) and one estimator setup.
calib_keys <- function(dt) {
	intersect(
		c(
			"problem",
			"correlation",
			"interaction",
			"repl",
			"sage_type",
			"sampler",
			"sage_n_samples",
			"kernel_max"
		),
		names(dt)
	)
}

# One row per (estimator, run, checkpoint, feature) of job i, joined to the exact referee.
# err is the estimate minus the referee, in units of the referee's importance spread.
calib_long <- function(res, i) {
	ex <- res$exact[[i]]
	unpack <- function(col, estimator) {
		h <- merge(res[[col]][[i]], ex[, .(feature, truth = importance, referee_se)], by = "feature")
		h[, `:=`(
			estimator = estimator,
			spread = diff(range(ex$importance)),
			nonadditivity = res$nonadditivity[i]
		)]
	}
	long <- rbind(unpack("kernel_history", "kernel"), unpack("permutation_history", "permutation"))
	long[, err := (importance - truth) / spread]
	long[]
}

# Histories run to ~1e5 rows per job, so reduce job by job instead of stacking them.
# Returns checkpoint summaries (calib_checkpoints) and SE calibration (calib_se) for all jobs.
calib_reduce <- function(res) {
	keys <- calib_keys(res)
	parts <- lapply(seq_len(nrow(res)), function(i) {
		long <- calib_long(res, i)
		list(
			cp = cbind(res[i, ..keys], calib_checkpoints(long)),
			se = cbind(res[i, ..keys], calib_se(long))
		)
	})
	list(
		cp = rbindlist(lapply(parts, `[[`, "cp")),
		se = rbindlist(lapply(parts, `[[`, "se"))
	)
}

# One row per (estimator, run, checkpoint): convergence ratio and error summaries.
calib_checkpoints <- function(long) {
	long[,
		.(
			n_rows = n_rows[1],
			time = time[1],
			nonadditivity = nonadditivity[1],
			ratio = sage_ratio(importance, se),
			rmse_rel = sqrt(mean(err^2)),
			max_err_rel = max(abs(err))
		),
		by = .(estimator, run, budget)
	]
}

# Same as xplainfi:::sage_convergence_ratio, kept here so the replay does not depend on
# package internals.
sage_ratio <- function(importance, se) {
	if (anyNA(se)) {
		return(NA_real_)
	}
	max(se) / diff(range(importance))
}

# Replay "stop at the first checkpoint with ratio < threshold" for each threshold.
# Rows that never reach the threshold within the budget have stop_budget = NA and report
# the state at the full budget. `min_budget` mirrors xplainfi's min_permutations: an SE
# from very few permutations has too few degrees of freedom to certify anything.
calib_replay <- function(
	cp,
	thresholds = c(0.05, 0.025, 0.01),
	min_budget = c(permutation = 10, kernel = 0)
) {
	by <- c(calib_keys(cp), "estimator", "run")
	rbindlist(lapply(thresholds, function(thr) {
		cp[
			order(budget),
			{
				hit <- which(!is.na(ratio) & ratio < thr & budget >= min_budget[[estimator]])
				i <- if (length(hit)) hit[1] else .N
				.(
					threshold = thr,
					converged = length(hit) > 0,
					stop_budget = if (length(hit)) budget[i] else NA_real_,
					stop_rows = n_rows[i],
					ratio = ratio[i],
					rmse_rel = rmse_rel[i],
					max_err_rel = max_err_rel[i],
					nonadditivity = nonadditivity[i]
				)
			},
			by = by
		]
	}))
}

# SE calibration per checkpoint of one job: across its n_runs runs of one game, the mean reported
# SE against the empirical SD of the estimates (1 = calibrated), and coverage of 95% Wald
# intervals for the referee (widened by the referee's own error for conditional games).
calib_se <- function(long) {
	by <- c("estimator", "budget", "feature")
	per_feature <- long[,
		.(
			sd_emp = sd(importance),
			se_mean = mean(se),
			coverage = mean(abs(importance - truth) <= 1.96 * sqrt(se^2 + referee_se^2))
		),
		by = by
	]
	per_feature[,
		.(
			se_ratio = mean(se_mean / sd_emp, na.rm = TRUE),
			se_ratio_min = suppressWarnings(min(se_mean / sd_emp, na.rm = TRUE)),
			coverage = mean(coverage, na.rm = TRUE)
		),
		by = setdiff(by, "feature")
	]
}

# Error of each estimator at matched cost (model rows), on a log grid of row budgets.
calib_matched_rows <- function(cp, n_grid = 12) {
	grid <- exp(seq(log(min(cp$n_rows)), log(max(cp$n_rows)), length.out = n_grid))
	by <- c(calib_keys(cp), "estimator", "run")
	cp[order(n_rows), .(n_rows = grid, rmse_rel = approx(n_rows, rmse_rel, xout = grid)$y), by = by][
		!is.na(rmse_rel)
	]
}

# Marginal games only: how far the exact SAGE values move under a second reference
# subsample, in units of the importance spread. No reported SE includes this error.
calib_reference <- function(res) {
	keys <- calib_keys(res)
	res[
		sage_type == "marginal",
		{
			a <- exact[[1]]
			b <- exact_alt_reference[[1]][match(a$feature, feature)]
			.(
				reference_rmse_rel = sqrt(mean((a$importance - b$importance)^2)) / diff(range(a$importance))
			)
		},
		by = keys
	]
}

if (sys.nframe() == 0L) {
	# Runs with different budgets are different designs; analyse the newest one.
	res <- latest_results("calibration")
	res <- res[run_id == max(res[setup_time == max(setup_time), run_id])]
	cli::cli_alert_info("Run {.val {res$run_id[1]}}: {nrow(res)} jobs")
	reduced <- calib_reduce(res)
	cp <- reduced$cp
	se <- reduced$se
	replay <- calib_replay(cp)

	cli::cli_h1("Early stopping replay (kernel)")
	print(replay[
		estimator == "kernel",
		.(
			converged = mean(converged),
			budget_median = median(stop_budget, na.rm = TRUE),
			budget_q90 = quantile(stop_budget, 0.9, na.rm = TRUE),
			rmse_rel = median(rmse_rel),
			max_err_q90 = quantile(max_err_rel, 0.9)
		),
		by = .(problem, sage_type, sampler, sage_n_samples, threshold)
	])

	cli::cli_h1("SE calibration (kernel, final budget)")
	print(se[estimator == "kernel", .SD[budget == max(budget)], by = eval(calib_keys(se))][,
		.(se_ratio = mean(se_ratio), coverage = mean(coverage)),
		by = .(problem, sage_type, sampler, sage_n_samples)
	])

	cli::cli_h1("Reference-sample error (marginal, exact)")
	print(calib_reference(res)[,
		.(reference_rmse_rel = median(reference_rmse_rel)),
		by = .(problem, sage_n_samples)
	])
}
