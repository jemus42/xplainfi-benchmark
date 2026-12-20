# Analysis of the CFI lane (cfi/DESIGN.md). Per DGP cell, method, and feature: CPI rejection
# rate, coverage of the CPI interval, bias and RMSE against the model-specific truth, and the
# position lambda between conditional (0) and marginal (1) importance, all with Monte Carlo SEs.
# Pooled measures are computed per replication first, so their MCSEs account for features of
# one replication sharing a model and test set.
library(data.table)

source(here::here("setup-common.R"))

cfi_cell_cols <- c("n_samples", "n_features", "correlation", "marginal", "outcome", "learner_type")
cfi_method_cols <- c(
	"method",
	"min_node_size",
	"finite_bounds",
	"num_trees",
	"arf_fit",
	"n_repeats"
)

# Per cell: true coefficients, and Var(Y) (noise sd 1) to put errors on a common scale.
cfi_cell_info <- function(cells, n_mc = 200000L) {
	cells[,
		{
			spec <- cfi_spec(
				p = n_features,
				correlation = correlation,
				marginal = marginal,
				outcome = outcome
			)
			set.seed(5521)
			var_y <- stats::var(spec$mean_fun(cfi_draw_x(spec, n_mc))) + 1
			data.table(feature = spec$features, beta = unname(spec$beta[spec$features]), var_y = var_y)
		},
		by = cfi_cell_cols
	]
}

# One row per (job, method setting, feature). `target` is the method's estimand: the
# model-specific CFI, or PFI for the marginal anchor. The closed form replaces the Monte Carlo
# truth where it exists.
cfi_long <- function(res) {
	keys <- c("job.id", "run_id", "repl", cfi_cell_cols)
	long <- rbindlist(lapply(seq_len(nrow(res)), function(i) {
		tr <- copy(res$cfi_truth[[i]])
		tr[, truth := if ("cfi_exact" %in% names(tr)) cfi_exact else cfi_mc]
		tr[, truth_pfi := if ("pfi_exact" %in% names(tr)) pfi_exact else pfi_mc]
		est <- merge(res$cfi_estimates[[i]], tr[, .(feature, truth, truth_pfi)], by = "feature")
		cbind(res[i, ..keys], est)
	}))
	# Runs before the self-match measure lack its column.
	for (col in setdiff(c(cfi_method_cols, "self_match"), names(long))) {
		long[, (col) := NA]
	}
	long <- merge(
		long,
		cfi_cell_info(unique(res[, ..cfi_cell_cols])),
		by = c(cfi_cell_cols, "feature")
	)
	long[, `:=`(
		null = beta == 0,
		target = fifelse(method == "pfi", truth_pfi, truth),
		reject = p_value < 0.05
	)]
	long[, err := importance - target]
	long[]
}

# Ratio of means with a delta-method MCSE: lambda = mean(a) / mean(d).
ratio_mcse <- function(a, d) {
	r <- mean(a) / mean(d)
	c(r, stats::sd(a - r * d) / (sqrt(length(a)) * abs(mean(d))))
}

cfi_feature_summary <- function(long) {
	by <- c(cfi_cell_cols, cfi_method_cols, "feature", "beta")
	long[,
		{
			n <- .N
			cov <- conf_lower <= target & target <= conf_upper
			bias <- mean(err)
			# Bias-eliminated coverage (Morris et al. 2019): does the interval cover the truth shifted by the bias?
			cov_be <- conf_lower <= target + bias & target + bias <= conf_upper
			lam <- if (beta[1] > 0 && correlation[1] > 0) {
				ratio_mcse(importance - truth, truth_pfi - truth)
			} else {
				c(NA_real_, NA_real_)
			}
			.(
				n_sim = n,
				reject = mean(reject),
				reject_mcse = sqrt(mean(reject) * (1 - mean(reject)) / n),
				coverage = mean(cov),
				coverage_mcse = sqrt(mean(cov) * (1 - mean(cov)) / n),
				coverage_be = mean(cov_be),
				bias = bias / var_y[1],
				bias_mcse = stats::sd(err) / sqrt(n) / var_y[1],
				rmse = sqrt(mean(err^2)) / var_y[1],
				se_ratio = mean(se) / stats::sd(err),
				lambda = lam[1],
				lambda_mcse = lam[2],
				truth = mean(target) / var_y[1],
				miss_share = mean(miss_share)
			)
		},
		by = by
	]
}

# Pooled over features: one value per replication first, then mean and MCSE over replications.
cfi_pooled_summary <- function(long) {
	by <- c(cfi_cell_cols, cfi_method_cols)
	rep <- long[,
		{
			nn <- !null
			lam_ok <- nn & correlation > 0
			.(
				type1 = if (any(null)) mean(reject[null]) else NA_real_,
				power = mean(reject[nn]),
				coverage = mean(conf_lower <= target & target <= conf_upper),
				mse = mean((err / var_y)^2),
				lam_a = sum(importance[lam_ok] - truth[lam_ok]),
				lam_d = sum(truth_pfi[lam_ok] - truth[lam_ok]),
				miss_share = miss_share[1],
				self_match = self_match[1],
				fit_time = fit_time[1],
				compute_time = compute_time[1]
			)
		},
		by = c(by, "job.id")
	]
	# Paired with the oracle of the same job, which carries the self-match of the true conditional.
	rep[, self_excess := self_match - self_match[method == "oracle"][1], by = job.id]
	rep[,
		{
			n <- .N
			m <- function(x) c(mean(x), stats::sd(x) / sqrt(n))
			t1 <- m(type1)
			pw <- m(power)
			cv <- m(coverage)
			rmse <- sqrt(mean(mse))
			lam <- if (all(lam_d == 0)) c(NA_real_, NA_real_) else ratio_mcse(lam_a, lam_d)
			.(
				n_sim = n,
				type1 = t1[1],
				type1_mcse = t1[2],
				power = pw[1],
				power_mcse = pw[2],
				coverage = cv[1],
				coverage_mcse = cv[2],
				rmse = rmse,
				rmse_mcse = stats::sd(mse) / sqrt(n) / (2 * rmse),
				lambda = lam[1],
				lambda_mcse = lam[2],
				miss_share = mean(miss_share),
				self_excess = mean(self_excess),
				self_excess_mcse = stats::sd(self_excess) / sqrt(n),
				fit_time = stats::median(fit_time),
				compute_time = stats::median(compute_time)
			)
		},
		by = by
	]
}

# Pilot screening (DESIGN.md step 4). Setting B dominates A if, in every cell and for every R,
# B is no worse than A by more than the practical threshold on any measure, and better by more
# than it on at least one. Type I error counts only above alpha, as excess over 0.05. Self-match
# is a loss of its own, so a sampler that copies the observed value cannot buy a small lambda
# with it.
cfi_screen <- function(
	pooled,
	tol = c(type1 = 0.02, power = 0.05, coverage = 0.02, lambda = 0.1, rmse = 0.1, self = 0.05)
) {
	arf <- pooled[method == "arf"]
	arf[, setting := sprintf("mns%s_%s_t%s_%s", min_node_size, finite_bounds, num_trees, arf_fit)]
	stratum <- c(cfi_cell_cols, "n_repeats")
	# Loss per measure, lower is better; RMSE relative to the stratum's best.
	arf[,
		`:=`(
			l_type1 = pmax(type1 - 0.05, 0),
			l_power = -power,
			l_coverage = abs(coverage - 0.95),
			l_lambda = abs(lambda),
			l_rmse = rmse / min(rmse),
			l_self = pmax(self_excess, 0)
		),
		by = stratum
	]
	loss <- paste0("l_", names(tol))
	settings <- unique(arf$setting)
	pairs <- CJ(a = settings, b = settings)[a != b]
	verdict <- pairs[,
		{
			x <- merge(arf[setting == a], arf[setting == b], by = stratum, suffixes = c("_a", "_b"))
			diff <- as.matrix(x[, paste0(loss, "_a"), with = FALSE]) -
				as.matrix(x[, paste0(loss, "_b"), with = FALSE])
			diff[is.na(diff)] <- 0
			tl <- matrix(tol, nrow(diff), length(tol), byrow = TRUE)
			.(dominated = all(diff >= -tl) && any(diff > tl))
		},
		by = .(a, b)
	]
	dominators <- verdict[
		dominated == TRUE,
		.(dominated_by = paste(b, collapse = ", ")),
		by = .(setting = a)
	]
	out <- arf[,
		.(
			valid_share = mean(type1 <= 0.05 + 2 * type1_mcse, na.rm = TRUE),
			type1_max = max(type1, na.rm = TRUE),
			power = mean(power),
			coverage = mean(coverage),
			lambda = mean(abs(lambda), na.rm = TRUE),
			rmse_rel = mean(l_rmse),
			self_excess = mean(self_excess),
			miss_share = if (all(is.na(miss_share))) NA_real_ else mean(miss_share, na.rm = TRUE)
		),
		by = .(setting, min_node_size, finite_bounds, num_trees, arf_fit)
	]
	out <- merge(out, dominators, by = "setting", all.x = TRUE)
	out[, keep := is.na(dominated_by)]
	setorder(out, -keep, -valid_share, lambda)
	out[]
}

cfi_summary_dir <- function(res) {
	here::here("results", "cfi", "summary", max(res$run_id))
}

write_cfi_summary <- function(summary, dir) {
	dir.create(dir, recursive = TRUE, showWarnings = FALSE)
	for (nm in names(summary)) {
		fwrite(summary[[nm]], file.path(dir, paste0(nm, ".csv")))
	}
	cli::cli_alert_success("Wrote {.file {dir}}")
}

if (sys.nframe() == 0L) {
	res <- latest_results("cfi")
	long <- cfi_long(res)
	feature <- cfi_feature_summary(long)
	pooled <- cfi_pooled_summary(long)
	screen <- cfi_screen(pooled)
	write_cfi_summary(list(feature = feature, pooled = pooled, screen = screen), cfi_summary_dir(res))

	fmt <- function(x, se) sprintf("%.3f (%.3f)", x, se)

	cli::cli_h1("References, pooled over features")
	print(pooled[
		method != "arf",
		.(
			marginal,
			learner_type,
			method,
			R = n_repeats,
			type1 = fmt(type1, type1_mcse),
			power = fmt(power, power_mcse),
			coverage = fmt(coverage, coverage_mcse),
			lambda = fmt(lambda, lambda_mcse),
			rmse = signif(rmse, 3)
		)
	])

	cli::cli_h1("ARF screening (all cells and R)")
	print(screen)

	cli::cli_h1("Null feature, SE calibration of CPI")
	print(feature[
		beta == 0,
		.(se_ratio = round(mean(se_ratio), 2), coverage = round(mean(coverage), 3)),
		by = .(learner_type, method, n_repeats)
	])
}
