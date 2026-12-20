# CFI lane (cfi/DESIGN.md): conditional samplers for CFI and CPI against known truths.
#
# Every DGP draws a latent Gaussian AR(1) vector Z and maps each coordinate through a
# marginal transform, so the true conditional P(X_j | X_-j) is a transformed Gaussian
# conditional and an oracle sampler can draw from it exactly.

# Marginal transforms, standardized to mean 0 and variance 1 so that `beta` means the
# same across marginals. Each maps latent z to x and back.
cfi_marginal <- function(name = c("gaussian", "beta", "lnorm")) {
	name <- match.arg(name)
	switch(
		name,
		gaussian = list(name = name, from_z = identity, to_z = identity),
		# Beta(2, 5): bounded on [0, 1] and right-skewed. Tails go through the upper or
		# lower quantile function as appropriate, so the round trip stays finite.
		beta = {
			m <- 2 / 7
			s <- sqrt(10 / 392)
			list(
				name = name,
				from_z = function(z) {
					u <- ifelse(
						z > 0,
						stats::qbeta(stats::pnorm(z, lower.tail = FALSE), 2, 5, lower.tail = FALSE),
						stats::qbeta(stats::pnorm(z), 2, 5)
					)
					(u - m) / s
				},
				to_z = function(x) {
					v <- x * s + m
					upper <- v > stats::qbeta(0.5, 2, 5)
					ifelse(
						upper,
						stats::qnorm(stats::pbeta(v, 2, 5, lower.tail = FALSE), lower.tail = FALSE),
						stats::qnorm(stats::pbeta(v, 2, 5))
					)
				}
			)
		},
		# Log-normal: unbounded right tail, bounded below.
		lnorm = {
			m <- exp(0.5)
			s <- sqrt((exp(1) - 1) * exp(1))
			list(
				name = name,
				from_z = function(z) (exp(z) - m) / s,
				to_z = function(x) log(x * s + m)
			)
		}
	)
}

# DGP specification: latent correlation, marginal, coefficients and mean function.
# `outcome = "step"` is the cARFi nonlinear setting, applied to the standardized x.
cfi_spec <- function(p = 10L, correlation = 0.5, marginal = "gaussian", outcome = "linear") {
	beta <- rep_len(seq(0, 0.9, by = 0.1), p)
	features <- paste0("x", seq_len(p))
	names(beta) <- features
	mean_fun <- switch(
		outcome,
		linear = function(x) as.numeric(x %*% beta),
		step = function(x) as.numeric(ifelse(abs(x) < stats::qnorm(0.75), 1, -1) %*% beta)
	)
	list(
		p = p,
		features = features,
		correlation = correlation,
		sigma = stats::toeplitz(correlation^(0:(p - 1L))),
		marginal = cfi_marginal(marginal),
		outcome = outcome,
		beta = beta,
		mean_fun = mean_fun,
		noise_sd = 1
	)
}

cfi_draw_x <- function(spec, n) {
	z <- mvtnorm::rmvnorm(n, sigma = spec$sigma)
	x <- spec$marginal$from_z(z)
	x <- matrix(x, nrow = n, dimnames = list(NULL, spec$features))
	x
}

cfi_task <- function(spec, n) {
	x <- cfi_draw_x(spec, n)
	y <- spec$mean_fun(x) + stats::rnorm(n, sd = spec$noise_sd)
	mlr3::as_task_regr(data.table::data.table(y = y, x), target = "y", id = "cfi")
}

# Draws from the true conditional of `feature` given `conditioning_set`, on the latent
# scale: rows of `x` are evidence, the result has `k` draws per row in draw-major order
# (all rows for draw 1, then draw 2, ...), as xplainfi samplers return them.
cfi_oracle_draw <- function(spec, x, feature, conditioning_set, k = 1L) {
	n <- nrow(x)
	f <- match(feature, spec$features)
	s <- match(conditioning_set, spec$features)
	sig <- spec$sigma
	if (length(s) == 0L) {
		z <- mvtnorm::rmvnorm(n * k, sigma = sig[f, f, drop = FALSE])
	} else {
		zs <- spec$marginal$to_z(as.matrix(x[, conditioning_set, drop = FALSE]))
		w <- solve(sig[s, s, drop = FALSE], sig[s, f, drop = FALSE])
		mu <- zs %*% w
		cov <- sig[f, f, drop = FALSE] - sig[f, s, drop = FALSE] %*% w
		z <- mu[rep.int(seq_len(n), times = k), , drop = FALSE] +
			mvtnorm::rmvnorm(n * k, sigma = cov)
	}
	out <- spec$marginal$from_z(z)
	matrix(out, ncol = length(f), dimnames = list(NULL, feature))
}

# Oracle conditional sampler: an xplainfi ConditionalSampler that draws from the DGP's
# true conditional. It bounds what any sampler can achieve and uses xplainfi's sampler
# extension point as a third-party sampler would.
OracleSampler <- R6::R6Class(
	"OracleSampler",
	inherit = xplainfi::ConditionalSampler,
	public = list(
		feature_types = c("numeric", "integer"),
		spec = NULL,
		initialize = function(task, spec, conditioning_set = NULL) {
			super$initialize(task, conditioning_set = conditioning_set)
			self$spec <- spec
			self$label <- "Oracle conditional sampler"
		}
	),
	private = list(
		.sample_conditional = function(data, feature, conditioning_set, samples_per_row = 1L, ...) {
			x <- as.matrix(data[, self$spec$features, with = FALSE])
			draws <- cfi_oracle_draw(self$spec, x, feature, conditioning_set, k = samples_per_row)
			out <- data[rep.int(seq_len(.N), times = samples_per_row)]
			out[, (feature) := data.table::as.data.table(draws)]
			out[, .SD, .SDcols = c(self$task$target_names, self$task$feature_names)]
		}
	)
)

# Model-specific truths by Monte Carlo on an independent evaluation sample. The outcome
# noise is independent of the perturbation and cancels in the loss difference, so the
# true mean function stands in for y, which removes its variance from the estimate.
cfi_truth_mc <- function(learner, spec, n_eval = 50000L) {
	x <- cfi_draw_x(spec, n_eval)
	m <- spec$mean_fun(x)
	pred <- function(xx) learner$predict_newdata(data.table::as.data.table(xx))$response
	base <- (m - pred(x))^2
	rbindlist(lapply(spec$features, function(j) {
		others <- setdiff(spec$features, j)
		xc <- x
		xc[, j] <- cfi_oracle_draw(spec, x, j, others)
		xm <- x
		xm[, j] <- cfi_oracle_draw(spec, x, j, character(0))
		dc <- (m - pred(xc))^2 - base
		dm <- (m - pred(xm))^2 - base
		data.table(
			feature = j,
			cfi_mc = mean(dc),
			cfi_mc_se = stats::sd(dc) / sqrt(n_eval),
			pfi_mc = mean(dm),
			pfi_mc_se = stats::sd(dm) / sqrt(n_eval)
		)
	}))
}

# Closed form for a linear model f(x) = a + x'b on a linear outcome y = x'beta + eps,
# for any distribution of x:
#   CFI_j = 2 b_j beta_j E[Var(X_j | X_-j)]
#   PFI_j = 2 b_j^2 Var(X_j) + 2 b_j (Cov(X) (beta - b))_j
# (the cross term vanishes for CFI because X_j - E[X_j | X_-j] is uncorrelated with every
# function of X_-j). The moments are exact for Gaussian x and Monte Carlo otherwise.
cfi_moments <- function(spec, n_mc = 200000L) {
	if (spec$marginal$name == "gaussian") {
		return(list(cov = spec$sigma, cond_var = 1 / diag(solve(spec$sigma))))
	}
	x <- cfi_draw_x(spec, n_mc)
	cond_var <- vapply(
		spec$features,
		function(j) {
			others <- setdiff(spec$features, j)
			d <- cfi_oracle_draw(spec, x, j, others) - cfi_oracle_draw(spec, x, j, others)
			mean(d^2) / 2
		},
		numeric(1)
	)
	list(cov = stats::cov(x), cond_var = cond_var)
}

cfi_truth_lm <- function(b, spec, moments) {
	beta <- spec$beta[spec$features]
	b <- b[spec$features]
	data.table(
		feature = spec$features,
		cfi_exact = 2 * b * beta * moments$cond_var,
		pfi_exact = 2 * b^2 * diag(moments$cov) + 2 * b * as.numeric(moments$cov %*% (beta - b))
	)
}

# Problem: one draw of a CFI-lane DGP, with its specification attached for the oracle.
prob_cfi <- function(
	data = NULL,
	job = NULL,
	n_samples = 1000,
	n_features = 10L,
	correlation = 0.5,
	marginal = "gaussian",
	outcome = "linear",
	learner_type = "linear",
	resampling_type = "holdout",
	...
) {
	spec <- cfi_spec(
		p = n_features,
		correlation = correlation,
		marginal = marginal,
		outcome = outcome
	)
	task <- cfi_task(spec, n_samples)
	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		problem_name = "cfi",
		spec = spec
	)
}

# Methods run on every instance. `set = "smoke"` is the cheapest corner of the grid,
# `"oracle"` the known-answer check of the pipeline itself, `"full"` the grid after the pilot
# (min_node_size 50 and 100 were dominated in every pilot cell).
cfi_methods <- function(set = c("pilot", "full", "smoke", "oracle")) {
	set <- match.arg(set)
	if (set == "oracle") {
		return(data.table(method = "oracle", sampler_id = 1L))
	}
	arf <- switch(
		set,
		pilot = CJ(
			min_node_size = c(2L, 5L, 10L, 20L, 50L, 100L),
			finite_bounds = c("no", "local"),
			num_trees = c(10L, 50L),
			arf_fit = c("all", "train")
		),
		full = CJ(
			min_node_size = c(2L, 5L, 10L, 20L),
			finite_bounds = c("no", "local"),
			num_trees = c(10L, 50L),
			arf_fit = c("all", "train")
		),
		smoke = CJ(
			min_node_size = 20L,
			finite_bounds = c("no", "local"),
			num_trees = 10L,
			arf_fit = c("all", "train")
		)
	)
	arf[, method := "arf"]
	others <- data.table(method = c("oracle", "gaussian", "knockoff", "ctree", "knn", "pfi"))
	if (set == "smoke") {
		others <- others[method %in% c("oracle", "gaussian", "pfi")]
	}
	rbind(others, arf, fill = TRUE)[, sampler_id := .I][]
}

cfi_make_sampler <- function(m, task, train_ids, spec, n_repeats) {
	switch(
		m$method,
		oracle = OracleSampler$new(task, spec),
		gaussian = ConditionalGaussianSampler$new(task),
		knockoff = KnockoffGaussianSampler$new(task, iters = n_repeats),
		ctree = ConditionalCtreeSampler$new(task),
		knn = ConditionalKNNSampler$new(task, k = 5),
		pfi = NULL,
		arf = {
			fit_task <- if (m$arf_fit == "train") task$clone()$filter(train_ids) else task
			s <- ConditionalARFSampler$new(
				fit_task,
				num_trees = m$num_trees,
				min_node_size = m$min_node_size,
				finite_bounds = m$finite_bounds,
				# Explicit, so the lane does not depend on the installed default.
				epsilon = 1e-3,
				verbose = FALSE
			)
			# Fit on the training rows, sample the test rows: CFI looks rows up in the
			# sampler's task, so it must hold all of them.
			s$task <- task
			s
		}
	)
}

# Share of test rows that no bounded ARF leaf contains, i.e. rows that would otherwise get
# a random-leaf (marginal) draw. Averaged over features with all others as evidence.
cfi_arf_miss_share <- function(sampler, task, test_ids) {
	x <- task$data(rows = test_ids, cols = task$feature_names)
	mean(vapply(
		task$feature_names,
		function(j) {
			s <- arf::forge(
				sampler$psi,
				n_synth = 1L,
				evidence = x[, setdiff(names(x), j), with = FALSE],
				evidence_row_mode = "separate",
				nomatch = "na",
				verbose = FALSE,
				parallel = FALSE
			)
			mean(is.na(s[[j]]))
		},
		numeric(1)
	))
}

# Partial correlation of a draw with the observed value given the other features, per feature.
# A sampler that copies the row's own value (its own leaf or neighbour) scores above the oracle,
# which is 0 for Gaussian X and positive when E[X_j | X_-j] is nonlinear. Per feature because
# knockoffs mix near-copies with negatively correlated draws.
cfi_self_match <- function(m, sampler, task, test_ids) {
	x <- as.matrix(task$data(rows = test_ids, cols = task$feature_names))
	vapply(
		colnames(x),
		function(j) {
			others <- setdiff(colnames(x), j)
			draw <- if (m$method == "knockoff") {
				sampler$sample(j, row_ids = test_ids)[[j]]
			} else {
				sampler$sample(j, row_ids = test_ids, conditioning_set = others)[[j]]
			}
			z <- cbind(1, x[, others])
			stats::cor(stats::lm.fit(z, x[, j])$residuals, stats::lm.fit(z, draw)$residuals)
		},
		numeric(1)
	)
}

# Sampler diagnostics, timed on their own: self-match per feature and, for ARF with finite
# bounds, the share of evidence rows outside every bounded leaf.
cfi_diagnose <- function(m, sampler, task, test_ids) {
	self_match <- NULL
	miss <- NA_real_
	t <- system.time({
		if (m$method != "pfi") {
			self_match <- cfi_self_match(m, sampler, task, test_ids)
		}
		if (m$method == "arf" && m$finite_bounds != "no") {
			miss <- cfi_arf_miss_share(sampler, task, test_ids)
		}
	})[["elapsed"]]
	list(self_match = self_match, miss_share = miss, time = t)
}

# PFI runs only as the marginal anchor, so xplainfi's note that CPI is invalid for it is
# expected and muted.
cfi_cpi_table <- function(method_obj) {
	quiet <- if (inherits(method_obj, "PFI")) {
		function(x) suppressWarnings(suppressMessages(x))
	} else {
		identity
	}
	one <- quiet(method_obj$importance(ci_method = "cpi", alternative = "greater"))
	two <- quiet(method_obj$importance(
		ci_method = "cpi",
		alternative = "two.sided",
		conf_level = 0.95
	))
	merge(
		one[, .(feature, importance, se, p_value = p.value)],
		two[, .(feature, conf_lower, conf_upper)],
		by = "feature"
	)
}

# One instance, all methods: the model is fitted once, so every method perturbs the same
# fitted model and test set (paired comparison). Each sampler is fitted once and reused
# for every n_repeats value.
algo_CFIStudy <- function(
	data = NULL,
	job = NULL,
	instance,
	method_set = "pilot",
	n_repeats = "1,20",
	n_trees = 500,
	n_eval = 50000
) {
	task <- instance$task
	spec <- instance$spec
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)
	repeats <- as.integer(strsplit(n_repeats, ",", fixed = TRUE)[[1]])

	learner <- create_learner(
		learner_type = instance$learner_type,
		n_trees = n_trees,
		task_type = instance$task_type,
		task = task
	)
	learner$train(task, row_ids = train_ids)

	t_truth <- system.time({
		truth <- cfi_truth_mc(learner, spec, n_eval = n_eval)
		if (instance$learner_type == "linear") {
			b <- stats::coef(learner$model)
			# Stored so the closed form can be recomputed later with more precise moments.
			truth[, coef := unname(b[feature])]
			if (spec$outcome == "linear") {
				truth <- merge(truth, cfi_truth_lm(b, spec, cfi_moments(spec)), by = "feature")
			}
		}
	})[["elapsed"]]

	methods <- cfi_methods(method_set)
	estimates <- rbindlist(lapply(seq_len(nrow(methods)), function(i) {
		m <- methods[i]
		# Knockoffs fix their draws at construction, so each n_repeats needs its own;
		# every other sampler is fitted once and shared across n_repeats.
		shared <- NULL
		t_shared <- 0
		if (m$method != "knockoff") {
			t_shared <- system.time({
				shared <- cfi_make_sampler(m, task, train_ids, spec, NA_integer_)
			})[["elapsed"]]
		}
		attach_diagnostics <- function(res, d) {
			res[, `:=`(
				self_match = if (is.null(d$self_match)) NA_real_ else unname(d$self_match[feature]),
				miss_share = d$miss_share,
				diag_time = d$time
			)]
		}
		res <- rbindlist(lapply(repeats, function(r) {
			t_fit <- t_shared
			sampler <- shared
			if (m$method == "knockoff") {
				t_fit <- system.time({
					sampler <- cfi_make_sampler(m, task, train_ids, spec, r)
				})[["elapsed"]]
			}
			args <- list(
				task = task,
				learner = learner,
				measure = instance$measure,
				resampling = instance$resampling,
				n_repeats = r
			)
			obj <- if (m$method == "pfi") {
				do.call(PFI$new, args)
			} else {
				do.call(CFI$new, c(args, list(sampler = sampler)))
			}
			t_compute <- system.time(obj$compute())[["elapsed"]]
			out <- cbind(m, n_repeats = r, cfi_cpi_table(obj), fit_time = t_fit, compute_time = t_compute)
			if (m$method == "knockoff") {
				attach_diagnostics(out, cfi_diagnose(m, sampler, task, test_ids))
			}
			out
		}))
		# After the CFI computations, so lazily fitted parts (ctree's tree cache) are paid for
		# inside compute_time, as in the pilot.
		if (m$method != "knockoff") {
			attach_diagnostics(res, cfi_diagnose(m, shared, task, test_ids))
		}
		res
	}))

	data.table::data.table(
		cfi_estimates = list(estimates),
		cfi_truth = list(truth),
		truth_time = t_truth,
		learner_performance = learner$predict(task, row_ids = test_ids)$score(instance$measure_eval),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}
