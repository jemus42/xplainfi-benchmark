# Problem: Friedman1 regression task (fixed 10 features)
prob_friedman1 <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	task <- tgen("friedman1")$generate(n = n_samples)

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		problem_name = "friedman1",
		conditioning_set = NULL,
		...
	)
}

# Problem: SAGE stress test with tunable non-additivity and correlation.
# Toeplitz-correlated X (cor(x_i, x_j) = correlation^|i - j|), an additive part, and an
# interaction block: a pairwise product of strong main effects (x1 x2), one of weaker ones
# (x3 x5), and a three-way product whose x8 has no main effect at all. x9, x10 are null.
# Both parts are standardized on the sample, since the variance of products of correlated
# normals grows with the correlation: `interaction` is then the SD ratio of interaction to
# additive signal at every correlation, and the noise SD is half the additive SD.
# interaction = 0 is a linear additive model. p = 10 keeps the exact estimator available.
prob_sage_stress <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	learner_type = "rf",
	resampling_type = "holdout",
	correlation = 0.5,
	interaction = 1,
	...
) {
	p <- 10L
	x <- mvtnorm::rmvnorm(n_samples, sigma = stats::toeplitz(correlation^(0:(p - 1L))))
	colnames(x) <- paste0("x", seq_len(p))
	beta <- c(1, 1, 0.5, 0.5, 0.5, 0.25, 0.25, 0, 0, 0)
	f_int <- x[, 1] * x[, 2] + x[, 3] * x[, 5] + x[, 6] * x[, 7] * x[, 8]
	f_add <- as.numeric(x %*% beta)
	y <- f_add /
		stats::sd(f_add) +
		interaction * f_int / stats::sd(f_int) +
		stats::rnorm(n_samples, sd = 0.5)
	task <- as_task_regr(data.table::data.table(y = y, x), target = "y", id = "sage_stress")

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		problem_name = "sage_stress",
		conditioning_set = NULL,
		correlation = correlation,
		interaction = interaction,
		...
	)
}

# Problem: Peak regression task
prob_peak <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	n_features,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	# Generate peak data
	data <- mlbench::mlbench.peak(n = n_samples, d = n_features)

	# Create data.frame
	df <- data.frame(data$x, y = data$y)
	colnames(df) <- c(paste0("x", seq_len(n_features)), "y")

	# Create mlr3 task
	task <- TaskRegr$new(
		id = paste0("peak_d", n_features, "_n", n_samples),
		backend = df,
		target = "y"
	)

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		conditioning_set = NULL,
		...
	)
}

# Problem: Bike Sharing (real-world regression task)
prob_bike_sharing <- function(
	data = NULL,
	job = NULL,
	n_samples = NULL,
	learner_type = "rf",
	resampling_type = "holdout",
	convert_to_numeric = TRUE, # Convert factors to numeric for algorithm comparability
	...
) {
	# Load bike sharing task (requires mlr3data)
	if (!requireNamespace("mlr3data", quietly = TRUE)) {
		stop("mlr3data package required for bike_sharing task")
	}

	xdat <- mlr3misc::load_dataset("bike_sharing", package = "mlr3data")
	# Remove problematic features and convert logical to integer
	xdat[, date := NULL] # Remove character feature
	xdat[, holiday := as.integer(holiday)] # Convert logical to integer
	xdat[, working_day := as.integer(working_day)]

	if (!is.null(n_samples)) {
		checkmate::assert_number(n_samples, lower = 10, upper = nrow(xdat))
		cli::cli_warn("Subsampling {.val bike_sharing} is intended for debugging purposes only!")

		xdat <- xdat[,
			.SD[sample(nrow(.SD), n_samples)]
		]
	}

	# Optionally convert factors to numeric for fair algorithm comparison
	if (convert_to_numeric) {
		factor_cols <- names(xdat)[sapply(xdat, is.factor)]
		for (col in factor_cols) {
			# Convert factors to integers (1-based like in official SAGE example)
			xdat[[col]] <- as.numeric(xdat[[col]])
		}
	}

	task <- as_task_regr(xdat, target = "count", id = "bike_share")

	# Verify expected feature types based on conversion
	if (convert_to_numeric) {
		stopifnot(all(task$feature_types$type %in% c("numeric", "integer")))
		has_cats <- FALSE
	} else {
		stopifnot(setequal(unique(task$feature_types$type), c("numeric", "integer", "factor")))
		has_cats <- TRUE
	}

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		has_categoricals = has_cats,
		conditioning_set = NULL,
		convert_to_numeric = convert_to_numeric, # Pass through for metadata
		...
	)
}

# Problem: Correlated features (sim_dgp_correlated)
prob_correlated <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	learner_type = "rf",
	resampling_type = "holdout",
	correlation = 0.75,
	...
) {
	task <- sim_dgp_correlated(n = n_samples, r = correlation)

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		correlation = correlation, # Additional metadata
		# Condition on x2 for correlated DGP
		conditioning_set = "x2",
		...
	)
}

# Problem: Ewald et al. (2024) DGP
prob_ewald <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	task <- sim_dgp_ewald(n = n_samples)

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		conditioning_set = c("x1", "x2", "x3"),
		...
	)
}

# Problem: Interaction effects (sim_dgp_interactions)
prob_interactions <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	task <- sim_dgp_interactions(n = n_samples)

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		conditioning_set = NULL,
		...
	)
}

# Problem: Indepdendent (sim_dgp_independent)
prob_independent <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	hidden = FALSE,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	task <- sim_dgp_independent(n = n_samples)

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		conditioning_set = NULL,
		...
	)
}

# Problem: Confounding (not hidden) (sim_dgp_confounded)
prob_confounded <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	hidden = FALSE,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	task <- sim_dgp_confounded(n = n_samples, hidden = hidden)

	if ("x2" %in% task$feature_names) {
		task$set_col_roles("x2", remove_from = "feature")
	}

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		conditioning_set = "confounder",
		...
	)
}

# Problem: Mediation  (sim_dgp_mediated)
prob_mediated <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	task <- sim_dgp_mediated(n = n_samples)

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		conditioning_set = "mediator",
		...
	)
}

# Simple problem for debugging
prob_debug <- function(
	data = NULL,
	job = NULL,
	n_samples = 100,
	factors = TRUE,
	learner_type = "rf",
	resampling_type = "holdout",
	...
) {
	xdf <- data.table::data.table(x1 = rnorm(n_samples), x2 = rnorm(n_samples))
	if (factors) {
		xdf[,
			x3 := data.table::fcase(
				x2 > 1 , "a" ,
				x1 < 0 , "b" ,
				default = "c"
			)
		]
	}
	xdf[, y := x1 + rnorm(n_samples, sd = 0.1)]

	create_problem_instance(
		task = task,
		job = job,
		learner_type = learner_type,
		resampling_type = resampling_type,
		conditioning_set = NULL,
		...
	)
}
