# Runtime estimation from completed jobs, and reading estimates back.
#
# No top-level side effects (definitions only), so it is safe to source anywhere.
# Sourced by the eta.R lane scripts (to write) and run-experiment.R (to read).
#
# Runtime is modelled from finished jobs (write_estimates). Memory is not: chunks
# of 20 jobs share one Slurm task, so accounting (slurm-memcheck) only sees the
# chunk max and an OOM hides which job blew it. Memory instead comes from a
# closed-form model calibrated by single-job peak-RSS probes (write_memory_model).

# Fit a batchtools runtime model on the finished jobs in a registry and write it
# to eta-<prefix>.rds at the project root.
#
# reg_path  registry path (conf$reg_path)
# prefix    lane tag, e.g. "importance" / "runtime"
# ids       optional job subset to train on. Either a data.table of job ids or a
#           function(reg) returning one -- use the function form for selectors
#           that need the loaded registry, e.g.
#           `\(reg) findExperiments(repls = 1:20, reg = reg)`. NULL uses all jobs.
# rf        ranger hyperparameters for estimateRuntimes()
# n_print   rows to print in the ETA table
write_estimates <- function(
	reg_path,
	prefix,
	ids = NULL,
	rf = list(num.trees = 1000, min.node.size = 10, mtry = 10, max.depth = 9),
	n_print = 1000
) {
	reg <- suppressMessages(batchtools::loadRegistry(reg_path, writeable = FALSE))
	if (is.function(ids)) {
		ids <- ids(reg)
	}
	tab <- batchtools::unwrap(batchtools::getJobPars(ids = ids, reg = reg))

	cli::cli_h1("Status")
	# Informational only; a scheduler hiccup must not lose the estimate
	status <- try(batchtools::getStatus(tab, reg = reg), silent = TRUE)
	if (inherits(status, "try-error")) {
		cli::cli_alert_warning("Status unavailable: {conditionMessage(attr(status, 'condition'))}")
	} else {
		print(status)
	}

	est <- do.call(batchtools::estimateRuntimes, c(list(tab), rf, list(reg = reg)))
	cli::cli_h1("ETA assuming {n_print} parallel jobs")
	print(est, n = n_print)
	cli::cli_inform("Runtime model R^2: {round(est$model$r.squared, 2)}")

	out <- here::here(paste0("eta-", prefix, ".rds"))
	saveRDS(est, out)
	cli::cli_alert_success("Wrote {.file {out}}")
	invisible(est)
}

# Read estimates for a lane. Returns list(runtimes, memory), each a
# data.table(job.id, ...) or NULL when absent.
#
#   runtimes  from eta-<prefix>.rds  (written by write_estimates)
#   memory    from mem-<prefix>.rds  (external slurm-memcheck output, if you have it)
#
# Accepts both the full estimate object (uses $runtimes / $memory) and a bare
# data.table (legacy snapshots such as results/runtime-est.rds).
read_estimates <- function(prefix, runtime_path = NULL, memory_path = NULL) {
	pick <- function(path, field) {
		if (is.null(path) || !fs::file_exists(path)) {
			return(NULL)
		}
		x <- readRDS(path)
		# The estimate object (class RuntimeEstimate) also carries a data.table
		# class, so check its $runtimes/$memory element before the bare-dt case
		# (a legacy flat snapshot like results/runtime-est.rds).
		inner <- tryCatch(x[[field]], error = function(e) NULL)
		dt <- if (is.data.frame(inner)) {
			inner
		} else if (is.data.frame(x)) {
			x
		} else {
			NULL
		}
		if (is.null(dt)) NULL else data.table::as.data.table(dt)
	}
	list(
		runtimes = pick(runtime_path %||% here::here(paste0("eta-", prefix, ".rds")), "runtimes"),
		memory = pick(memory_path %||% here::here(paste0("mem-", prefix, ".rds")), "memory")
	)
}

# Peak memory (MB) per job from its design, calibrated on single-job VmHWM probes
# of the extreme cells (login node, 2026-09-20, xplainfi 1.2.0.9000-7161a93):
#   permutation/exact SAGE  ~ 7.2e-6 * n * sage_n_samples * p^2  (36 GB at 1e4 x 50 x 200;
#     the estimator expands all p coalitions of a permutation before batching,
#     so batch_size does not cap it -- upstream issue)
#   kernel SAGE             1.6 GB at the same cell
#   CFI gaussian/knn/ctree  1-2 GB at 1e4 x 50 x 50 repeats
#   arf sampler             forge() working set: CFI ~ 0.018 * n * p (5 GB at 17379 x 12),
#                           ConditionalSAGE ~ 4.2e-4 * n * sage_n_samples * p (10 GB at
#                           17379 x 12 x 100), on top of the SAGE core
#   PFI / LOCO / iml / vip  < 1.3 GB;  Python refs <= 3 GB (chunk maxima)
# Non-linear learners add ~1 GB at bike_sharing size (rf 3.3 GB, mlp 2.4 GB marginal SAGE).
# No accumulation across a chunk's sequential jobs (RSS flat after gc over 5 jobs).
memory_model <- function(tab, buffer = 1.3, floor_mb = 2048) {
	tab <- data.table::as.data.table(tab)
	# a design column may be absent (lane never varies it) or NA (only some
	# problems take it, e.g. n_samples for bike_sharing subsampling)
	col <- function(x, default) {
		v <- if (x %in% names(tab)) tab[[x]] else rep(default, nrow(tab))
		data.table::fifelse(is.na(v), default, v)
	}
	n <- col("n_samples", 5000)
	# bike_sharing runs on the full dataset (n_samples is a debug-only subsample arg)
	if ("problem" %in% names(tab)) {
		n <- data.table::fifelse(tab$problem == "bike_sharing", 17379, n)
	}
	p <- col("n_features", 12)
	sn <- data.table::fifelse(is.na(col("sage_n_samples", NA_real_)), 0, col("sage_n_samples", 0))
	est <- col("estimator", NA_character_)
	sampler <- col("sampler", NA_character_)
	algo <- tab$algorithm
	is_sage <- algo %chin% c("MarginalSAGE", "ConditionalSAGE")
	sage_core <- data.table::fifelse(
		is_sage & !is.na(est) & est != "kernel",
		7.2e-6 * n * sn * p^2,
		data.table::fifelse(is_sage, 2e-5 * n * sn * p, 0)
	)
	sampler_add <- data.table::fcase(
		sampler == "arf" & is_sage , 4.2e-4 * n * sn * p      ,
		sampler == "arf"           , pmax(500, 0.018 * n * p) ,
		sampler == "ctree"         ,                     1500 ,
		sampler == "knn"           ,                      500 ,
		default = 0
	)
	learner <- col("learner_type", "linear")
	base <- data.table::fcase(
		algo_provider(algo) == "reference" , 3000 ,
		learner != "linear"                , 2200 ,
		default = 1200
	)
	mem <- (base + sage_core + sampler_add) * buffer
	tab[, .(job.id, memory = ceiling(pmax(floor_mb, mem)))]
}

# Write mem-<prefix>.rds for every job in the registry so read_estimates() sizes
# memory requests from the model instead of mem_default.
write_memory_model <- function(prefix, reg = batchtools::getDefaultRegistry(), ...) {
	tab <- batchtools::unwrap(batchtools::getJobTable(reg = reg))
	mem <- memory_model(tab, ...)
	out <- here::here(paste0("mem-", prefix, ".rds"))
	saveRDS(mem, out)
	cli::cli_alert_success("Wrote {.file {out}}: {nrow(mem)} jobs, max {max(mem$memory)} MB")
	print(merge(tab[, .(job.id, algorithm)], mem, by = "job.id")[,
		.(p50 = median(memory), max = max(memory)),
		by = algorithm
	][order(-max)])
	invisible(mem)
}
