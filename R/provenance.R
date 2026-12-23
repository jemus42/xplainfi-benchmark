# Provenance and provider plumbing
#
# This file has no top-level side effects (only function definitions) so it is
# safe to `source()` in the main process or pass to batchtools `source =`.
#
# Two concerns live here:
#   1. Provider classification: which implementation an algorithm belongs to
#      ("xplainfi" = the package under test, "reference" = external comparison
#      implementations). Convention-based so new algorithms need no bookkeeping.
#   2. Provenance + result store: registries are keyed by run_id() (xplainfi
#      version + git SHA); collected results are appended to results/<lane>/ as
#      one file per run and stacked on read, so runs can be compared across
#      versions without re-running anything.

# ---------------------------------------------------------------------------
# Provider classification (convention over configuration)
# ---------------------------------------------------------------------------

# Reference implementations are named `<Method>_<pkg>` (e.g. PFI_iml,
# MarginalSAGE_fippy, MarginalSAGE_sage). xplainfi's own methods carry no
# provider suffix (PFI, CFI, LOCO, MarginalSAGE, ConditionalSAGE, ...).
# A future xplainfi kernel SAGE (e.g. `KernelSAGE`) is therefore classified as
# xplainfi automatically, while `KernelSAGE_sage` would be reference.
.reference_suffix <- "_(iml|vip|fippy|sage)$"

algo_provider <- function(algo) {
	data.table::fifelse(grepl(.reference_suffix, algo), "reference", "xplainfi")
}

# Reference implementations that run through reticulate / a Python backend.
algo_is_python <- function(algo) {
	grepl("_(fippy|sage)$", algo)
}

# Given a character vector of algorithm names and the requested providers,
# return the subset to register. `providers` may include "xplainfi",
# "reference", or "all".
select_algorithms <- function(algo_names, providers) {
	if ("all" %in% providers) {
		return(algo_names)
	}
	algo_names[algo_provider(algo_names) %in% providers]
}

# ---------------------------------------------------------------------------
# Provenance capture
# ---------------------------------------------------------------------------

# Read the resolved git SHA for a package from rv.lock. rv records the resolved
# commit even when the dependency tracks a moving branch, so this is the source
# of truth for the exact code that was benchmarked (the installed DESCRIPTION
# does not carry a RemoteSha under rv).
lockfile_sha <- function(pkg = "xplainfi", lockfile = here::here("rv.lock")) {
	if (!fs::file_exists(lockfile)) {
		return(NA_character_)
	}
	lines <- readLines(lockfile, warn = FALSE)
	idx <- grep(sprintf('^name = "%s"$', pkg), lines, fixed = FALSE)
	if (length(idx) == 0) {
		return(NA_character_)
	}
	# The `source = { ... sha = "..." }` line follows the name within a few lines.
	window <- lines[idx[1]:min(idx[1] + 8L, length(lines))]
	hit <- regmatches(window, regexpr('sha = "[0-9a-f]+"', window))
	hit <- hit[nzchar(hit)]
	if (length(hit) == 0) {
		return(NA_character_)
	}
	sub('sha = "([0-9a-f]+)"', "\\1", hit[1])
}

# Registry / result-store id for the installed xplainfi: `<version>-<sha7>` for a
# git source in rv.lock, `<version>-cran` otherwise. Same code -> same id, so
# re-running setup resumes the registry. XPLAINFI_BENCH_RUN appends a label for
# a deliberate second run on identical code (e.g. a grid experiment).
run_id <- function() {
	version <- as.character(utils::packageVersion("xplainfi"))
	sha <- lockfile_sha("xplainfi")
	id <- paste0(version, "-", if (is.na(sha)) "cran" else substr(sha, 1, 7))
	label <- Sys.getenv("XPLAINFI_BENCH_RUN", unset = "")
	if (nzchar(label)) {
		id <- paste0(id, "-", label)
	}
	id
}

# A label lives only in the environment, so a session that forgets it silently
# opens the unlabelled registry. Say which one is in use, loudly if labelled
# siblings exist.
registry_path <- function(lane) {
	id <- run_id()
	path <- here::here("registries", lane, id)
	if (!nzchar(Sys.getenv("XPLAINFI_BENCH_RUN"))) {
		siblings <- list.files(here::here("registries", lane), pattern = paste0("^", id, "-"))
		if (length(siblings)) {
			cli::cli_warn(c(
				"Using unlabelled registry {.val {id}}, but labelled runs exist: {.val {siblings}}.",
				i = "Set {.envvar XPLAINFI_BENCH_RUN} to use one of them."
			))
		}
	}
	cli::cli_alert_info("Registry: {.path {fs::path_rel(path, here::here())}}")
	path
}

# One-row provenance record describing the environment a set of results was
# produced in. run_id (xplainfi version + SHA) is the primary key; arf is tracked
# too since the CFI/ConditionalSAGE arf sampler can change under a fixed xplainfi.
capture_provenance <- function(providers = "all") {
	data.table::data.table(
		run_id = run_id(),
		xplainfi_version = as.character(utils::packageVersion("xplainfi")),
		xplainfi_sha = lockfile_sha("xplainfi"),
		arf_version = as.character(utils::packageVersion("arf")),
		arf_sha = lockfile_sha("arf"),
		r_version = paste(R.version$major, R.version$minor, sep = "."),
		providers = paste(providers, collapse = ","),
		setup_time = format(Sys.time(), tz = "UTC", usetz = TRUE)
	)
}

# Persist / read the provenance record alongside a registry. Stored inside the
# registry directory so it travels with the registry; batchtools ignores unknown
# files in file.dir.
provenance_path <- function(reg_path) {
	fs::path(reg_path, "provenance.rds")
}

write_provenance <- function(reg_path, providers = "all") {
	prov <- capture_provenance(providers)
	saveRDS(prov, provenance_path(reg_path))
	prov
}

read_provenance <- function(reg_path) {
	f <- provenance_path(reg_path)
	if (fs::file_exists(f)) {
		readRDS(f)
	} else {
		NULL
	}
}

# ---------------------------------------------------------------------------
# Result store: one file per run, stacked on read
# ---------------------------------------------------------------------------
# Registries are disposable scratch. `collect_registry()` reduces one to a
# per-job table and writes results/<lane>/<run_id>.rds; `load_results()` stacks
# every such file into the full history and `latest_results()` keeps, per job
# design, the row from the newest run. Because instances are seed-synchronised
# across registries (problem.seed + repl - 1), a partial re-run of one algorithm
# replaces exactly its rows and reference rows survive from older runs.

# Columns produced by algo_* result lists (see R/algorithms.R). Everything else
# in a store row is a job parameter and thus part of the design key. Adding a
# new result field means adding it here, or reduce_registry() aborts.
.result_cols <- c(
	"scores",
	"importance",
	"runtime",
	"learner_performance",
	"learner_performance.regr.rsq",
	"budget_used",
	"n_evals",
	"n_rows",
	"value_function",
	"exact",
	"nonadditivity",
	"exact_time",
	"exact_alt_reference",
	"kernel_history",
	"permutation_history",
	"cfi_estimates",
	"cfi_truth",
	"truth_time",
	"sinf_estimates",
	"sinf_truth",
	"converged",
	"n_features",
	"n_samples",
	"task_type"
)
.prov_cols <- c(
	"provider",
	"run_id",
	"xplainfi_version",
	"xplainfi_sha",
	"arf_version",
	"arf_sha",
	"setup_time"
)

design_cols <- function(dt) {
	setdiff(names(dt), c("job.id", .result_cols, .prov_cols))
}

# One row per finished job: job parameters + unpacked algo_* result fields +
# provenance. Nested list columns (`importance`, `scores`) stay nested; see
# unnest_importance().
reduce_registry <- function(reg, reg_path = reg$file.dir) {
	results <- batchtools::reduceResultsDataTable(reg = reg)
	if (nrow(results) == 0) {
		return(data.table::data.table())
	}
	res <- data.table::rbindlist(results$result, fill = TRUE)
	unknown <- setdiff(names(res), .result_cols)
	if (length(unknown) > 0) {
		cli::cli_abort("Result field{?s} {.val {unknown}} missing from {.code .result_cols}")
	}
	res[, job.id := results$job.id]

	# getJobPars() lacks repl; it lives only in the job table
	pars <- batchtools::unwrap(batchtools::getJobPars(reg = reg))
	pars <- merge(batchtools::getJobTable(reg = reg)[, .(job.id, repl)], pars, by = "job.id")
	# runtime-lane problems carry n_features/n_samples as params; the design wins
	res[, setdiff(intersect(names(res), names(pars)), "job.id") := NULL]

	out <- merge(pars, res, by = "job.id")
	prov <- read_provenance(reg_path)
	if (is.null(prov)) {
		cli::cli_abort("No provenance.rds in {.path {reg_path}}; registry predates run_id()")
	}
	out[, provider := algo_provider(algorithm)]
	out[, (setdiff(.prov_cols, "provider")) := prov[, .SD, .SDcols = setdiff(.prov_cols, "provider")]]
	# job.id is registry-local; prefix so stacked runs never collide
	out[, job.id := paste0(run_id, ":", job.id)]
	out[]
}

store_dir <- function(lane) {
	here::here("results", lane)
}

# Reduce a registry and write it to the lane's store as <run_id>.rds.
# Re-collecting the same run overwrites its file (idempotent).
collect_registry <- function(reg_path, lane) {
	reg <- batchtools::loadRegistry(reg_path, writeable = FALSE, work.dir = here::here())
	print(batchtools::getStatus(reg = reg))
	dt <- reduce_registry(reg, reg_path)
	if (nrow(dt) == 0) {
		cli::cli_abort("No finished jobs in {.path {reg_path}}")
	}
	path <- fs::path(store_dir(lane), dt$run_id[1], ext = "rds")
	fs::dir_create(store_dir(lane))
	saveRDS(dt, path)
	cli::cli_alert_success("{nrow(dt)} jobs -> {.path {fs::path_rel(path)}}")
	invisible(dt)
}

# Full history: every run in the store, stacked.
load_results <- function(lane) {
	files <- list.files(store_dir(lane), pattern = "\\.rds$", full.names = TRUE)
	if (length(files) == 0) {
		cli::cli_abort("No results in {.path {fs::path_rel(store_dir(lane))}}")
	}
	data.table::rbindlist(lapply(files, readRDS), fill = TRUE, use.names = TRUE)
}

# Newest run wins per job design. `pin` overrides that for chosen algorithms:
# c(MarginalSAGE = "1.2.0.9000-7161a93") keeps only that run's rows for it.
latest_results <- function(lane, pin = NULL) {
	dt <- load_results(lane)
	for (algo in names(pin)) {
		dt <- dt[algorithm != algo | run_id == pin[[algo]]]
	}
	data.table::setorder(dt, -setup_time)
	dt[!duplicated(dt, by = design_cols(dt))]
}

# Long form: one row per feature, design + provenance columns broadcast.
unnest_importance <- function(dt) {
	cols <- setdiff(names(dt), c("importance", "scores"))
	dt[, importance[[1]], by = cols]
}
