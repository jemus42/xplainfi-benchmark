# Create the experiment registry for a lane, or load it if it exists. The parent
# directory (registries/<lane>/) is created first: makeExperimentRegistry() only
# creates the final path component and fails on a fresh checkout otherwise.
# Workers get all of R/ (pure definitions, mirrors source_r()) plus the lane config,
# so algorithm functions may call siblings; batchtools only serializes the registered
# function itself.
open_registry <- function(reg_path, lane, seed, packages = c("mlr3learners", "xplainfi")) {
	if (fs::dir_exists(reg_path)) {
		cli::cli_alert_warning("Loading existing registry at {.file {fs::path_rel(reg_path)}}")
		return(batchtools::loadRegistry(reg_path, writeable = TRUE))
	}
	cli::cli_alert_info("Creating registry at {.file {fs::path_rel(reg_path)}}")
	fs::dir_create(fs::path_dir(reg_path))
	batchtools::makeExperimentRegistry(
		file.dir = reg_path,
		packages = packages,
		seed = seed,
		source = c(
			list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE),
			here::here(lane, "config.R")
		)
	)
}
