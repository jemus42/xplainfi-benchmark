library(data.table)
library(dplyr)
library(tidyr)
library(ggplot2)
source(here::here("setup-common.R")) # all R/ helpers via source_r()

# Newest run per job design across all collected registries (R/provenance.R)
runtimes <- clean_results_runtime(latest_results("runtime"))


table(runtimes$algorithm)
table(runtimes$sampler)
table(runtimes$n_samples)
table(runtimes$n_features)
table(runtimes$n_repeats)
table(runtimes$sage_n_samples)
table(runtimes$n_permutations)


runtimes |>
	# filter(stringr::str_detect(algorithm, "MarginalSAGE")) |>
	filter(method == "PFI") |>
	# filter(stringr::str_detect(algorithm, "CFI") & sampler == "gaussian") |>
	# mutate(algorithm = glue::glue("{algorithm} {sampler}", .na = "")) |>
	filter(n_features == 20, n_samples == 5000) |>
	ggplot(aes(x = runtime, y = reorder(algorithm, runtime))) +
	facet_wrap(vars(n_samples, n_features, n_repeats), labeller = label_both) +
	geom_boxplot() +
	scale_x_log10() +
	labs(
		title = "PFI runtime",
		subtitle = "Varying by number of permutation iterations",
		x = "Runtime (s)",
		y = "Algorithm"
	) +
	theme_minimal(base_size = 14) +
	theme(plot.title.position = "plot")


runtimes |>
	filter(method == "mSAGE") |>
	# filter(stringr::str_detect(algorithm, "PFI")) |>
	# filter(stringr::str_detect(algorithm, "CFI") & sampler == "gaussian") |>
	# mutate(algorithm = glue::glue("{algorithm} {sampler}", .na = "")) |>
	filter(n_features == 20, n_samples == 5000) |>
	summarise(
		q25_secs = quantile(runtime, prob = 0.25),
		median_secs = median(runtime),
		q75_secs = quantile(runtime, prob = 0.75),
		.by = c("learner_type", "n_features", "n_permutations", "package")
	) |>
	mutate(across(where(is.numeric), \(x) round(x, 2))) |>
	arrange(median_secs)
