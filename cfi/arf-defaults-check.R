# Receipt for xplainfi's ConditionalARFSampler defaults (branch arf-local-bounds):
# finite_bounds = "local", epsilon = 1e-3, and the unbounded fallback for evidence rows
# outside every bounded leaf. Draws are compared with the true Gaussian conditional via
# z = (x~ - E[X_j | X_-j]) / sd(X_j | X_-j): mean 0 and variance 1 for an exact sampler.
# Writes results/arf-defaults/arf-defaults-check.{rds,csv}. Run: Rscript cfi/arf-defaults-check.R
suppressMessages({
	library(arf)
	library(data.table)
})
foreach::registerDoSEQ()
p <- 10L
n_train <- 1000L
n_test <- 500L
cell <- function(seed, r, mns) {
	set.seed(seed)
	S <- stats::toeplitz(r^(0:(p - 1L)))
	X <- as.data.table(mvtnorm::rmvnorm(n_train + n_test, sigma = S))
	setnames(X, paste0("x", 1:p))
	te <- n_train + seq_len(n_test)
	out <- list()
	for (fit in c("all", "train")) {
		rows <- if (fit == "all") seq_len(nrow(X)) else seq_len(n_train)
		a <- adversarial_rf(
			X[rows],
			num_trees = 10L,
			min_node_size = mns,
			verbose = FALSE,
			parallel = FALSE,
			replace = FALSE
		)
		psis <- list(
			no = forde(a, X[rows], finite_bounds = "no", parallel = FALSE),
			local_1e6 = forde(a, X[rows], finite_bounds = "local", epsilon = 1e-6, parallel = FALSE),
			local_1e3 = forde(a, X[rows], finite_bounds = "local", epsilon = 1e-3, parallel = FALSE)
		)
		for (j in c(1L, 5L)) {
			Sinv <- solve(S)
			s2 <- 1 / Sinv[j, j]
			Xt <- as.matrix(X[te])
			mu <- -(Xt[, -j] %*% Sinv[-j, j]) * s2
			ev <- X[te, -j, with = FALSE]
			draw <- function(psi, nomatch) {
				forge(
					psi,
					n_synth = 1L,
					evidence = ev,
					evidence_row_mode = "separate",
					nomatch = nomatch,
					verbose = FALSE,
					parallel = FALSE
				)[[paste0("x", j)]]
			}
			z <- function(x) (x - mu) / sqrt(s2)
			add <- function(setting, x, miss) {
				out[[length(out) + 1L]] <<- data.table(
					seed,
					r,
					mns,
					fit,
					j,
					setting,
					z = as.numeric(z(x)),
					miss = miss
				)
			}
			add("no", draw(psis$no, "force"), FALSE)
			for (nm in c("local_1e6", "local_1e3")) {
				x <- draw(psis[[nm]], "na")
				miss <- is.na(x)
				old <- x
				old[miss] <- draw(psis[[nm]], "force")[miss] # previous behaviour: random leaf
				new <- x
				new[miss] <- draw(psis$no, "force")[miss] # fallback: unbounded leaves
				add(paste0(nm, "_old"), old, miss)
				add(paste0(nm, "_fallback"), new, miss)
			}
		}
	}
	rbindlist(out)
}
grid <- CJ(seed = 1:20, r = c(0.5, 0.8), mns = c(5L, 20L, 100L))
res <- rbindlist(parallel::mclapply(
	seq_len(nrow(grid)),
	function(i) do.call(cell, as.list(grid[i])),
	mc.cores = 16L
))
saveRDS(res, here::here("results", "arf-defaults", "arf-defaults-check.rds"))
options(width = 200)
cat("\nAll rows: mean(z), var(z) by setting (pooled over seeds, features)\n")
print(dcast(
	res[, .(v = sprintf("%.2f/%.2f", mean(z), var(z))), by = .(fit, r, mns, setting)],
	fit + r + mns ~ setting,
	value.var = "v"
))
cat("\nUnmatched rows only: share and var(z), old (random leaf) vs fallback\n")
print(res[
	setting %like% "local_1e3" & miss,
	.(n = .N, var_z = round(var(z), 2), mean_abs_z = round(mean(abs(z)), 2)),
	by = .(fit, r, mns, setting)
][order(fit, r, mns, setting)])
print(res[
	setting == "local_1e3_fallback",
	.(miss_share = round(mean(miss), 4)),
	by = .(fit, r, mns)
])
cat("\nPer-seed var(z) difference local_1e3 - local_1e6 (fallback), mean and sd over seeds\n")
d <- dcast(
	res[
		setting %in% c("local_1e6_fallback", "local_1e3_fallback"),
		.(v = var(z)),
		by = .(seed, fit, r, mns, setting)
	],
	seed + fit + r + mns ~ setting,
	value.var = "v"
)
print(d[,
	.(
		diff_mean = round(mean(local_1e3_fallback - local_1e6_fallback), 3),
		diff_sd = round(sd(local_1e3_fallback - local_1e6_fallback), 3)
	),
	by = .(fit, r, mns)
])
cat("\nPer-seed var(z) difference local_1e3_fallback - no\n")
d2 <- dcast(
	res[
		setting %in% c("no", "local_1e3_fallback"),
		.(v = var(z)),
		by = .(seed, fit, r, mns, setting)
	],
	seed + fit + r + mns ~ setting,
	value.var = "v"
)
print(d2[,
	.(
		diff_mean = round(mean(local_1e3_fallback - no), 3),
		se = round(sd(local_1e3_fallback - no) / sqrt(.N), 3),
		share_better = mean(abs(local_1e3_fallback - 1) < abs(no - 1))
	),
	by = .(fit, r, mns)
])

# Committed summary (the per-draw rds is gitignored).
summary <- res[,
	.(mean_z = mean(z), var_z = var(z), miss_share = mean(miss), n = .N),
	by = .(fit, r, mns, setting)
]
fwrite(summary, here::here("results", "arf-defaults", "arf-defaults-check.csv"))
