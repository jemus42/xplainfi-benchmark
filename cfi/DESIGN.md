# CFI lane: conditional samplers for CFI and CPI

Design of the `cfi/` lane, fixed before any results are seen.
It takes up the study that Blesch et al. (2025, cARFi, Sec. 6) leave open: how ARF settings, sample size, dimensionality, and data type affect conditional feature importance and its CPI tests.
Changes after the pilot are recorded at the end with their reason.

## Aims

1. Validity: type I error of the one-sided CPI test (`ci_method = "cpi"`, paired t-test, alpha = 0.05) for conditionally null features, and power for non-null ones.
2. Accuracy: bias and RMSE of the CFI estimate against the model-specific truth, and coverage of the CPI confidence interval for it.
3. Position: where an estimate falls between conditional and marginal importance. cARFi describes `min_node_size` as moving CFI towards marginal importance ("in-between importance") but does not measure it.
4. Recommendations: ARF settings by data type and n, and evidence for xplainfi's defaults (currently `finite_bounds = "local"`, `epsilon = 1e-3`, `min_node_size = 20`, `num_trees = 10`).

This is a stress test of ARF settings plus a comparison against other conditional samplers.

## Data-generating mechanisms

All DGMs have known conditionals, so an oracle sampler can draw from the true `P(X_j | X_-j)`.

| ID | DGM | Source | Truth available |
|---|---|---|---|
| D1 | `sim_dgp_toeplitz()`: Gaussian AR(1), `p = 10`, `beta = (0, 0.1, ..., 0.9)` | cARFi Sec. 4.1, Watson & Wright (2021) | closed form for `lm`, oracle MC for other learners |
| D2 | `sim_dgp_toeplitz_nonlinear()`: same X, cARFi step effect | cARFi Sec. 4.1 | oracle MC |
| D3 | Mixed DAG, scenario III of Blesch et al. (2024): X1, X3 10-level categorical, X2, X4 Gaussian, Y independent of X1, X2 given the rest | cARFi Sec. 4.2 | null structure only (type I error, power) |
| D4 | Gaussian copula with AR(1) latent correlation and non-Gaussian marginals: Beta(2, 5) (bounded, skewed) and log-normal (unbounded, heavy right tail), linear outcome as D1 | new, stresses `finite_bounds` | oracle MC (conditionals via the latent Gaussian) |

D1 and D2 are well specified for the Gaussian and knockoff samplers. D3 and D4 are deliberately misspecified for them and are where ARF should earn its place.

Factors, crossed within each DGM:

- correlation `r` in {0.5, 0.8} (D1, D2, D4). At 0.8 conditional and marginal importance are far apart, which makes aim 3 measurable.
- n in {300, 1000, 3000}, holdout 2/3 train, 1/3 test as in cARFi.
- p in {10, 30} for D1 only, to cover dimensionality (`beta` repeated to length p).

## Estimand

For the fitted model `f` and MSE loss, `CFI_j(f) = E[l(f(X~_j, X_-j), Y)] - E[l(f(X), Y)]` with `X~_j ~ P(X_j | X_-j)` independent of Y.
The marginal anchor `PFI_j(f)` replaces the conditional draw with a draw from `P(X_j)`.
Both are properties of the fitted model, so every replication has its own truth:

- `lm` on D1 and D4 (linear outcome, fitted coefficients `b`): `CFI_j(f) = 2 b_j beta_j E[Var(X_j | X_-j)]` and `PFI_j(f) = 2 b_j^2 Var(X_j) + 2 b_j (Cov(X) (beta - b))_j`, for any distribution of X. The cross term of the loss difference does not vanish for a fitted model, and for CFI it reduces to the factor `beta_j` because `X_j - E[X_j | X_-j]` is uncorrelated with every function of `X_-j`. The moments are exact for Gaussian X and Monte Carlo on the latent scale for D4.
- All learners: Monte Carlo truth with oracle draws on an independent evaluation sample of 50000 rows. The outcome noise cancels in the loss difference, so the true mean function replaces y. For `lm` this doubles as a check of the closed form.

The CPI null is `X_j independent of Y given X_-j`, which holds for `beta_j = 0` in D1, D2, D4 and for X1, X2 in D3.
For `lm` on a linear outcome the closed form gives `CFI_j(f) = 0` exactly for a null feature, whatever the fitted `b_j`.

## Methods

Every replication fits one model and runs all methods on the same train/test split, so method comparisons are paired.
Within a replication, cells that differ only in learner share the same data and split, cells that differ only in marginal share the latent data (the split is seeded from the task and differs), and the n = 300 data are the first rows of the n = 1000 data (common random numbers).
The analysis must not treat such cells as independent.

ARF sampler grid (`ConditionalARFSampler`):

| Setting | Levels |
|---|---|
| `min_node_size` | 2, 5, 10, 20, 50, 100 (cARFi Appendix 2.1) |
| `finite_bounds` | `"no"`, `"local"` |
| `num_trees` | 10, 50 |
| fit data | all task rows (xplainfi's default use), training rows only (cARFi Algorithm 1) |

Each sampler is run with R = `n_repeats` in {1, 20} (cARFi Sec. 4.2).
The fit data setting matters for local bounds: rows that the ARF has not seen can fall outside every bounded leaf.
`epsilon = 1e-3` is passed explicitly, and the lane requires an xplainfi with the unbounded fallback (setup aborts otherwise).

Except for ARF "train", every sampler is fitted on all task rows, as xplainfi does by default, so test rows are in its pool.
For `ConditionalKNNSampler` a test row is its own nearest neighbour: with `k = 5` about 20% of draws return the observed value and contribute a loss difference of exactly 0, which shrinks CFI (estimate/truth about 0.88 in a pre-pilot run).
This is read as a property of the default kNN sampler, not of the lane, and is a candidate fix in xplainfi (exclude the evidence row from its own pool).

References:

- oracle conditional sampler: a `ConditionalSampler` subclass defined in the benchmark that draws from the true conditional. This is the best any sampler can do, so the gap to it is the sampler's error. It also exercises xplainfi's sampler extension point.
- `ConditionalGaussianSampler`: correct for D1 and D2.
- `KnockoffSampler` (Gaussian knockoffs): the original CPI.
  A knockoff is not a draw from `P(X_j | X_-j)`: for `lm` its CFI targets `2 b_j beta_j s_j` with the SDP solution `s_j`, not `2 b_j beta_j E[Var(X_j | X_-j)]`, so its coverage of `CFI_j(f)` measures the difference in estimand, not an error. Its type I error is comparable.
- `ConditionalCtreeSampler`, `ConditionalKNNSampler`: the other conditional samplers in xplainfi.
- PFI: the marginal anchor.

Learners: `lm` (exact truth on D1 and D4) and `ranger` with 500 trees. cARFi's SVM and neural network are left out of the first full run for cost.

## Performance measures

Per (DGM cell, method, feature), with Monte Carlo SEs:

- Rejection rate of the one-sided CPI t-test at alpha = 0.05: type I error for null features, power for the others. MCSE `sqrt(p (1 - p) / n_sim)`.
- Coverage of the CPI 95% interval for `CFI_j(f)`, and coverage after removing the bias (centred on the mean estimate) to separate bias from SE error.
- Bias and RMSE of the CFI estimate relative to `CFI_j(f)`, scaled by `Var(Y)`.
- Position `lambda_j = (CFI_hat_j - CFI_j(f)) / (PFI_j(f) - CFI_j(f))`, 0 conditional, 1 marginal, for features with `beta_j > 0` and `r > 0`.
- Share of evidence rows outside every bounded leaf, i.e. rows that use the unbounded fallback.
- Runtime of the sampler fit and of `$compute()`.

Thresholds set before the full run:

- A setting is valid if its type I error is at most `0.05 + 2 MCSE`.
- Power differences under 5 percentage points, coverage differences under 2 points, and `lambda` differences under 0.1 count as practically equivalent, even when they exceed 2 MCSE.

## Replications

D1 has one null feature per replication, so type I error rests on `n_sim` draws per cell.
`n_sim = 1000` gives an MCSE of 0.7 points at 5% and is the target for the full run.
The pilot uses `n_sim = 100`.

## Plan

1. Known-answer check: oracle sampler with `lm` on D1 gives type I error near 0.05 and coverage near 0.95. This validates the pipeline before any ARF result is read.
2. Single-job debugging, then code review of the new problems, algorithms, and oracle sampler.
3. Smoke test with n = 300, 2 replications, and the cheapest grid corner.
4. Pilot (screening): D1 and D4 Beta, r = 0.8, n = 1000, both learners, the full ARF grid, 100 replications. ARF settings that are dominated on every measure are dropped from the full run.
5. Timing from the pilot, extrapolated to the full grid.
6. Full factorial run on the cluster with the pruned grid and `n_sim = 1000`.
7. Results review by a fresh reviewer before anything feeds back into xplainfi defaults or docs.

Results are stored as committed summary CSVs per run, as in the calibration lane, so later xplainfi and arf versions can be compared against them.

## Validation before the pilot

- Closed form and Monte Carlo truth agree for `lm` on Gaussian, Beta, and log-normal marginals (r = 0.8, n = 1000, all |z| < 2.5 over 60 comparisons).
- Known-answer check (oracle sampler, `lm`, D1 with r = 0.5, n = 1000, 400 replications): type I error 0.048 (MCSE 0.011) at R = 1 and 0.060 (0.012) at R = 20, pooled coverage 0.946 (0.004), bias about 0. Power rises with R, as in cARFi.
- `ConditionalARFSampler` defaults (`finite_bounds = "local"`, `epsilon = 1e-3`, unbounded fallback): `cfi/arf-defaults-check.R`, summary in `results/arf-defaults/`.

## Changes after the pilot

Pilot: D1 and D4 Beta, r = 0.8, n = 1000, p = 10, both learners, 100 replications, xplainfi 0ca4634.
Summary in `results/cfi/summary/1.2.0.9000-0ca4634-pilot/`.

The references behave as intended: the oracle has coverage 0.95, SE ratio about 1 and lambda about 0, the Gaussian, ctree and kNN samplers are close to it, and PFI has lambda about 1.
For ARF, lambda grows with `min_node_size` (fitted on training rows: about 0.15 at 2 to 10, 0.23 at 20, 0.5 at 100), and its under-coverage is mostly bias (bias-eliminated coverage 0.88 to 0.93 for the settings kept below).
These lambda values are for `finite_bounds = "local"`.

1. ARF grid: `min_node_size` 50 and 100 are dropped (`cfi_methods("full")`) for their lambda (0.30 to 0.52) and coverage (0.30 to 0.47), far from every smaller leaf size. The other factors stay, so the full grid has 32 ARF settings.
2. Self-match measure: with all task rows in the ARF, small leaves contain the test row and return values close to its own.
   The partial correlation of draw and observed value given the other features was 0.41 at `min_node_size = 2` and 0.14 at 5 when fitted on all rows, about 0 when fitted on training rows and for the oracle.
   This pulls CFI towards 0 and partly cancels the pull towards marginal importance, so lambda alone makes small leaves fitted on all rows look better than they are.
   The full run records this partial correlation per sampler and job (`cfi_self_match()`), and the analysis reports it in excess of the oracle of the same job, which is not 0 when `E[X_j | X_-j]` is nonlinear (D4).
   The screen treats positive excess as a loss with a practical threshold of 0.05.
3. Per-feature self-match, timed: `cfi_self_match()` returns one value per feature, since knockoffs mix near-copies (SDP `s_j` near 0) with negatively correlated draws, and the diagnostics run after the CFI computations with their own time column (`diag_time`).
4. `lm` is not run on D2: the step effect is even in `x_j`, so a linear model's CFI is exactly 0 for every feature and these cells would carry no power or position information.
5. Analysis (R2 review): one run at a time (`cfi_results()`, runs of different stages share problem seeds), cell by cell for memory, the null truth set to exactly 0, the SE ratio as `sqrt(mean(se^2)) / sd(err)` (the earlier `mean(se) / sd(err)` reads 0.8 for a calibrated SE whose size varies, which is what the known-answer check showed), and the screen on losses averaged over cells, since dominance in every one of more than 100 cells never occurs.
6. Environment: xplainfi `main` with the merged fallback and fixes, and setup aborts unless `rv plan` reports nothing to do, so the library matches the committed `rv.lock` (arf speed differs by up to 20x between commits).

The full run uses all DGMs above except D3, which is not implemented yet: 10 cells (D1 with p in {10, 30}, D2, D4 Beta and log-normal, each at r in {0.5, 0.8}) x n in {300, 1000, 3000} x both learners, without `lm` on D2, so 54 cells and `n_sim = 1000` (`XPLAINFI_BENCH_CFI_STAGE=full`).
The problem seed offset of 100000 keeps problem and job seeds apart up to 100000 jobs.
