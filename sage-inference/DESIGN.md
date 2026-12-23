# SAGE inference lane: `ci_method = "loss_shap"`

Design of the `sage-inference/` lane, fixed before any results are seen.
It validates the observation-wise inference for SAGE (`$importance(ci_method = "loss_shap")`, xplainfi PR #93) and the per-observation background of `MarginalSAGE` beyond the two regression scenarios they were developed on (`attic/sage-obs-inference/` in xplainfi).
Changes after the pilot are recorded at the end with their reason.

## Aims

1. Validity: coverage of the 95% interval and the rejection rate of the one-sided test (H0: SAGE value at most 0, alpha = 0.05) for regression, binary, and multiclass classification.
2. Background data of `MarginalSAGE`: does `background = "observation"` keep nominal coverage where a fixed set does not, and how large is the remaining bias of order `1 / n_samples`.
3. Estimators: the permutation estimator with few permutations and with early stopping, where the number of permutations depends on the data, and the kernel estimator's agreement with the exact one under per-observation background sets.
4. `ConditionalSAGE`: what the interval covers when the conditional sampler is estimated, and when it is fitted on rows that include the test set.
5. Resampling: what the pooled interval covers when `$compute()` trains several models (cross-validation).

This is a stress test of one method, not a comparison of methods.

## Data-generating mechanism

One DGM with three outcomes.
`X` is Gaussian, `p = 6`, with AR(1) correlation `r` among `x1` to `x5`, and `eta = x1 + 0.5 x2 + 0.5 x3 + x3 x4`.

- `x4` acts only through the interaction, so a linear model cannot use it.
- `x5` is a null feature. With `r > 0` it is correlated with `x4`.
- `x6` is pure noise, independent of all other features and of the outcome in every cell. A fitted model still uses it a little, and its predictions get worse for it, so its true SAGE value is at most 0 up to the `1 / n_samples` bias, for marginal and conditional SAGE. It is the feature for the type I error rate.
- Regression: `y = eta + N(0, 1)`.
- Binary: `P(y = b) = plogis(eta)`.
- Multiclass: `eta` plus logistic noise, cut at -1 and 1 into three ordered classes.

`p = 6` keeps the exact estimator affordable for the truth (64 coalitions).
The Gaussian `X` gives a closed-form conditional for the oracle sampler (`OracleSampler` of the CFI lane).

Factors:

- `r` in {0, 0.8}.
- Learner: linear (`lm`, logistic regression, `multinom`) and `ranger` with 100 trees. The linear models make the game additive and misspecified, the forest uses the interaction.
- `n_train = 1000` for the fixed-model studies.

The well-specified cases for the method are the exact estimator with per-observation background (marginal) and the oracle sampler (conditional).
Deliberate violations are the fixed background set judged against the population value, estimated samplers, samplers fitted on the test rows, early stopping, and several models per run.

## Estimands

All truths are properties of a fitted model, so every job has its own.
A truth is the mean of the observation-wise values of the exact estimator on an independent evaluation sample, which also gives the truth's own standard error.

- `observation`: `MarginalSAGE` with `n_samples` background rows drawn per observation from the training rows. This is also the expectation of the fixed-set value over sets.
- `fixed`: `MarginalSAGE` for the one background set of the job.
- `oracle`: `ConditionalSAGE` with the true conditional distribution.
- `gaussian`, `arf`, `knn`: `ConditionalSAGE` with that sampler as fitted once on the training rows of the job.
- Resampling study: the mean of the `observation` truths of the models of the run.

All of them average predictions over `n_samples` rows, so they include the bias of order `1 / n_samples` against marginalization over the population.
Aim 2 measures it as the difference of the `observation` truths at `n_samples` 30 and 100 on the same model.

## Methods

### Fixed-model studies (`algo_SAGEInference`)

A job is one training sample and one model.
It computes the truths, then draws `n_sets` independent test sets per test size and runs every method on each.
The model is trained in the problem, so jobs that differ in `n_samples` or measure share it.

Marginal study, `n_test` in {200, 1000}, `n_samples` in {30, 100}:

| Background | Estimators | Meant to cover |
|---|---|---|
| `observation` | exact, permutation with 5 and 20 permutations, permutation with early stopping, kernel | `observation` |
| `fixed`, one set per job | exact, permutation with 20 | `fixed` |
| `fixed`, redrawn for every test set | exact | `fixed` is not defined, judged against `observation` |

The kernel estimator has no interval.
It is compared with the exact estimator on the same test set to check that both target the same value.

Early stopping uses a budget of 50 permutations and `se_threshold = 0.05`.
At the default threshold of 0.025 the permutation estimator did not stop within 50 permutations on these games, so the default would only repeat a fixed budget.

Measures: `regr.mse`, `classif.logloss`, and for the binary outcome also `classif.ce`, whose observation-wise values are discrete.

Conditional study, regression, `r = 0.8`, `n_test` in {200, 500}, `n_samples = 30`:

| Sampler | Fit | Estimators |
|---|---|---|
| oracle | none | exact, permutation with 20 |
| Gaussian, ARF (defaults), kNN (`k = 5`) | training rows, once per job | exact (Gaussian also permutation with 20) |
| Gaussian, ARF, kNN | all rows including the test set, per test set | exact |

Each interval is judged against the oracle truth and against the truth of its sampler fitted on the training rows.
The first shows what the sampler's error does to the interval, the second whether the interval is valid for the fitted sampler it conditions on.
Conditional SAGE gives `x5` a clearly positive value through its correlation with `x4`, so the type I error rate of this study rests on `x6` alone.

### Resampling study (`algo_SAGEInferenceCV`)

A job is one data set of `n` in {300, 1000} rows.
`MarginalSAGE` trains its own models with a holdout split (one model) or 5-fold cross-validation (five models, pooled with a warning), with the exact estimator and with 20 permutations.
There is one interval per job.
Regression, `r = 0.8`, `n_samples = 30`, both learners.

## Performance measures

Per cell, method, feature, and truth, with Monte Carlo standard errors clustered by job where a job has several test sets:

- Coverage of the 95% interval, and coverage after centering on the mean estimate of the job (bias-eliminated).
- SE ratio `sqrt(mean(se^2)) / sd(estimate)` within jobs.
- Bias in units of the standard error.
- Rejection rate of the one-sided test. For `x6` it is the type I error rate, read together with the share of jobs whose truth is positive. `x5` is a null feature of the DGM but not of conditional SAGE when `r > 0`.
- Ratio of the truth's standard error to the method's, as a check that the truth is precise enough.
- Kernel: mean paired difference to the exact estimate of the same test set, with its t statistic.
- Runtime.

Thresholds set before the full run:

- An interval is valid in a cell if its coverage is at least `0.95 - 0.02 - 2 MCSE`.
- A type I error rate is acceptable up to `0.05 + 2 MCSE`.
- A truth is precise enough if its standard error is below 0.25 of the method's. Cells above that are reported with coverage against a truth-error-adjusted interval.

## Replications

Pilot: 20 jobs per cell with 25 test sets each, so 500 intervals per cell and an MCSE of about 1 point at 95% if jobs were independent draws.
Full: 40 jobs with 25 test sets (1000 intervals).
The resampling study has one interval per job and uses 200 jobs in the pilot and 1000 in the full run.

## Plan

1. Known-answer check: exact estimator, per-observation background, `lm`, regression. Coverage near 0.95 validates the pipeline.
2. Smoke test (`XPLAINFI_BENCH_SINF_STAGE=smoke`): the cheapest corner, 2 jobs.
3. Pilot with timing, then the full run with any change recorded below.
4. Results review by a fresh reviewer before anything feeds back into xplainfi docs or defaults.

The lane needs an xplainfi with `ci_method = "loss_shap"` and the `background` argument (branch `sage-obs-inference` until PR #93 is merged).
`rv.lock` must not move to it while the CFI full run is in flight, since both lanes share the project library.

Results are stored as committed summary CSVs per run under `results/sage-inference/summary/`.

## Validation before the pilot

Known-answer check, run with `x1` to `x5` before `x6` was added: `lm`, regression, `r = 0.8`, `n_samples = 30`, `n_test = 200`, per-observation background, 12 jobs with 25 test sets each and truths from 20000 rows, xplainfi `sage-obs-inference` at 9e0d4a5 or later.

- Exact estimator: coverage 0.917 to 0.930 over the five features (MCSE about 0.016), SE ratio 0.84 to 0.99. This is 1.5 to 2 MCSE below 0.95 and inside the validity threshold. The development calibration had the same lower end at `n_test = 100`, and the observation-wise values of a squared loss are skewed, so the pilot's `n_test = 1000` cells show whether this is a small-sample effect.
- Permutation estimator with 20 permutations: coverage 0.927 to 0.933.
- Kernel against exact on the same test sets: mean differences of -0.002 to -0.007 (0.4% of the largest value at most), all negative, t statistics between -0.6 and -2.1. The pilot has to show whether a small systematic difference remains.
- In the resampling study, two estimators seeded alike get identical `ranger` models, so the truth of a job belongs to all its estimators.
