# xplainfi-benchmark

`batchtools` benchmark comparing **xplainfi**'s feature-importance methods against
reference implementations, on two axes: **results** (correctness) and **runtime**.

## Layout

- Two parallel lanes, `importance/` and `runtime/`, each with the same scripts:
  `config.R`, `setup-batchtools.R`, `run-experiment.R`, `collect-results.R`,
  `analysis.R`, `eta.R`, `shiny.R`.
- `calibration/` is a third, xplainfi-only lane for SAGE estimator calibration
  (`algo_SAGECalibration`): each job is one fixed game (pretrained model, shared
  marginal reference sample or conditional sampler) with an exact referee and repeated
  full-budget kernel/permutation runs. Runs are never early-stopped; `analysis.R`
  replays stopping rules from the stored convergence histories. `prob_sage_stress`
  dials correlation and interaction strength; `game_nonadditivity()` measures how far
  each game is from additive (0 = every estimator is trivially exact).
- `R/` shared: `helpers.R`, `helpers-python.R` (fippy/reticulate), `problems.R`
  (DGP generators `prob_*`), `algorithms.R` (`algo_*` fns), `submit-helpers.R`
  (job grouping/chunking, sourced by `run-experiment.R`), `estimate.R`
  (runtime estimation `write_estimates()` + `read_estimates()`, sourced by
  `eta.R` and `run-experiment.R`), `plotting.R`, `provenance.R` (provider +
  versioning plumbing).
- `setup-common.R` is the bootstrap: pkg checks + `source_r()`, which sources every
  `.R` in `R/` into the global env (like `targets::tar_source()`). Scripts source
  `setup-common.R` instead of listing individual `R/` files; a new helper in `R/` is
  picked up automatically. Registry workers `source=` all of `R/` + the lane config the
  same way, since batchtools serializes only the registered fn, not its helpers.
- `registries/<lane>/<run_id>/` — batchtools registries (gitignored, scratch).
- `results/<lane>/<run_id>.rds` — result store, one file per collected run (tracked).
- Deps via `Makefile`: `make setup` = `rv sync` (R) + `uv sync --frozen` (Python
  `.venv`, one shared env, not per-job) + `torch::install_torch()` (libtorch for
  mlr3torch). `make check` reports sync status of all three without installing —
  run before submitting. Individual targets: `r-deps`, `py-deps`, `torch`.
- Format R with `air format` (tabs, width 100). Files end with a newline.

## Providers, run ids and the result store

- **Provider is derived from the algorithm name by convention** (`R/provenance.R`):
  reference impls end in `_iml` / `_vip` / `_fippy` / `_sage`; everything else is
  xplainfi. Adding a method (e.g. a kernel SAGE estimator) needs no bookkeeping.
- `XPLAINFI_BENCH_PROVIDERS` (default `all`; e.g. `xplainfi`) — which algorithms get
  registered/run.
- **`run_id()`** = `<packageVersion>-<sha7>` (git source in `rv.lock`) or
  `<version>-cran`. Automatic, nothing to track by hand. `reg_path =
  registries/<lane>/<run_id>/`; same code → same registry (resume). A deliberate
  second run on identical code: `XPLAINFI_BENCH_RUN=<label>` appends `-<label>`.
  Each registry stores `provenance.rds` (run_id, xplainfi + arf version/SHA, setup_time);
  arf is tracked because the arf sampler behind CFI/ConditionalSAGE can change under a
  fixed xplainfi. It stamps rows, it does not key the registry.
- **Result store**: `collect-results.R` → `collect_registry()` → one per-job file
  `results/<lane>/<run_id>.rds` (job params + unpacked `algo_*` result fields +
  provenance; `importance`/`scores` stay nested, `unnest_importance()` for long form).
  Re-collecting a run overwrites its file. `load_results(lane)` stacks all files (full
  history); `latest_results(lane)` keeps the newest run per job design (`pin =
  c(Algo = "<run_id>")` to override per algorithm). Analysis/shiny read the store,
  never a registry. **Registries are disposable scratch; `results/` is tracked.**
- Design key = every column that is not `job.id`, a result field (`.result_cols`) or
  provenance. A new field in an `algo_*` return list must be added to `.result_cols`
  or `reduce_registry()` aborts (else it would silently become part of the key).
- Existing registries from before `run_id()` (no `run_id` in provenance) are not
  collectable — discard them.

## Decoupled reruns and cross-version comparison

- Instances are **seed-synchronised across registries** by the batchtools problem
  seed (`problem.seed + repl - 1`, independent of `job.id`): the same
  `(problem, parameters, replication)` yields the identical dataset regardless of
  which algorithms are present. So a single algorithm can be re-run alone; in
  `latest_results()` it replaces exactly its own rows, reference rows survive from
  older runs — no "frozen reference" special case.
- Paired-comparison join key: `c(problem, algorithm, learner_type, sampler, feature,
  repl)` + problem params. **Never join on `job.id`** (store prefixes it with run_id,
  so it is unique but still meaningless across runs).
- Invariant: keep problem defs, design grids, `repls`, and `seed` unchanged across
  versions you compare. Adding problems/params is safe; changing a DGP's generator
  invalidates the join.

## Pre-release check: dev xplainfi vs released (correctness + speed)

1. Point `rproject.toml` xplainfi at the dev branch/SHA, `rv sync`, confirm
   `packageVersion("xplainfi")`. Leave reference deps untouched.
2. Re-run xplainfi only — `XPLAINFI_BENCH_PROVIDERS=xplainfi` → `setup-batchtools.R`
   → `run-experiment.R`, for the `importance` (correctness) and
   `runtime` (speed) lanes. Reference impls are not recomputed.
3. `collect-results.R` → `results/<lane>/<new run_id>.rds`.
4. Compare old vs new: `dt <- load_results(lane)`, split by `run_id`, `merge` on the
   paired key. Correctness is **statistical** (sign agreement, CI overlap, importance
   rank correlation) — bitwise equality only for deterministic methods (LOCO), since
   changed code consumes internal RNG differently. Speed = `runtime_new / runtime_old`
   per `(algorithm, n_samples, n_features, ...)`.
5. If good: release to CRAN, pin `rproject.toml` to the tag, commit `rv.lock` + the
   new store file so the comparison is reproducible.

## Submission (`run-experiment.R` + `R/submit-helpers.R`)

- `plan_submission()` groups pending jobs on two axes: **backend** (R vs Python,
  from the `python` tag) then **resource tier** (runtime buckets → walltime). Each
  group is one `submitJobs()` call.
- **Backend isolation is the point of the split**: batchtools runs a `chunk`'s jobs
  in one R session, so R torch (mlr3torch/libtorch) and Python torch (reticulate)
  must never share a chunk. Chunk ids are offset per group; a collision aborts.
- **QoS is not set** — the Slurm template derives it from `walltime`. Resources
  carry only `walltime` (per tier) + `memory`.
- **Estimates** (`R/estimate.R`): `eta.R` runs `write_estimates()` → `eta-<lane>.rds`
  (runtime, from finished jobs). Memory is **not** measurable from accounting
  (`slurm-memcheck` sees only the chunk max, an OOM hides the culprit) — it comes from
  `memory_model()`, a closed form calibrated by single-job peak-RSS probes;
  `write_memory_model("<lane>")` → `mem-<lane>.rds`, no finished jobs needed.
  `run-experiment.R` reads both via `read_estimates()`. Both files are gitignored
  scratch. Missing runtime → chunk by job count; missing memory → `mem_default`.
- **SAGE memory is quadratic in p**: permutation/exact estimator ≈ `7.2e-6 · n ·
  sage_n_samples · p²` MB (36 GB at n=1e4, p=50, sn=200; `batch_size` does *not* cap
  it — xplainfi expands all p coalitions of a permutation before batching, upstream
  issue). Kernel estimator is ~1.6 GB at the same cell.
- **OOM recovery**: sourcing `run-experiment.R` resubmits *everything* outstanding
  (`todo()` = expired + never-run) with expired jobs' memory doubled via
  `escalate_memory()` (reads the last request from the registry, so repeated
  expiries compound — no counter). For an interactive "just retry the OOM'd ones"
  pass, `resubmit_expired()` scopes to expired only, still grouped by backend +
  tier (`resubmit_expired(factor = 4)`, `submit = FALSE` to inspect first). A group
  requests the max memory of its members, so a bumped job lifts its chunk.
- LOCO is pinned to `n_repeats = 1L` (refits, repeats are wasted work).
- Cluster functions come from `batchtools.conf.R` only — never set
  `reg$cluster.functions` in `run-experiment.R`.

## Threading parity

- `default.resources$ncpus = 2` (batchtools.conf.R). `n_threads()` (R/helpers.R)
  wraps `parallelly::availableCores()` — honors the Slurm allocation, cgroup quotas,
  etc. (all node cores off-cluster) — applied uniformly so every implementation gets
  the same CPU budget. Bias the thread count and the runtime comparison is meaningless.
- Explicit thread args set to `n_threads()`: R ranger `num.threads`, xgboost
  `nthread`, torch `torch_set_num_threads` (was uncapped → grabbed the whole node);
  Python sklearn RF / XGBoost `n_jobs`.
- BLAS-bound learners (R `lm`, sklearn linear/MLP, numpy) have no thread arg — they
  follow `OMP_NUM_THREADS`, which the BIPS Slurm job prolog sets cluster-wide, so R
  and Python BLAS already match (nothing to configure here).

## Gotchas

- `docs/` is gitignored (pkgdown default) but `docs/overview.qmd` is tracked (moved
  there). New files under `docs/` are silently ignored — `git add -f` them.
- SAGE `estimator` (permutation / kernel / exact) is a **design column**, never a name
  segment: per-estimator `CJ()` blocks `rbind(fill = TRUE)`-ed, NA budget args dropped
  by `sage_estimator_args()`. Kernel runs for both `MarginalSAGE` and `ConditionalSAGE`
  (all samplers, via `ConditionalSampler$sample_masked()`).
- Kernel draws evaluate **one test row** each, in xplainfi and in `MarginalSAGE_sage`
  alike, so `n_coalitions` means the same thing for both. Permutation evaluates the
  whole test set per coalition, so budgets are not comparable across estimators:
  `n_rows` (model rows predicted, from `$budget`) is the cost unit to compare. The
  `sage` reference reports no budget fields.
- Ground truth for SAGE is `estimator = "exact"` (p <= 12). Judge estimators on problems
  whose SAGE game is non-additive (friedman1, ewald, interactions, bike_sharing):
  on additive games (linear or nonlinear-additive f with independent features) every
  estimator converges trivially and nothing is learned about the estimators.
