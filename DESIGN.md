# SPIDER Design

## Overview

SPIDER searches for predictor subsets one model size, or dimension, at a time. It fits every single-predictor model, keeps the best ones as a screening pool, and then grows the models it keeps by adding one screened predictor at a time. At each dimension, it scores a limited number of distinct models and keeps the ones at or below the q-quantile of the criterion, which is AIC by default.

SPIDER gives a collection of models instead of one best model because many different subsets can fit about equally well. Keeping all of them lets us check for a Rashomon effect.

## Algorithm walkthrough

### Dimension 1: screening

At d = 1, we fit all p single-predictor models and score each one. The threshold is the q-quantile of the finite scores, using `quantile_type` (type 1 by default). Every predictor with a score at or below the threshold plus the tolerance goes into the screening pool, `id_screening`, and ties at the threshold are all kept. Only predictors in the screening pool can be added at later dimensions.

### Dimensions 2 to `p_max`

At each later dimension d, the steps are:

1. Take the models kept at d - 1 as parents.
2. For each parent, add each predictor from the screening pool that isn't already in it, one at a time.
3. Sort each new row.
4. Remove duplicate rows.
5. Sort the remaining rows lexicographically, by the first column, then the second, and so on.
6. If no rows are left, stop with "no eligible children".
7. If there are more than `m` rows, sample `m` of them without replacement and keep them in lexicographic order. Otherwise, keep all of them.
8. Fit and score each row. A failed fit gets `NA`.
9. If every score is `NA`, stop with "all candidates failed".
10. Compute the threshold as the q-quantile of the finite scores, using `quantile_type`.
11. Keep the rows at or below the threshold plus the tolerance.

### Why dedup comes before the m cap

Different parents can grow into the same child. For example, {1, 2} + 3 and {1, 3} + 2 both give {1, 2, 3}. If we sampled before removing duplicates, copies of the same model would take up some of the `m` slots, so fewer than `m` distinct models would be scored and some models would be fit twice. A child that can be reached from more parents would also be more likely to be sampled, and the duplicate rows would break invariant 4.

## Data structures and the returned object

`spider()` returns a list with class `"spider"` that has six parts:

- `group` is a list of length `p_max`. Entry d is an integer matrix with d columns, and each row is one model stored as its sorted predictor positions.
- `criteria` is a list that lines up with `group`, with one score for each row. A failed fit is stored as `NA`.
- `selected_group` is a list of the row numbers in `group[[d]]` that were kept, in increasing order. It's empty for a dimension where every fit failed.
- `id_screening` is an integer vector of the predictor positions kept at d = 1, which is `group[[1]][selected_group[[1]], 1]`.
- `thresholds` is a numeric vector with the threshold for each completed dimension, so its length is the completed depth.
- `meta` records the inputs (`p_max`, `q`, `m`), family, criterion label, quantile type, tolerance, seed and seed rule, completed depth, stop reason, the failure warning from the run if there was one, the number of failed fits at each dimension, which dimensions sampled, and whether the predictor names were generated.

For dimensions that were never reached, `group`, `criteria` and `selected_group` are all `NULL`.

### Why models are stored as sorted sets

A model only depends on which predictors are in it, not the order they were added. {2, 5, 7} and {7, 2, 5} are the same model, so storing every model in sorted order means the same subset always gives the same row, and duplicates are easy to remove.

### The three kinds of group entry

- A completed entry has at least one finite score, at least one kept row, and a threshold. Some of its rows can still have `NA` scores from failed fits.
- A failed entry is a dimension where every fit failed. Its rows stay with all `NA` scores, `selected_group` is empty, and there's no threshold.
- A `NULL` entry is a dimension that was never reached. This includes the dimension where the search stopped with "no eligible children", because there were no rows to store.

To tell them apart, we first check whether the entry is `NULL`. If it isn't, the dimension is completed when d is at most the completed depth in `meta`, and failed otherwise. The failed dimension is always the one right after the completed depth.

## Policies

- Quantile type: We use type 1 as the default because the threshold is always one of the actual scores, which makes it easy to explain. Types 1 to 9 are still accepted through `quantile_type`, and the type used is saved in `meta`.
- Ties and tolerance: Every model at or below the threshold plus a small absolute tolerance is kept. More than a fraction `q` of the models can be kept for two reasons. First, with type 1 the threshold is the ceiling(q·N)-th smallest of the N finite scores, so N = 10 and q = 0.25 keeps 3 models, not 2.5. Second, every model tied at the threshold is kept too. The spec requires keeping ties, and the tolerance keeps rounding error from splitting models that are actually tied.
- Failures: An error from `lm()` or the scoring function, a score that isn't a single number, `NA`, `NaN`, `Inf` and `-Inf` all count as failures. `-Inf` is included because it would otherwise beat every real model. Rank-deficient fits still count as valid because `lm()` returns a finite AIC for them.
- What's stored: A failed row stays, and its score is stored as `NA`, so `criteria` still lines up with `group`. `NA` rows are never selected and aren't used in the quantile, so `q` applies to the models that actually fit.
- Reporting: If any fit fails, there is one warning per run, and the number of failed fits at each dimension is saved in `meta`. A separate warning for every failed fit would flood the console.
- All-fail dimension: If every fit fails at d >= 2, the search stops. That dimension's rows stay with `NA` scores so we can still see what was tried, but it doesn't count as completed and doesn't get a threshold. If every fit fails at d = 1, `spider()` stops with an error, because there's no screening pool to grow from.
- Family: Only `family = "gaussian"` is supported, and any other value gives an error. Gaussian is the only family the spec requires, so every model is fit with `lm()`, with an intercept.
- Input checks: `q` has to be in (0, 1], `X` has to be a numeric matrix, and `y` has to be numeric with one value for each row of `X`. `quantile_type` has to be a whole number from 1 to 9, `eval_func` has to be a function, and the seed has to be a single finite whole number. Anything else gives an error that says which input is wrong, so the user knows what to fix.
- Missing values: `spider()` gives an error if `y` or `X` has any `NA`, `NaN` or `Inf`, and the message says which columns. If `lm()` dropped incomplete rows on its own, different models would be fit on different numbers of rows, and their AICs couldn't be compared.
- Unnamed columns: We fit every model with the internal names `x1` to `xp` so the formula always works, and keep the user's names for display. This means `eval_func` gets a fit whose coefficients are named `x1` to `xp`, not the user's column names. If the columns have no names, we generate them and note that in `meta`. A column with a blank or `NA` name gets a generated name too, like `X2` for the second column, and the user's other names are kept. Duplicate names are allowed because position is the real identity of a predictor, so model keys come from positions, with a separate readable label made from the display names.
- `m = NULL`: `NULL` means there is no cap. Otherwise, `m` has to be a positive whole number, so `5.0` is accepted but `2.5` gives an error. `Inf` also gives an error, since `NULL` already means no cap.
- Seed: We set the seed once at the start of `spider()`, like the `mc_int()` example from lecture. The seed has to be a whole number, so `seed = NULL` or `1.5` gives an error. Candidates are sorted lexicographically before sampling, so the same seed picks the same subsets. Sampling only happens when N_d > `m`, so if no dimension samples, the seed has no effect.

## Invariants

The spec's eight invariants are:

1. `group[[d]]` has exactly d columns.
2. `criteria[[d]]` has one score for each row of `group[[d]]`.
3. The predictor positions in every row are strictly increasing.
4. No two rows are the same subset.
5. Every selected index is between 1 and the number of rows in `group[[d]]`.
6. Every selected score is at or below the threshold plus the tolerance.
7. Every model at d >= 2 has at least one kept parent at d - 1, which we get by dropping one of its predictors.
8. Running `spider()` again with the same inputs and seed gives the same subsets and scores.

We use an absolute tolerance of `sqrt(.Machine$double.eps)`, about 1.5e-8, which is the same default tolerance `all.equal()` uses. It's saved in `meta`, and the invariant helper uses the same value.

The helper in `tests/testthat/helper-invariants.R` checks invariants 1 to 4 on every dimension that isn't `NULL`, including a failed one, and invariants 5 to 7 only on completed dimensions. Invariant 8 is tested separately in `test-reproducibility.R`.

## Stopping behavior

There are three stop reasons, and each one is recorded in `meta`:

1. "reached p_max": The search finished every dimension up to `p_max`.
2. "no eligible children": There are no new models to grow because the parents already contain every predictor in the screening pool. This means the search can't go deeper than the size of the pool.
3. "all candidates failed": Every fit at a dimension failed.

For "reached p_max", the completed depth is `p_max`, including when `p_max = 1`. For the other two reasons, it's d - 1, where d is the dimension where the search stopped.

`p_max` has to be a whole number from 1 to p, and any other value gives an error. The stop reason is saved in `meta` and shown by `print()` instead of as a warning, because stopping early is normal.

When the search stops early, everything up to the stopping point is kept, as described under "The three kinds of group entry."

## Variant design

Our variant is rank-weighted SPIDER, in `spider_rank_weighted()`. It only changes how candidates are sampled when a dimension has more than `m` of them. Everything else runs through the same code as `spider()`, so the baseline is still available and unchanged.

- Rule: The baseline samples `m` candidates with equal probability. The variant samples them with weights proportional to 1 / rank^`gamma`. Candidates haven't been fit yet when they're sampled, so each one gets the rank of its best kept parent at the previous dimension, where rank 1 is the kept parent with the lowest score. Ties between parents share the lowest rank.
- Arguments: `spider_rank_weighted()` takes the same arguments as `spider()`, plus `gamma`, which defaults to 1 and has to be a single finite number of 0 or more. With `gamma = 0` every candidate gets the same weight, and a larger `gamma` puts more of the sampling on children of the best parents.
- Thresholds and selection: The weights only decide which candidates get scored. Screening, the q-quantile threshold, `quantile_type`, the tolerance and how ties are kept all work the same as in `spider()`, and `thresholds` still holds criterion values. If a dimension has `m` or fewer candidates, nothing is sampled, so the variant finds exactly the same models as the baseline.
- Output: The variant returns a `"spider"` object with the same six parts, plus `model_weights`, a list lined up with `group` that has the sampling weight of each stored row (`NA` at d = 1). `meta$variant` is `"rank_weighted"` and `meta$gamma` records the `gamma` used.
- Invariants and failures: Invariants 1 to 8 still hold, and failed fits are stored as `NA` and never selected, the same as in the baseline. `test-variant-rank-weighted.R` checks this, along with the weights and the fact that `spider()` itself didn't change.

## Known limitations

- Rank-deficient fits: If column 2 is an exact copy of column 1, `lm()` drops the copy in any model that has both. The AIC of {1, 2} is then the same as the AIC of {1}, with no penalty for the extra predictor, so a model that's really size 1 can be kept at dimension 2. We count these fits as valid, so SPIDER doesn't flag them.
- `set.seed()` changes the user's random state: Because `spider()` calls `set.seed()`, running it changes the user's random number stream for the rest of their session. We documented this instead of saving and restoring the random state.
- SPIDER is a heuristic: It doesn't promise to find every near-optimal model, and its results depend on `q`, `m`, `p_max`, the criterion and the seed. A low AIC also doesn't mean a model will predict well on new data.
