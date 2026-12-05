# spider

`spider` implements the SPIDER model search, which builds a collection of sparse linear regression models one model size at a time so you can look for a Rashomon effect: different models that fit about equally well.

## Installation

You can install `spider` from GitHub with `remotes`:

``` r
install.packages("remotes")
remotes::install_github("AU-R-Programming/Final-Group-3")
```

`spider` only uses packages that come with R.

## Quick example

We simulate eight predictors where only the first two matter, then search for models with up to 3 predictors. Setting `m = 4` caps the number of models scored at each dimension, so SPIDER has to sample.

``` r
library(spider)

set.seed(1)
X <- matrix(rnorm(100 * 8), 100, 8)
y <- X[, 1] + X[, 2] + rnorm(100)

fit <- spider(y, X, p_max = 3, q = 0.5, m = 4)
fit
#> SPIDER subset search object
#>   p_max: 3 | q: 0.5 | m: 4 | criterion: stats::AIC
#>   Completed depth: 3 | Stop reason: reached p_max
#>   Selected models by dimension:
#>     d = 1: 8 evaluated, 4 selected
#>     d = 2: 4 evaluated, 2 selected
#>     d = 3: 3 evaluated, 2 selected
```

`extract_models()` turns the result into a table with one row per model:

``` r
head(extract_models(fit, selected_only = TRUE))
#>   dimension row_index key predictors predictor_names    score selected
#> 1         1         1   1          1              X1 362.7858     TRUE
#> 2         1         2   2          2              X2 364.1076     TRUE
#> 3         1         4   4          4              X4 399.3231     TRUE
#> 4         1         5   5          5              X5 395.8004     TRUE
#> 5         2         1 1-4        1,4         X1 + X4 363.1345     TRUE
#> 6         2         2 1-5        1,5         X1 + X5 362.6533     TRUE
```

`summary(fit)` gives the counts and thresholds at each dimension, and `plot(fit)` shows every model's AIC by dimension.

## Main functions

- `spider()` runs the baseline SPIDER search and returns a `"spider"` object.
- `spider_rank_weighted()` is our variant, which samples candidates with rank-based weights when a dimension has more than `m` of them.
- `extract_models()` returns a table of the models, with their predictors, scores, whether they were kept, and a model key.
- `print()`, `summary()` and `plot()` work on any `"spider"` object.

## Documentation

- Each function has a help page, for example `?spider`.
- [DESIGN.md](DESIGN.md) explains the algorithm, the returned object, our policy decisions, the invariants and how the search stops.
- The report in `vignettes/spider-report.Rmd` has the simulation study, the College analysis and the comparison with the variant.
- [AI_USAGE.md](AI_USAGE.md) lists how we used AI.

## Authors

Camden Awtrey and Sam Rademaker, STAT 5210: R Programming for Data Science, Auburn University.

## License

MIT
