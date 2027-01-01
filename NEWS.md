# posterior (development version)

### Enhancements

* New helper `brms_summary_measures()` for the mean, standard deviation, and
95% interval (or the median and MAD with `robust = TRUE`) in `summarise_draws()`,
with the column names of posterior or of brms, by @soujasK in #PRNUM.

### Documentation

* Document parallel computation options for `rstar()` by @aabhanshisharma18-oct in #500.
* Document the memory use of `.cores` in `summarise_draws()` by @soujasK in #495.

### Bug Fixes

* `rstar()` with `uncertainty = TRUE` works with `method = "ranger"` by @flaviomartil in #498.
* `uniformity_test()` uses same truncation for the pointwise Shapley values as
for the global p-value by @florence-bockting in #489.
* `entropy()` and `dissent()` return correct values in `summarise_draws()` with more
than one chain by @florence-bockting in #494.
* `print()` for `summarise_draws()` output keeps column formats set with
`tibble::num()` by @FlakesZ in #501.

# posterior 1.8.1

* Fix minor issues arising in CRAN checks on R devel.

# posterior 1.8.0

### Enhancements

* Improve performance by avoiding full sorts in `ps_tail()` and `mcse_quantile()`.
* Add `ps_tail_sorted_log_ratios()` for loo.
* `bind_draws()` for `draws_array` objects is faster and holds one copy of the
result instead of about three.
* `subset_draws()` returns its input without copying it when every variable is
selected.
* All warnings now have the class `posterior_warning` and a class for each
cause. Calling packages can catch, count, or muffle each type of warning (#470).
* The Pareto tail length in `pareto_khat()`, `pareto_diags()`,
`pareto_smooth()`, and `ps_tail_length()` now depends only on the number of
draws (#446, #478). For MCMC draws, results with the default `r_eff = NULL`
change slightly because `r_eff` was previously estimated with `ess_tail()`.
These functions are also faster now. `r_eff` is ignored, with a warning unless
it is `NULL` or `1` (#478).

### Bug Fixes

* Fix truncation operation for `uniformity_test()` (#462)
* mid-p value adjusment for discrete `PRIT` test method  
* Add additional unit tests for `uniformity_test()` 
* Remove the offset at a tied Pareto tail cutoff in `ps_tail()` and `pareto_pit()` (#468)
* Use a tolerance relative to the magnitude of `x` in `is_constant()` (#469)
* Use `x >= q` for the upper tail in `ess_quantile()` (#471)


# posterior 1.7.1

* Minor release to accommodate the JOSS paper.

# posterior 1.7.0

### Enhancements

* Add `truncate` argument to `uniformity_test()` to allow for custom truncation

### Bug Fixes

* Fix several minor issues occurring in edge cases.

### Enhancements

* Extend and export several functions related to the generalized
Pareto distribution for use in other packages. (#408)
* Support Pareto PIT functionality via `pareto_pit`. (#435)
* Allow more warnings to be turned off via option
`posterior.warn_on_merge_chains`.
* Improve documentation in many places.
* Improve tests by checking for edge cases.

# posterior 1.6.1

### Bug Fixes

* Fix a test issue that led to an R CMD check failure on R devel.

### Enhancements

* Convert lists of matrices to `draws_array` objects.
* Improve the documentation in various places.
* Implement `pit()` for draws and rvar objects. LOO-PIT can be computed using `weights`.

# posterior 1.6.0

### Enhancements

* Add `exclude` option to `subset_draws()`, which can be used to exclude
  the matched selection.
* Add `are_log_weights` option to `pareto_smooth()`, which is necessary
  for correct Pareto smoothing computation if the input vector
  consists of log weights.
* Add `pareto_smooth` option to `weight_draws()`, to Pareto smooth
  weights before adding to a draws object.
* Add individual Pareto diagnostic functions (`pareto_khat()`,
  `pareto_khat_threshold()`, `pareto_min_ss()`, `pareto_convergence_rate()`)
* `thin_draws()` now automatically thins draws based on ESS by default,
  and non-integer thinning is possible.
* Matrix multiplication of `rvar`s can now be done with the base matrix
  multiplication operator (`%*%`) instead of `%**%` in R >= 4.3.
* `variables()`, `variables<-()`, `set_variables()`, and `nvariables()` now
  support a `with_indices` argument, which determines whether variable names
  are retrieved/set with (`"x[1]"`, `"x[2]"` ...) or without (`"x"`) indices
  (#208).
* Add `extract_variable_array()` function to extract variables with indices
  into arrays of iterations x chains x any remaining dimensions (#340).
* For types that support `factor` variables (`draws_df`, `draws_list`, and
  `draws_rvars`), `extract_variable()` and `extract_variable_matrix()` can
  now return `factor`s.

# posterior 1.5.0

### Enhancements

* Added support for nested-Rhat via `rhat_nested` (#256)
* Added support for indexing draws in `rvar`s using `rvar`s (#282):
  * `x[i]` or `x[i] <- y` where `i` is a scalar logical `rvar` slices (or
    updates) `x` by its draws. Thus, if `y <- x[i]`, then `y` is the same
    shape as `x` but with `sum(i)` draws.
  * `x[[i]]` or `x[[i]] <- y` where `i` is a scalar numeric rvar slices (or
    updates) `x` by selecting the `i`th element within each corresponding draw.
    Thus, if `y <- x[[i]]`, then `y` is an `rvar` of length 1.
* Added `rvar_ifelse()`, which is a variant of `ifelse()` that accepts (and
  returns) `rvar`s (#282).
* Array broadcasting for `rvar`s has been made faster.

### Bug Fixes

* Ensure `rfun()` works with primitive functions (#290) and dots arguments (#291).
* Provide implementations of `vctrs::vec_proxy_equal()`,
`vctrs::vec_proxy_compare()`, and `vctrs::vec_proxy_order()`.
* Minor future-proofing of `cbind(<rvar>)`, `rbind(<rvar>)`, and `chol(<rvar>)`
  for R 4.4 (#304).
* Ensure that `bind_draws(<draws_rvars>)` regenerates draw ids when binding along
  chains or draws; this also fixes a bug in `split_chains(<draws_rvars>)` (#300).


# posterior 1.4.1

### Bug Fixes

* Delay applying `tibble::num()` formatting to output from `summarise_draws()`
  until `print()` is called so that summary output can be easily converted to a
  vanilla data frame (#275).


# posterior 1.4.0

### Enhancements

* Added new `rvar_factor()` and `rvar_ordered()` subtypes of `rvar()` that work
  analogously to `factor()` and `ordered()` (#149). See the new section on
  `rvar_factor`s in `vignette("rvar")`.
* The `draws_df()`, `draws_list()`, and `draws_rvars()` formats now support
  discrete variables stored as `factors` / `ordered`s (or `rvar_factor`s /
  `rvar_ordered`s). If converted to formats that do not support discrete
  variables with named levels (`draws_matrix()` and `draws_array()`),
  factor-like variables are converted to `numeric`s.
* Made `match()` and `%in%` generic and added support for `rvar`s to both
  functions.
* Added `modal_category()`, `entropy()`, and `dissent()` functions for
  summarizing discrete draws.
* Allow lists of draws objects to be passed as the first argument to
  `bind_draws()` (#253).
* Improving formatting of `summarise_draws` output via `tibble::num`.
* `print.rvar()` and `format.rvar()` now default to a smaller number of
  significant digits in more cases, including when printing in data frames.
  This is controlled by the new `"posterior.digits"` option (see
  `help("posterior-package")`).
* Implemented faster `vec_proxy.rvar()` and `vec_restore.rvar()`, improving
  performance of `rvar`s in `tibble`s (and elsewhere `vctrs` is used).

### Bug Fixes

* Ensure that `as_draws_rvars()` preserves dimensions of length-1 arrays (#265).
* Fix some minor compatibility issues with `rvar`, `vctrs`, `dplyr`, and
  `ggplot2` (#267, #269).


# posterior 1.3.1

* Minor release that fixes some CRAN check failures.


# posterior 1.3.0

### Enhancements

* Implement `for_each_draw(x, expr)`, which executes `expr` once for each draw
  of `x`, exposing variables in `x` as arrays of the shape implied by the
  indices in their names (#224).
* Implement `subset_draws()`, `thin_draws()`, and `resample_draws()` for `rvar`s (#225).
* Allow `weights` to be optional in `resample_draws()` (#225).
* Add an implementation of `drop()` for `rvar`s.
* Speed up subsetting of `draws_list` objects. (#229, #250)

### Bug Fixes

* Support remaining modes of `diag()` for `rvar`s (#246).
* Better parsing for named indices in `as_draws_rvars()`, including nested use
of `[`, like `x[y[1],2]` (#243).
* Allow 0-length `rvar`s with `ndraws() > 1` (#242).
* Ensure 0-length `rvar`s can be cast to `draws` formats (#242).
* Don't treat length-1 `rvar`s with more than 1 dimension as scalars when
casting to other formats (#248).


# posterior 1.2.2

### Enhancements

* Improve the `mcse_sd` function to not make a normality assumption. (#232)


# posterior 1.2.1

### Bug Fixes

* Correctly transform lists of data.frames into `draws_list` objects.
* Correctly drop variables on assigning `NULL` in `mutate_variables`. (#222)


# posterior 1.2.0

### Enhancements

* support casting to/from `rvar` and `distributional::dist_sample` (#109)

### Bug Fixes

* fix hidden variables in `bind_draws.draws_df` when binding
more than two objects thanks to Jouni Helske (#204)
* fix output of `pillar::glimpse()` when used on a data frame containing
`rvar`s (#210)
* drop `"draws"` and `"draws_df"` classes from `draws_df` objects if meta data
columns are removed by a `dplyr` operation (#202)
* fix output of `print.draws_df()` on objects with unrepaired draws (#217)
* ensure `variance()` works properly with `summarise_draws()` (#219)


# posterior 1.1.0

### Enhancements

* use `matrixStats` to speed up convergence functions (#190) and
`rvar` summaries (#200)

### Bug Fixes

* ensure that `as_draws_rvars()` works on lists of lists (#192)
* fix some vector recycling issues with `rvar_rng` (#195)
* ensure that `subset_draws()` respects input variable order, thanks to
Karl Dunkle Werner and Alexey Stukalov (#188)

### Other Changes

* No longer check for constant-per-chain input in effective
sample size diagnostics as this is overly conservative
especially for `ess_tail`. (#198)


# posterior 1.0.1

* ensure that all unit tests pass on all CRAN environments
* fix a problem that sometimes lead to `rvar`s being unnecessarily slow (#179)


# posterior 1.0.0

* initial CRAN release


# posterior 0.1.0

* beta release
