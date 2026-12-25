# fabletools (development version)

This major release introduces model modifiers, which change how forecasts are
produced from a fitted model: `simulate_bootstrap_iid()`, `simulate_bootstrap_block()` and
`simulate_analytical_iid()` give forecasts from bootstrapped or simulated sample paths,
and the experimental `conformal_scp()` gives split conformal prediction
intervals. Reconciliation is now done with `mutate()` and the stable
`reconcile_*()` functions, model columns can be combined into experimental
model data frames, and fables gain the `fbl_df` class. Mables without any models
or series are now supported, `lag()` keeps the short-term memory of each
fitted model, and groundwork has been laid for mixtime-based tsibbles.

## New features

* `get_frequencies()` now accepts mixtime time units (e.g.
  `mixtime::cal_gregorian$year(1L)`), so they can be used as seasonal periods.
* Model columns from the same mable can now be combined with `cbind()` (e.g.
  `mutate(fit, joint = cbind(ets, arima))`) into an experimental model data
  frame (the `mdl_df` class, see `?model_data_frame`): a data frame of model
  columns for the same series, which can be stacked with `rbind()`. Model data
  frames are printed as a column for each of their models, and results
  computed from the mable (such as `forecast()`, `generate()`, `accuracy()` and
  `tidy()`) label their models as `joint$ets` and `joint$arima` (an error is
  given if these labels aren't unique, such as for a mable that also has a
  model column named `joint$ets`). `simulate_analytical_iid()` and `conformal_scp()`
  modify each model of a model data frame, while `simulate_bootstrap_iid()` and
  `simulate_bootstrap_block()` sample jointly across all of its models (using the same
  resampled time points). Reconciliation is applied to model columns before
  combining them.
* Composite models (`decomposition_model()` and `combination_model()`, and
  combinations of models with arithmetic, `combination_ensemble()`,
  `combination_weighted()`, `mean()`, `sum()` and `weighted.mean()`) are now
  model data frames of the models they are made from, rather than a single
  model hiding its parts. A decomposition model is a model data frame of its
  decomposition (named `dcmp`) and the models of its
  components (named after their response, such as `season_adjust`), and a
  combination model has a column for each model (named after the model, such
  as `ets`, unless named in `...`). Unlike other model data frames, results
  computed from the mable (such as `forecast()`) are those of the combined
  model, labelled by its column name. Composites nest, `components()` of a
  decomposition model gives its decomposition, `simulate_bootstrap_iid()` and
  `simulate_bootstrap_block()` sample jointly across all of their models, and
  `refit()` refits a decomposition model to the decomposition of the new data.
  `tidy()` and `coef()` give the estimates of each model of a composite (such
  as `dcmp$season_adjust`), and `glance()` gives the variance of the combined
  model's residuals.
  Combining model columns of a mable (e.g. `mutate(fit, avg = (ets + arima)/2)`)
  gives the same combination as `combination_model()`, while combining
  individual models (`mdl_ts`) is no longer supported. `conformal_scp()` and
  `stream()` (for decomposition models) don't yet support composite models.
* Model specifications can be combined with `cbind()` into a model data frame
  specification (e.g. `model(data, sys = cbind(TSLM(Trips ~ GDP), ARIMA(GDP)))`),
  which is estimated into a model data frame of its models. In any model data
  frame (including those combined from model columns with `cbind()`), a model
  that uses a variable modelled by another model (such as a regressor) is
  forecast with the forecasts of that variable (ex-ante forecasts), unless it
  is given in `new_data`. Forecasts from sample paths (such as with `simulate_bootstrap_iid()`)
  simulate from the sample paths of the regressors, which includes their
  uncertainty, while other forecasts use the means of the regressors'
  forecasts, with a warning. The results of a model data frame are those of
  its outputs (the models that no other model uses), labelled by its column
  name if it has one output. The forecasts of the regressors are added to the
  fable (and their sample paths to the results of `generate()`). See
  `?model_data_frame` for details.
* The future values of regressors in `new_data` can be distributions (such as
  the forecasts of a regressor from an earlier fable). Forecasts from sample
  paths simulate each path from a draw of the distributions (keeping the paths
  of sample distributions), while other forecasts use their means, with a
  warning. A fable of one model's forecasts can be given as `new_data`
  directly.
* Added `simulate_bootstrap_iid()`, `simulate_bootstrap_block()`, and `simulate_analytical_iid()`, which
  wrap a fitted model (via `mutate()`) so that `forecast()`/`generate()`
  produce forecasts from bootstrapped or simulated sample paths instead of
  closed-form/analytical results (#434). This replaces `forecast()`'s
  `simulate=`/`bootstrap=`/`times=` arguments and `generate()`'s `bootstrap=`/
  `bootstrap_block_size=` arguments, which are now deprecated in favour of
  wrapping the model directly, e.g.
  `fit %>% mutate(ets = simulate_bootstrap_iid(ets)) %>% forecast()`. The deprecated
  `times` argument doesn't change the number of paths of a modified model. Modifiers can
  be nested in either order, and keep the reconciliation of the model column
  they wrap, so `simulate_bootstrap_iid(reconcile_mint(ets))` and
  `reconcile_mint(simulate_bootstrap_iid(ets))` both give bootstrapped coherent
  forecasts. `conformal_scp()` adjusts the forecasts of the model whichever is
  applied first, and wrapping a model with the same modifier again replaces
  its settings. Modified models are printed with their modifiers, e.g.
  `<simulate_bootstrap_iid(ETS(A,N,N))>`. When
  applied to a `mdl_lst` column spanning multiple series, `simulate_bootstrap_iid()`/
  `simulate_bootstrap_block()` sample jointly across the series (the same historical
  time point is drawn for every series at a given replicate/step), so their
  historical cross-sectional relationship carries over into the simulated
  forecasts; if the series don't share the same historical time domain,
  sampling is restricted to the overlapping period and a warning is raised.
  Models that couldn't be estimated (`NULL` models) are left out of the joint
  sampling and give `NA` forecasts, and an informative error is given when the
  series have no residuals at the same time points (or too few in a row for
  the blocks of `simulate_bootstrap_block()`).
  They can also be applied directly to a model specification inside
  `model()`, e.g. `model(ets = simulate_bootstrap_iid(ETS(value)))`, in which case
  each series is fitted and wrapped independently (not jointly).
* Model combinations work with the modifiers. Combinations of simulated or
  bootstrapped models are forecast from the combined sample paths (rather
  than a degenerate distribution), and bootstrapping a combination (e.g.
  `simulate_bootstrap_iid((ets + arima)/2)`) resamples the residuals of each of its
  models at the same time points. A combination is no longer modified by the
  modifiers of its first model.
* Added the experimental `conformal_scp()` for producing forecast
  distributions using split conformal prediction, e.g.
  `fit %>% mutate(ets = conformal_scp(ets))`. Each forecast horizon is
  calibrated with the out-of-sample errors of rolling-origin refits of the
  model on expanding windows of at least `initial` (by default 10)
  observations, and horizons with too few errors give `NA` forecasts. Models with
  exogenous regressors aren't supported yet, and give an error (#411).
* Added `reconcile_mint()`, `reconcile_bu()`, `reconcile_td()`, and
  `reconcile_mo()` for reconciling forecasts, bringing reconciliation into the
  same `<family>_<variant>` naming used by `bootstrap_*()`/`simulate_*()`.
  These are now the documented, stable reconciliation functions, and are no
  longer experimental. They are applied to model columns with `mutate()`, e.g.
  `mutate(fit, lm = reconcile_mint(lm))`, as `reconcile()` is now
  soft-deprecated. Like the other model modifiers, they are S3 generics
  that also apply to model data frames (reconciling each model column) and to
  model specifications, e.g. `model(lm = reconcile_mint(TSLM(y)))`, which
  reconciles the models after all series are estimated. Reconciling models that
  are already reconciled is an error. The original names (`min_trace()`, `bottom_up()`,
  `top_down()` and `middle_out()`) are superseded, but will continue to work
  without warnings.
* Added the `interval_coverage()` interval accuracy measure for the
  proportion of actual values within the prediction interval, which is
  included in `interval_accuracy_measures` (#368).
* Added support for the mixtime-based tsibble of a forthcoming tsibble
  release, where `interval()` is a mixtime time unit (or a list of them) and
  the index can be a `mixtime` vector. `common_periods()` and
  `get_frequencies()` work with these intervals, so seasonal models,
  `season()`, `fourier()`, `lag("year")`, `accuracy()` and `features()` work
  with them. Text forecast horizons of years or months (such as
  `h = "1 year"`) cover that calendar period for mixtime indices, as they do
  for `Date` and `POSIXct` indices. Results for multi-year, numeric and
  irregular intervals match those with current tsibble releases, which are
  still supported. If tsibble provides an `aggregate_key()` generic,
  fabletools uses it with its own method, so the two packages no longer mask
  each other's `aggregate_key()`.
* `get_frequencies()` now accepts mixtime durations, so seasonal periods and
  forecast horizons can be given as e.g. `forecast(h = mixtime::years(2L))`
  or `season(period = mixtime::weeks(1L))`.
* Variate names of distributions are now read and set with
  `distributional::variates()` when it exists, and with `dimnames()` for
  released versions of distributional that predate it.
* The `trend()`, `season()` and `fourier()` specials of `common_xregs` now
  count steps of the interval for mixtime indices using the index's own time
  units, rather than `default_time_units()`, which measures sub-daily
  intervals in seconds. fable's models have their own copies of these
  specials, and so are unaffected.
* Parallel processing now uses mirai: after starting workers with
  `mirai::daemons()`, models are estimated in parallel by `model()`, as are
  the other computations on the models of a mable (such as `forecast()`,
  `generate()`, `fitted()` and `residuals()`). Warnings, messages and errors
  from the workers are relayed, and random results
  are reproducible from `set.seed()` whatever the number of workers. The
  compute profile and the number of models in each parallel task can be set
  with the `fabletools.compute` and `fabletools.chunk_size` options.
* Progress bars from cli (as used by mirai) are now shown in interactive
  sessions when estimating models with `model()`, and for the other
  computations on the models of a mable (such as `forecast()`, `generate()`,
  `fitted()` and `residuals()`), that take more than a few seconds. These
  functions gain a `.progress` argument to show or hide (or name) the progress
  bar of a call, as in purrr, and progress bars are configured with cli's options. Wrapping code with
  `progressr::with_progress()` is no longer needed, and progressr is now only
  suggested: it reports progress for the deprecated future backend, or for
  all progress bars with `options(cli.progress_handlers = "progressr")`.
* Fewer data are sent to parallel workers, as the function applied to each
  model no longer carries all of the models (or data) with it.

## Bug fixes

* Fixed `MAAPE()` multiplying the percentage errors by 100 before taking the
  arctangent, which made it close to `pi / 2` for all but very accurate
  forecasts. It now follows the definition of Kim and Kim (2016).
* Fixed multi-step fitted values (`fitted()` with `h > 1`) not finding the
  `hfitted()` and `refit()` methods of models whose fit has more than one class,
  such as `decomposition_model()` and `ARFIMA()`. This warned that no method
  existed even when values were returned. Decomposition models with a single
  `ETS()` or `ARIMA()` component model now use its `hfitted()` method, giving the
  same values as that model, rather than repeatedly refitting it.
* Fixed `decomposition_model()` with a single component model (usual for
  non-seasonal data) losing that model's specification and transformation.
  Forecasts from a transformed component (such as `log(season_adjust)`) were
  returned on the transformed scale, and components with exogenous regressors
  couldn't be forecast.
* Fixed `refit()` and `interpolate()` erroring for a `decomposition_model()`
  whose single component model uses exogenous regressors.
* Fixed arithmetic with models from `decomposition_model()` which have several
  component models, such as `(dcmp + snaive)/2`. It split them into their
  component models, which gave an error about differing response variables, or
  silently ignored the transformation of the decomposed response (such as
  `STL(log(y))`) when another model was listed first.
* Fixed negating a model column of a mable (such as `-ets`) giving an error.
* Fixed `CRPS()` silently approximating the score of sample distributions from
  their quantiles instead of computing it exactly from the samples
  (@hendersontrent, #446).
* Fixed fabletools with the development version of distributional, where the
  type of a forecast distribution was no longer recognised.
* Text forecast horizons of years or months (such as `h = "1 year"`) for data
  with a `Date` or `POSIXct` index now cover exactly that calendar period
  after the end of the data, e.g. 366 days when the year includes 29 February
  (#196). Previously they were approximated with 365.25 days per year.
* Modelling a keyed tsibble without any observations now returns a mable with
  no rows, rather than an error (#313). Results computed from a mable without
  any models, such as `forecast()`, `fitted()`, `augment()` and `accuracy()`,
  are empty with the same structure as for a mable with models (except for
  `components()`, which depends on the models). This includes models using
  specials which need observations, such as `trend()`, and `interpolate()`.
  The response variable(s) of a mable are now retained when it is modified
  rather than recomputed from its models, which also allows mables with
  missing (`NULL`) models to be combined (#234).
  Missing models are treated as NULL models (see `null_model()`) without any
  data, so they give missing forecasts (`dist_missing()`), accuracy measures
  and summaries.
  `as_mable()` gains a `response` argument for constructing mables without any
  models.
* Transformations with time-varying parameters from the data, such as
  `box_cox(resp(value), lambda)`, now work with `fitted()`, `residuals()`,
  `response()`, `refit()`, `stream()` and `reconcile_mint()` reconciliation
  (#301, #382). The parameters are stored with the model's data, alongside the
  response. `forecast()`, `generate()`, `refit()` and `stream()` give an
  informative error if the parameter isn't in `new_data`.
* The `trend()` special of `common_xregs` (not used by fable's models, which
  have their own) for irregular time series is now proportional to elapsed
  time in the units of the time index, instead of `NaN`.
* The `trend()` special of `common_xregs` now converts `knots` and `origin` to
  the class of the time index, and errors if they're incompatible. Numeric
  times can still be fractional for integer indices (e.g. `knots = 2005.5`).
  Previously other classes (e.g. a `Date` origin for a `yearmonth` index, or
  text knots) silently gave wrong trends.
* The default origin of the `trend()` special of `common_xregs` is now the
  first time point of each series. Previously the origin of the first series
  estimated was reused for every other series, dataset and `model()` call
  using the same model specification, which gave wrong forecasts for series
  starting at different times and errors for datasets with a different index
  class.
* Fixed `common_periods()` giving incorrect frequencies for sub-daily
  intervals made of several units (e.g. 1 hour 30 minutes).
* Fixed `select()`, `transmute()`, `rename()`, `rename_with()`, `names<-` and
  `relocate()` dropping the fable class or distribution column (#324, #348,
  #403). `transmute()` follows a renamed distribution (e.g.
  `transmute(fc, d = value)`), and removing the distribution with `mutate()`
  gives an informative error.
* Fixed `rbind()` and `vctrs::vec_rbind()` of mables giving incorrect keys.
  `rbind()` now errors if the combined mables have the same series, like
  `bind_rows()`. Slicing a mable to no rows (e.g. with `vctrs::vec_slice()`)
  keeps the structure of its models.
* Fixed `[[<-` and `[<-` not registering model columns in a mable (#402,
  #323), and removed model columns (e.g. with `mutate(fit, ets = NULL)`)
  still being registered as models.
* Adding model columns to a mable with `cbind()` and giving a mable duplicate
  column names with `names<-` now error, rather than giving corrupt mables.
* Fixed `reconcile_mint()` positive definite check not being scale invariant (#358).
  Diagonal weights are checked to be positive, and covariance matrices are
  checked on the correlation scale, so series with very different scales are
  accepted.
* Improved error for singular covariance matrices in `reconcile_mint()` (#309).
* Fixed `accuracy()` spreading extra arguments with more than one value (such
  as `level = c(80, 95)`) across the series and models, which is now an
  error. The interval accuracy measures also require a single `level`.
* Fixed `reconcile_td()` with `method = "average_proportions"` or
  `"proportion_averages"` forecasting the top series with the `new_data` of
  another series, and `reconcile_mo()` erroring when forecasting with
  `new_data`.
* `reconcile_mo()` with the split at the bottom level of the hierarchy is now
  bottom-up reconciliation, rather than an error. This includes the default
  `split = 1` for hierarchies with a single level below the total.
* Fixed `reconcile_td()` and `reconcile_mo()` reconciliation collapsing sample path
  forecasts (e.g. from `simulate_analytical_iid()`) to degenerate distributions (#408).
  Only the distributions of the series being disaggregated (the top or split
  level) need to be normal or sample paths, so they no longer collapse when
  other series have different distributions.
* Fixed `generate()` erroring for mables with model columns of different
  classes, such as models using different reconciliation methods (#408).
* Fixed parallel estimation not being used when `future::plan()` is set
  without attaching future (#363, #420).
* Improved error for name clashes with existing `.model` or `.rep` columns in
  `forecast()` and `generate()` (#275).
* Fixed `generate()`'s `seed` argument not restoring R's global RNG state
  afterwards (it was overwriting its own snapshot of the prior state with the
  seed itself before restoring it, so the ambient RNG stream was left
  altered, and a stale `.Random.seed` value triggered spurious "not an
  integer vector" warnings on the next seeded call). `generate(seed = )` is
  now deprecated in favour of calling `set.seed()` before `generate()`.
* Fixed misleading "object not found" errors when estimating models with
  `future::plan(multisession)` that reference global variables or functions
  (#146, #405, #412). The global values used in a model's formula are now
  sent to the workers when the model is estimated.
* Fixed `stream()` failing for every model with an "argument is of length
  zero" error, caused by `stream.mdl_ts()` not setting the model definition's
  `stage` before evaluating specials on the new data (unlike `forecast()`,
  `generate()`, `interpolate()` and `refit()`, which all set a stage).
* Fixed `lag()` (used in specials such as `xreg()`) returning `NA` for the
  first observation(s) of a `stream()` call, by having it recognise the new
  `"stream"` stage as a source of short-term memory (#446).
* Fixed `lag()`-based regressors (and other specials relying on short-term
  memory via `self$recent_data`) resolving incorrectly whenever a model
  definition is reused for more than one call, including repeated
  (chained) `stream()` calls, `forecast()` or `generate()` following a
  `stream()`/`refit()`, and (most commonly) `model()`/`forecast()` across
  multiple series or multiple training windows (e.g. from
  `stretch_tsibble()`), since every series shares the same model definition
  object (#318, #326). The short-term memory is now snapshotted onto each
  fitted model individually, rather than only ever living on the shared,
  mutable model definition. Models estimated with fabletools 0.8.0 or earlier
  don't have their own short-term memory, so `forecast()`, `generate()` and
  `stream()` with `lag()` now error for them, asking for the model to be
  re-estimated.
* Fixed `lag()` not lagging the regressors of models using `special_xreg()`
  (such as fable's `TSLM()`), which used the unlagged regressor. Lagged
  regressors of these models now also use the short-term memory of the model
  when forecasting.
* `forecast()` and `generate()` no longer require `new_data` for regressors
  that are only used through `lag()`, e.g. `ARIMA(y ~ lag(x, 3))` and
  `TSLM(y ~ lag(x, 3))` can now be forecast with `h = 3`. Missing regressors are treated as `NA`, so forecasts
  beyond the lag use the short-term memory and are `NA` after that (#318).
* Fixed `autolayer()` for tsibble data using the fable method when ggtime isn't
  installed.
* Block bootstrapped innovations (from `generate(bootstrap_block_size = )`,
  now `simulate_bootstrap_block()`) no longer join residuals across missing values, and
  bootstrapped innovations for multivariate models are now centred on the mean
  residual of each response.

## Improvements

* Increased the minimum required version of distributional to 0.6.0 for upstream
  improvements to statistics on transformed distributions (#442).
* `accuracy()` of a mable now computes interval and distribution measures from
  the fitted distributions (#137).
* fabletools now requires R 4.1.0 or later.
* Increased the minimum required versions of rlang to 1.0.0, vctrs to 0.3.0
  and lifecycle to 1.0.0, matching the functionality used by fabletools.
* The models of a mable (from `mable_vars()`) are now always in the order of
  their columns, so the models of results such as `forecast()` follow the
  column order (e.g. after `relocate()`).
* Added the "The model formula" vignette (`vignette("model_formula",
  package = "fabletools")`), which describes the response and transformations
  on the left hand side of a model formula (including `resp()` and `vars()`),
  and the specials and regressors on the right hand side.
* Documentation improvements (#281, #371, #389, #410).
* Estimating models for many series with `model()` is faster, as work shared by
  the series (such as parsing the model formula and finding the interval of
  each series) is no longer repeated for each series.
* The `trend()`, `season()` and `fourier()` specials of `common_xregs` are
  faster, as they compute their regressors directly from the time index.
  `season()` now gives an informative error for seasonal periods of less than
  2 observations, and gives missing values (rather than dropping rows) for
  times in an incomplete seasonal period of a non-integer length.
* `get_frequencies()` accepts the interval of a tsibble in place of the
  tsibble.
* Added `check_gaps()`, `check_regular()` and `check_ordered()` for the `check`
  function of model classes. When models are estimated with `model()`, the gaps
  of every series are found together, which is much faster than using
  `tsibble::has_gaps()` for each series.
* The reconciliation functions (`reconcile_*()`) now give an informative
  error when they aren't applied to a column of models, rather than failing
  later in `forecast()`.

## Breaking changes

* `fitted()` now returns a fable of fitted distributions, with point fitted
  values from `point_fitted` (by default `.fitted`, their mean), so
  back-transformed fitted values are means rather than medians. Models'
  `fitted()` methods may return distributions (#137).
* `forecast()` of a model now returns its forecast distribution, and of a list
  of models (a column of a mable) a list of their forecast distributions,
  rather than fables. The fable of a mable's forecasts is built from these
  distributions, with the point forecasts computed once for all models.
  Methods for models that still return a fable keep working, as its forecast
  distribution is used, and they are given `point_forecast = list()` so that
  no point forecasts are computed for each model.
* `generate()` now simulates every series of a model column before moving on
  to the next model column (as `forecast()` does), rather than every model
  column of a series before moving on to the next series. For mables with
  more than one model column and more than one series, simulations after
  `set.seed()` therefore differ from those of fabletools 0.8.0. Mables with a
  single model column or a single series, the deprecated `seed` argument
  (which reseeds each model), and simulated or bootstrapped forecasts from
  `forecast()` are unaffected.
* The `origin` argument of the `fourier()` special of `common_xregs` is
  deprecated, as it had no effect. Fourier terms are anchored to the time
  index's epoch, consistent with `season()`.
* `reconcile()` is soft-deprecated in favour of `mutate()` with the
  `reconcile_*()` functions (e.g. `mutate(lm = reconcile_mint(lm))`).
* The `bias_adjust` argument of `forecast()`, defunct since fabletools 0.2.0,
  has been removed. Using it is an error (including when forecasting a single
  fitted model), rather than being silently ignored; please use
  `point_forecast` instead.
* The `type` argument of `augment()`, deprecated since fabletools 0.2.1, is
  now defunct and errors. Response residuals are in the `.resid` column, and
  innovation residuals are in the `.innov` column.
* Using methods with lists of models that only have the `lst_mdl` class
  (rather than `mdl_lst`), deprecated since fabletools 0.7.0, now always warns.
* `rbind()` of fables and dables, deprecated since fabletools 0.2.0, is now
  defunct and errors. Please use `bind_rows()` instead.
* The defunct `construct_fc()` has been removed. `forecast()` methods for a
  model should return a vector of distributions from the distributional
  package.
* The superseded internal utility function `bias_adjust()` has been deprecated.
  The forecast mean has been correctly calculated (including 'bias adjustments')
  in the `mean()` function of distributional objects for a long time. The 
  forecast median can be obtained using `median()` on a forecast distribution.
* All of the mable's S3 methods (`forecast()`, `generate()`, `accuracy()`,
  `report()`, `augment()`, `glance()`, `tidy()`, and others) now dispatch on
  `mbl_df` rather than `mdl_df`, completing the class rename announced in
  0.8.0. `mdl_df` is kept as a trailing class on mable objects for this
  release so old `inherits(x, "mdl_df")` checks in downstream code keep
  working, but packages defining their own methods for mables (rather than
  relying on `is_mable()`) need to dispatch on `mbl_df` to keep working once
  the trailing `mdl_df` class is removed from mables in v1.1.0. The `mdl_df`
  class is now used for model data frames.
* The `fbl_ts` class for fable data frames will be renamed to `fbl_df` (a
  fable data frame), for consistency with the mable (`mbl_df`) class. Fables
  now have the `fbl_df` class before `fbl_ts`, and all of the fable's S3
  methods now dispatch on `fbl_df` (the `autoplot()`, `autolayer()` and
  `fortify()` methods, including those from ggtime, are registered for both
  classes). The `fbl_ts` class is kept for now so
  old `inherits(x, "fbl_ts")` checks continue working, but it is recommended
  to use `is_fable()` instead.
* The `mdl_defn` class for model specifications is renamed to `mdl_spec`.
  The `mdl_defn` class is kept for this release, and will be removed in
  v1.1.0.
* Mables, fables and model specifications saved with fabletools 0.8.0 or
  earlier (with the `mdl_df`, `fbl_ts` and `mdl_defn` classes) are upgraded to
  the new classes when they are used, so they keep working with all methods.
  `is_fable()` also recognises fables with only the `fbl_ts` class.
* Parallel processing with a `future::plan()` is deprecated in favour of
  `mirai::daemons()` (for example, `plan(multisession, workers = 4)` becomes
  `mirai::daemons(4)`). It keeps working, and is used when mirai workers
  haven't been started. Random results computed in parallel with mirai come
  from random number streams made by fabletools for each series, so they
  differ from those computed with future.

# fabletools 0.8.0

## New features

* Model combination now uses a joint N-way convolution that correctly accounts
  for the full residual covariance structure across all component models.
* Added `sum()`, `mean()`, and `weighted.mean()` S3 methods for `mdl_ts` and
  `mdl_lst` objects, providing explicit N-way model combination with equal,
  uniform, or custom weights respectively.
* All model arithmetic operators (`+`, `-`, `*`, `/`) now produce a single
  `model_combination` object with correctly implied weights. Arbitrary nested
  expressions such as `((m1 + m2)/2 + m3)/2` automatically flatten into a
  single joint combination.

## Bug fixes

* `combination_ensemble()` now computes inverse-variance weights using
  response residuals (`type = "response"`) rather than innovation residuals.
  This is particularly important for models where the innovation residual 
  variance is not comparable to the variance on the response scale, e.g. for
  multiplicative ETS models (#320).
* Replaced unintuitive behaviour of previous pairwise iterative approach for 
  model combination (e.g. `(A + B + C)/3` as `((A + B) + C)/3`) which used 
  pairwise covariances that yield different results for different orders of
  models (#321).
* Fixed computing training `accuracy()` with global models.

## Improvements

* Added `with_bottom` argument to `coherent_smat()` for inclusion of identity
  matrix entries for bottom level time series. Setting this to FALSE produces
  the A matrix (aggregated series only).
* Added `"bottom"` attribute for `coherent_smat()` for safely identifying the
  index positions of bottom level series via graph coherency structures.

## Breaking changes

* The `mdl_df` class for mable data frames will be renamed to `mbl_df` (a 
  mable data frame). This is to avoid a naming inconsistency with the `mdl_ts`
  and `mdl_lst` (for local and global models respectively), and free the class 
  name for an eventual `mdl_df` multi-model class. The `mbl_df` class has been
  added, and `mdl_df` will be removed in the next minor release (v0.9.0).

# fabletools 0.7.0

## New features

* Added `coherent_smat()` and `coherent_cmat()` for obtaining the structural and
  zero-constraint matrices that encode the coherency structure of related time
  series (#429).

## Improvements

* Added the preferred `mdl_lst` class to the previously named `lst_mdl` class 
  for consistency with other model list classes `mdl_df` and `mdl_ts` (#433).
* Added `mdl_lst` methods for `augment()`, `glance()`, and `tidy()` to enable global models (including reconciliation models) to
  provide statistics for these methods (#424).
* Added warning for `hfitted()` used on models without `refit()` method (#432).

# fabletools 0.6.1

Small patch to progress deprecation of graphics functionality that required updating reverse dependencies to require fabletools >=0.6.0.

## Breaking changes

* The `autoplot()` and `autolayer()` methods for graphics functions now require the fabletools to be attached (not just loaded). If you previously used `library()` to load fabletools (or fable, fpp3), your code will continue to work. We do however recommend that you also include `library(ggtime)` (or fpp3) for time-series graphics going forward.

# fabletools 0.6.0

This release migrates graphics functionality to `{ggtime}`. The commonly used graphics functions are currently exported with a soft deprecation message. To use the `autoplot()` and `autolayer()` time series plot helper functions please include `library(ggtime)` in your code.

After a (very) gradual deprecation process, the `{ggtime}` dependency will be removed and the graphics functions will stop being re-exported. This deprecation process is planned to span approximately 2 years, after which explicitly using `{ggtime}` will be required.

## Improvements

* Update for compatibility with distributional v0.6.0.
* Documentation improvements.

# fabletools 0.5.1

Compatibility release for upcoming ggplot2 4.0.0 release.

## Bug fixes

* Fixed forecast autoplot() and autolayer() draw key for single-point
  multiple-forecast ribbons (#414).
* Fixed issue with `accuracy(<fbl_ts>)` when not all key variables were 
  specified in `by` (#421).

# fabletools 0.5.0

## New features

* Added the `IRF()` generic and appropriate mable methods for computing
  impulse response functions from fitted models.
* It is now possible to `generate()` bootstrap sample paths for
  multivariate models.

## Improvements

* Added support for multivariate model forecasting with transformation using
  sample paths.
* Performance improvements relating to forecasting with transformations and 
  sample paths.
* Forecast plots now explicitly use marginal distributions for plotting
  forecast intervals from multivariate distributions.
* Added optional progress reporting when producing forecasts, it can be
  enabled using `progressr::with_progress()`

## Bug fixes

* Fixed issue with `autoplot()` and length 1 forecasts (#400).

# fabletools 0.4.2

Minor patch to build package with latest R version as requested by CRAN.

# fabletools 0.4.1

Minor patch for upcoming release of ggdist v3.3.1

## Improvements

* Added (scaled) pinball loss metrics to `interval_accuracy_measures` (#379).
* Improved use of random seed in parallel modelling and forecasting (#384).
* Documentation improvements

# fabletools 0.4.0

## Improvements

* Improved handling of `combination_model()` when used with transformed
  component models.
* `autoplot(<fbl_ts>)`, `autolayer(<fbl_ts>)` and `autoplot(<dcmp_ts>)` now use
  the ggdist package visualising uncertainty with distributional vectors.

# fabletools 0.3.4

## New features

* The formula parser now identifies and stores length 1 values in the 
  transformation environment. This simplifies common tasks like automatic
  box-cox parameters for each series, which can now be done with
  `fable::ARIMA(box_cox(y, feasts::guerrero(y)))`.

## Improvements

* Added support for visualising different point forecasts (say means and medians)
  when only one forecast is to be plotted for each series.
  
## Bug fixes
* Resolved issue with `autoplot(<fbl_ts>)` not identifying multiple point 
  forecasts by `linetype`.
* Fix for indexing of bottom series in `top_down()` and `middle_out()`
  reconciliation methods (#362, #364 @FedericoGarza)

# fabletools 0.3.3

## Improvements

* Fixed handling of transformed distributions which accept a parameter from the
  dataset.
* `.` in a model formula for `xreg` implemented with `special_xreg()` will now
  include all measured variables (excluding the index and key variables).
* Improved handling of transformations with forecast sample distributions.
* Added support for reconciling sample paths.
* `accuracy(<fbl_ts>)` can now summarise accuracy over key variables. This is
  done by specifying the accuracy `by` argument and not including some (or all)
  of the fable's key variables (#341).
* Like `forecast()`, `generate()` will now keep exogenous regressors in the
  output table.
* Re-export `generics::forecast()` for better compatibility with registering 
  methods alongside other packages (#375).

# fabletools 0.3.2

## New features

* Added `hypothesize()` generic for running statistical tests on a trained model.
* Added `combination_weighted()` function for producing a combination model with
  arbitrary weights.

## Improvements

* The fallback residuals() method now handles transformations when 
  `type = "innovation"`.
* Improved supported expressions for producing combination models. The 
  appropriate response variable is now simplified for all functions that produce
  that original response variable. This notably includes `0.7*mdl1 + 0.3*mdl2` -
  if `mdl1` and `mdl2` are models with the same response variables, then the 
  resulting combination model will also have the same response variable.
* Documentation improvements.

## Bug fixes

* Fixed issue with exogenous regressors (`xreg`) in reconciliation methods that 
  partially forecast the hierarchy.
* Fixed issue with keys being dropped when several `mdl_df` (mable) objects were
  combined.

# fabletools 0.3.1

## New features

* Added `outliers()` generic for identifying the outliers of a fitted model.
* Added `special_xreg()` special generator, for producing a model matrix of
  exogenous regressors. It supports an argument for controlling the default 
  inclusion of an intercept.
* Migrated `common_xregs` helper from fable to fabletools for providing a
  common and consistent interface for common time series exogenous regressors.
* Added experimental support for passing the tsibble index to `features()`
  functions if the `.index` argument is used in the function.

## Improvements

* Added transformation support for fallback `fitted(h > 1)` method (#302).
* Documentation improvements.

# fabletools 0.3.0

## New features

* Added `scenarios()` function for providing multiple scenarios to the 
  `new_data` argument. This allows different sets of future exogenous regressors
  to be provided to functions like `forecast()`, `generate()`, and 
  `interpolate()` (#110).
* Added `quantile_score()`, which is similar to `percentile_score()` except it
  allows a set of quantile `probs` to be provided (#280).
* Added distribution support for `autoplot(<dable>)`. If the decomposition 
  provides distributions for its components, then the uncertainty of the 
  components will be plotted with interval ribbons.
* Added block bootstrap option for bootstrapping innovations in `generate()`.
* Added multiple step ahead fitted values support via `fitted(<mable>, h > 1)`.
* Added `as_fable(<forecast>)` for converting older `forecast` class objects to
  `fable` data structures.
* Added `top_down(method = "forecast_proportion")` for reconciliation using the
  forecast proportions techniques.
* Added `middle_out()` forecast reconciliation method.
* Added directional accuracy measures, including `MDA()`, `MDV()` and `MDPV()`
  (#273, @davidtedfordholt).
* Added `fill_gaps(<fable>)`.

## Improvements

* The `pinball_loss()` and `percentile_score()` accuracy measures are now scaled
  up by 2x for improved meaning. The loss at 50% equals absolute error and the
  average loss equals CRPS (#280).
* Automatic transformation functions formals are now named after the response
  variable and not converted to `.x`, preventing conflicts with values named `.x`.
* `box_cox()` and `inv_box_cox()` are now vectorised over the transformation
  parameter `lambda`.
* `RMSSE()` accuracy measure is now included in default `accuracy()` measures.
* Specifying a different `response` variable in `as_fable()` will no longer
  error, it now sets the provided `response` value as the distribution's new 
  response.
* Minor vctrs support improvements.

## Bug fixes

* Data lines in fable `autoplot()` are now always grouped by the data's key.
* Fixed `bottom_up()` aggregation mismatch for redundant leaf nodes (#266).
* Fixed `min_trace()` reconciliation for degenerate hierarchies (#267).
* Fixed `select(<mable>)` not keeping required key variables (#297).
* Fixed `...` not being passed through in `report()`.

# fabletools 0.2.1

## New features

* Added `bottom_up()` forecast reconciliation method.
* Added the `skill_score()` accuracy measure modifier.
* Added `agg_vec()` for manually producing aggregation vectors.

## Improvements

* Fixed some inconsistencies in key ordering of model accessors (such as 
  `augment()`, `tidy()` and `glance()`) with model methods (such as `forecast()`
  and `generate()`).
* Improved equality comparison of `agg_vec` classes, aggregated values will now
  always match regardless of the value used.
* Using `summarise()` with a fable will now retain the fable class if the 
  distribution still exists under the same variable name.
* Added `as_fable.forecast()` to convert forecast objects from the forecast
  package to work with fable.
* Improved `CRPS()` performance when using sampling distributions (#240).
* Reconciliation now works with hierarchies containing aggregate leaf nodes,
  allowing unbalanced hierarchies to be reconciled.
* Produce unique names for unnamed features used with `features()` (#258).
* Documentation improvements
* Performance improvements, including using `future.apply()` to parallelize 
  `forecast()` when the `future` package is attached (#268).

## Breaking changes

* The residuals obtained from the `augment()` function are no longer controlled
  by the `type` argument. Response residuals (`y - yhat`) are now always found
  in the `.resid` column, and innovation residuals (the model's error) are now
  found in the `.innov` column. Response residuals will differ from innovation
  residuals when transformations are used, and if the model has non-additive
  residuals.
* `dist_*()` functions are now removed, and are completely replaced by the 
  distributional package. These are removed to prevent masking issues when
  loading packages.
* `fortify(<fable>)` will now return a tibble with the same structure as the 
  fable, which is more useful for plotting forecast distributions with the 
  ggdist package. It can no longer be used to extract intervals from the 
  forecasts, this can be done using `hilo()`, and numerical values from a 
  `<hilo>` can be extracted with `unpack_hilo()` or `interval$lower`.

## Bug fixes

* Fixed issue with aggregated date vectors (#230).
* Fixed display of models in `View()` panel.
* Fixed issue with combination models not inheriting vctrs functionality (#237).
* `aggregate_key()` can now be used with non-syntactic variable names.
* Added tsibble cast methods for fable and dable objects, fixing issues with
  tidyverse functionality between datasets of different column orders (#247).
* Fixed `refit()` dropping reconciliation attributes (#251).

# fabletools 0.2.0

## New features

* Distributions are now provided by the distributional package, which is more
  space efficient and allows calculation of distributional statistics including
  the `mean()`, `median()`, `variance()`, `quantile()`, `cdf()` and `density()`.
* `autoplot.fbl_ts()` and `autolayer.fbl_ts()` now accept the `point_forecast`
  argument, which is a named list of functions that describe the method used to
  obtain the point forecasts. If multiple are specified, each method will be
  identified using the `linetype`.
* Added accuracy measures: `RMSSE()`, `pinball_loss()`, `scaled_pinball_loss()`.
* Added accessor functions for column names (or metadata) of interest. This 
  includes models in a mable (`mable_vars()`), response variables 
  (`response_vars()`) and distribution variables (`distribution_var()`).
* Added support for combinations of non-normal forecasts, which produces mean
  point forecasts only.
* Added support for reconciling non-normal forecasts, which produces reconciled
  point forecasts only.
  
## Improvements

* Improved dplyr support. You can now use `bind_*()` and `*_join()` operations
  on mables, dables, and fables. More verbs are supported by these extension
  data classes, and so behaviour should work closer to what is expected.
* Progress reporting is now handled by the progressr package. This allows you to
  decide if, when, and how progress is reported. To show progress, wrap your 
  code in the `progressr::with_progress()` function. Progress will no longer be
  displayed automatically during lengthy calculations.
* Improved support for streaming data to models with transformed response
  variables.
* `hilo.fbl_ts()` now keeps existing columns of a fable.
* `forecast()` will now return an empty fable instead of erroring when no
  forecasts are requested.
* `is_aggregated()` now works for non-aggregated data types.
* Documentation improvements.

## Breaking changes

* The fable returned by `forecast()` now stores the distribution in the column
  named the response variable (previously, this was the point forecast). Point
  forecasts are now stored in the `.mean` column, which can be customised using
  the `point_forecast` argument.
* The `bias_adjust` option for forecast() is replaced by `point_forecast`,
  allowing you to specify which point forecast measures to display (fable/#226).
  This has been done to reduce confusion around the argument's usage, 
  disambiguate the returned point forecast's meaning, and also allow users 
  to specify which (if any) point forecasts to provide.
* The data coercion functions `as_mable`, `as_dable`, and `as_fable` have been
  changed to accept character vectors for specifying common attributes (such as
  response variables, and distributions).
* The `models` argument for `mable` and `as_mable` has been replaced with `model`
  for consistency with the lack of plural in `key`.
* Intervals from multivariate distributions are now returned as data frames of 
  `hilo` intervals. The columns are the response variables. Similar structures 
  are returned when computing other distributional statistics like the `mean`.
* `hilo` intervals can no longer be unnested as they are now stored more 
  efficiently as a vctrs record type. The `unpack_hilo()` function will continue
  to function as expected, and you can now obtain the components of the interval
  with `x$lower`, `x$upper`, and `x$level`,
* `rbind()` methods are deprecated in favour of `bind_rows()`
* The row order of wide to long mable operations (such as `accuracy()`) has 
  changed (due to shift to `pivot_longer()` from `gather()`). Model column name
  values are now nested within key values, rather than key values nested in
  model name values.

## Bug fixes

* Fixed `show_gap` option not working when more than one forecast is plotted.
* Fixed `autolayer()` plotting issues due to inherited aesthetics.
* `aggregate_key()` no longer drops keys, instead they are kept as <aggregated>.
* Forecast reconciliation now works with historical data that is not temporally
  aligned.
* Fixed `forecast()` producing forecasts via `h` when `new_data` does not 
  include a given series (#202).

# fabletools 0.1.3

## Improvements

* Better support for tidyverse packages using vctrs.
* Performance improvements for reconciliation and parsing.
* `xreg()` can now be called directly as a special.

## Bug fixes

* Fixed `accuracy.fbl_ts()` error when certain names were used in the fable.

# fabletools 0.1.2

## Improvements

* Added MAAPE accuracy measure.
* Added support for exogenous regressors in decomposition models.
* Added support for generating data from combination models.
* Forecast plots via `autoplot.fbl_ts()` and `autolayer.fbl_ts()` now support
  the `show_gap` argument. This can be used to connect the historical observations
  to the forecasts (#113).
  
## Breaking changes

* Decompositions are now treated as models. 
  To access the decomposed values, you will now have to use `components()`.
  For example, `tourism %>% STL(Trips)` is now `tourism %>% model(STL(Trips)) %>% components()`.
  This change allows for more flexible decomposition specifications, and better interfaces for decomposition modelling.

## Bug fixes

* Fixed `select.mdl_df()` usage with negative select values (#120).
* Fixed `features()` for a tsibble with key variables but only one series.
* Fixed interpolated values not being back transformed (tidyverts/fable#202).
* Fixed `stream()` causing issues with subsequent methods (#144).

# fabletools 0.1.1

## Breaking changes

* Updated method names available for `min_trace()` reconciliation (@GeorgeAthana).

## Improvements

* Improved error messaging for failing features.
* Added Continuous Ranked Probability Score (`CRPS()`) accuracy measure.
* Transformations of features are now computed for separately for each key, allowing transformations such as `scale(value)` to be used.
* Added structural scaling method for MinT (`min_trace(method = "wls_struct")`) forecast reconciliation (@GeorgeAthana).
* Performance improvements.
* Documentation improvements.

## Bug fixes

* Added failure condition for disjoint reconciliation graphs.

# fabletools 0.1.0

* First release.

## New features
### Data structures
* Added the mable (model table) data class (`mdl_df`) which is a tibble-like data structure for applying multiple models to a dataset. Each row of the mable refers to a different time series from the data (identified by the key columns). A mable must contain at least one column of time series models (`mdl_ts`), where the list column itself (`lst_mdl`) describes how these models are related.
* Added the fable (forecast table) data class (`fbl_ts`) which is a tsibble-like data structure for representing forecasts. In extension to the key and index from the tsibble (`tbl_ts`) class, a fable (`fbl_ts`) must contain columns of point forecasts for the response variable(s), and a single distribution column (`fcdist`).
* Added the dable (decomposition table) data class (`dcmp_ts`) which is a tsibble-like data structure for representing decompositions. This data class is useful for representing decompositions, as its print method describes how its columns can be combined to produce the original data, and has a more appropriate `autoplot()` method for displaying decompositions. Beyond this, a dable (`dcmp_ts`) behaves very similarly to a tsibble (`tbl_ts`).

### Modelling
* Support for model (`new_model_class()`, `new_model_definition()`) and decomposition definitions (`new_decomposition_class()`, `new_decomposition_definition()`).
* Added parsing tools to compactly specify models using a formula interface. Transformations specified on left hand side, where the response variable is determined by object length. In case of a conflict in object length, such as `GDP/CPI`, the response will be the ratio of the pair. To transform a variable by some other data variable, the response can be specified using `resp()`, giving `resp(GDP)/CPI`. Multiple variables (and separate transformations for each), can be specified using `vars()`: `vars(log(GDP), CPI)`. The inputs to the model are specified on the right hand side, and are handled using model defined specials (`new_specials()`).
* Added methods to train a model definition to a dataset. `model()` is the recommended interface, which can fit many model definitions to each time series in the input dataset returning a mable (`mdl_df`). The lower level interface for model estimation is accessible using `estimate()` which will return a time series model (`mdl_ts`), however using this interface is discouraged.

### Forecasting
* Added `forecast()`, which allows you to produce future predictions of a time series from fitted models. The methods provided in fabletools handle the application of new data (such as the future index or exogenous regressors) to model specials, giving a simple and consistent interface to forecasting any model. The forecast methods will automatically backtransform and bias adjust any transformations specified in the model formula. This function returns a fable (`fbl_ts`) object.
* Added a forecast distribution class (`fcdist`) which is used to describe the distribution of forecasts. Common forecast distributions have been added to the package, including the normal distribution (`dist_normal()`), multivariate normal (`dist_mv_normal()`) and simulated/sampled distributions (`dist_sim()`). In addition to this, `dist_unknown()` is available for methods that don't support distributional forecasts. A new distribution can be added using the `new_fcdist()` function. The forecast distribution class handles transformations on the distribution, and is used to create forecast intervals of the `hilo` class using the `hilo()` function. Mathematical operations on the normal distribution are supported.
* Added tools for working with transformations in models, including automatic back-transformation, transformation classes (`new_transformation()`), and bias adjustment (`bias_adjust()`) methods.
* Added `aggregate_key()`, which is used to compute all levels of aggregation in a specified key structure. It supports nested structures using `parent / key` and crossed structures using `keyA * keyB`.
* Added support for forecast reconciliation using `reconcile()`. This function modifies the way in which forecasts from a model column are combined to give coherent forecasts. In this version the MinT (`min_trace()`) reconciliation technique is available. This is commonly used in combination with `aggregate_key()`.

### Generics
* Added broom package functionality for `augment()`, `tidy()`, and `glance()`.
* Added `components()`, which returns a dable (`dcmp_ts`) that describes how the fitted values of a model were obtained from its components. This is commonly used to visualise the states of a state space model.
* Added `equation()`, which returns a formatted display of a fitted model's equation. This is commonly used to conveniently add model equations to reports, and to better understand the structure of the model.
* Added accessors to common model data elements: fitted values with `fitted()`, model residuals with `residuals()`, and the response variable with `response()`. These functions return a tsibble (`tbl_ts`) object.
* Added `refit()`, which allows an estimated model to be applied to a new dataset.
* Added `report()`, which provides a detailed summary of an estimated model.
* Added `generate()` support, which is used to simulate future paths from an estimated model.
* Added `stream()`, which allows an estimated model to be extended using newly available data.
* Added `interpolate()`, which allows missing values from a dataset to be interpolated using an estimated model (and model appropriate interpolation strategy).
* Added `features()`, along with scoped variants `features_at()`, `features_if()` and `features_all()`. These functions make it easy to compute a large collection of features for each time series in the input dataset.
* Added `feature_set()`, which allows a collection of registered features from loaded packages to be accessed using a tagging system.

### Models
* Added `decomposition_model()`, which allows the components from any decomposition method that returns a dable (`dcmp_ts`) to be modelled separately and have their forecasts combined to give forecasts on the original response variable.
* Added `combination_model()`, which allows any model to be combined with any other. This function accepts a function which describes how the models are combined (such as `combination_ensemble()`). A combination model can also be obtained by using mathematical operations on model definitions or estimated models.
* Added `null_model()`, which can be used as a empty model in a mable (`mdl_df`). This is most commonly used as a substitute for models which encountered an error, preventing the successfully estimated models from being lost.

### Evaluation
* Added `accuracy()`, which allows the accuracy of a model to be evaluated. This function can be used to summarise model performance on the training data (`accuracy.mdl_df()`, `accuracy.mdl_ts()`), or to evaluate the accuracy of forecasts over a test dataset (`accuracy.fbl_ts()`). Several accuracy measures are supported, including `point_accuracy_measures` (`ME`, `MSE`, `RMSE`, `MAE`, `MPE`, `MAPE`, `MASE`, `ACF1`), `interval_accuracy_measures` (`winkler_score`) and `distribution_accuracy_measures` (`percentile_score`). These accuracy functions can be used in conjunction with the rolling functions in the tsibble package (`stretch_tsibble()`, `slide_tsibble()`, `tile_tsibble()`) to computed time series cross-validated accuracy measures.
