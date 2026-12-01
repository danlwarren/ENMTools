ENMTools 2.x
============

ENMTools 2.0.0
--------------

### New features

- All models except Java Maxent are now fitted through tidymodels, using the new `enmtools.tidy()` function.  Any parsnip classification model can be used for species distribution modeling, and a tidymodels recipe can be passed in place of a formula.
- `type = "tidy"` for `identity.test()`, `background.test()`, `rangebreak.linear()`, `rangebreak.blob()`, `rangebreak.ribbon()`, `permutation.bias()`, and `enmtools.aoc()`, with new `model` and `model.args` arguments for passing a parsnip model specification.
- New `enmtools.maxnet()` for Maxnet models.
- `enmtools.hypervolume()` re-enabled.
- New `enmtools.tabpfn()` for TabPFN models, through Python.
- New `permutation.bias()` function for measuring error around the null expectation when transferring models.
- `enmtools.vip()` calculates permutation importance and SHAP values internally, using exact SHAP values for GLMs and GAMs, TreeSHAP for random forests, and kernelshap for other models.  It no longer depends on vip, pdp, or fastshap.
- `enmtools.dm()` now uses the DOMAIN algorithm described by Carpenter et al. (1993).  Use `dismo = TRUE` for dismo's implementation, as in earlier versions of ENMTools.
- `predict()` uses the clamping setting the model was fitted with.
- Plot titles name the type of model.
- New `n.cores` argument for `enmtools.calibrate()`.
- New `weights` argument for `enmtools.rf.ranger()`.

### Changes to default behavior

- Bioclim, DOMAIN, and hypervolume models are no longer clamped by default, since their suitability already declines outside the range of the presence points.  With `clamp = TRUE` they are clamped to the range of the presence points.  The hypothesis tests follow the same default.
- Bioclim, DOMAIN, and hypervolume models use a formula or recipe only to select variables.  Transformations, interactions, and recipe steps are ignored, with a warning.
- `enmtools.rf.ranger()` weights presences and background equally by default.  Use `weights = "none"` to reproduce earlier versions.
- `moses.list()` fits all models without weights, so that their AICs can be compared, and no longer accepts `weights` or `test.prop`.
- `enmtools.hypervolume()` uses all of the hypervolume's random points for prediction by default (`reduction.factor = 1`), so predictions are repeatable, and uses the hypervolume package's default for `samples.per.point`.
- Function and argument names use dot case throughout (e.g. `model.args`, `shap.method`).

### Removed

- The `step` argument to `enmtools.glm()` and `moses.list()`.  Stepwise model selection is no longer available.
- The `legacy` argument.

### Bug Fixes

- `enmtools.calibrate()` jitters tied predictions before recalibration, which previously failed for models such as Bioclim and ranger.
- `enmtools.calibrate()` no longer transforms probabilities twice for presence-background models.
- Presence-only models were trained on all points instead of presences only.
- `enmtools.rf.ranger()` used the randomForest engine.
- Arguments to `enmtools.gam()` were ignored.
- `weights` and `eval` were ignored by `enmtools.glm()`.
- `moses.list()` read AIC from the wrong component of the fitted model.
- Predictions from `predict()` with `clamp = FALSE` failed for several model types.

ENMTools 1.x
============

ENMTools 1.1.6
--------------

### Bug Fixes
- Fixing problem with supplyiing bias SpatRasters inline with modeling functions

ENMTools 1.1.5
--------------

### Bug Fixes
- Fixing error with previous upload

ENMTools 1.1.4
--------------

### Bug Fixes
- Minor adjustments to deal with new version of ggplot2

ENMTools 1.1.3
--------------

### Bug Fixes

- Fixes to background.buffer


ENMTools 1.1.2
--------------

### Bug Fixes

- Fixed clamping issue with identity test
- Fixes to raster.standardize


ENMTools 1.1.1
--------------

### Bug Fixes

- Updated Readme file
- Fixes to new maxent interface


ENMTools 1.1.0
--------------

### New features

- Updated the entire package to use terra instead of raster
- Numerous other bug fixes and behind-the-scenes improvements

ENMTools 1.0.7
--------------

### Bug Fixes

-   Fixed issues with background buffer when mask and points didn't overlap
-   Added citation for breadth measurements

ENMTools 1.0.5
--------------

### Bug Fixes

-   Permutations for background tests were selecting presences from both species' ranges, leading to incorrect values for hypothesis tests.  


ENMTools 1.0.4
--------------

### Bug Fixes

-   Raes and ter Steege-style tests were returning incorrect evaluate objects, although plots and p values were correct
-   test.prop = "block" wasn't working correctly

### Enhancements

-   Suppressing maxent startup messages by default
-   Added support for bias layers to modeling functions
-   Added check.env function to homogenize raster stacks so NAs propagate across layers


ENMTools 1.0.3
--------------

### Enhancements

-   Brought up to date for new **spatstat** changes
-   Removed **ppmlasso** until it is brought back on CRAN


ENMTools 1.0.2
--------------

### Enhancements

-   Added a new general-purpose function for making background layers from point data.  It can do both circular buffers and buffered convex hulls, and can return points, a polygon, or a raster.  Converted the existing background buffer functions to just call this one, and will eventually deprecate the single-application functions.
-   Added ability to select which corner you want for "block" validation.
-   Added a function called *multi.variogram* which takes a raster stack, builds a variogram for each layer, and then plots the gamma for each variable as a function of distance, scaled by the maximum gama for that variable.  This allows users to get some idea of the level of spatial autocorrelation in each predictor variable.

ENMTools 1.0.1
--------------

### Bug fixes

-   Minor update to fix an rgdal import that was making CRAN angry

ENMTools 1.0.1
--------------

### Bug fixes

-   Minor update to fix an rgdal import that was making CRAN angry

ENMTools 1.0.1
--------------

### Enhancements

-   Added variable importance tests via interface with the *vip* package
-   Added clamping for the *predict* functions, including plots of where
    clamping is happening
-   Added clamping for model construction functions, with a TRUE/FALSE
    switch defaulting to TRUE
-   Changed naming conventions for *predict* functions so that the
    suitability raster is in the $suitability slot, just as with
    modeling functions
-   Added progress bars for a lot of tests
-   Added “verbose” option for a lot of functions, defaulting to FALSE

### Bug fixes

-   Fixed interactive.plot generic and moved the function to its own
    file to make it easier to extend
-   Temporarily suppressing some warnings coming out of *leaflet* that
    are being produced by the recent *rgdal* changes
-   Fixed background sampling code to resample when necessary
-   Changed *enmtools.ranger* demo code to actually use *ranger* instead
    of *rf*
-   Fixed code for calculating p values for some of the hypothesis
    tests, the old code was getting wrong answers when there were
    repeated values

ENMTools 1.0.0
--------------

-   Initial CRAN release
