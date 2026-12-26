# eirm 1.0.0

This version is a major update. It adds two-parameter models, a set of functions for the most common follow-up analyses, an interpretation of the parameters in terms of odds, and an entirely new Shiny app. The package now needs only lme4 and ggplot2.

## Changes that affect existing code

- With `difficulty = TRUE`, only item parameters change their sign, together with their z-values. Person parameters, such as the effect of gender, stay the same. Previously, all estimates changed their sign, but not their z-values.
- `plot()` returns a new person-item map made with ggplot2. It replaces the code that was adapted from the eRm package, and shows the mean and standard deviation of the abilities and the confidence intervals of the items. The steps of polytomous items appear in the same row, each with its own colour. Person covariates are no longer shown among the items. The map can be modified like any other ggplot, but no longer with functions from base graphics.
- `library(eirm)` attaches only lme4. If your code uses functions from blme, reshape2, or optimx, please load these packages yourself. The pipe `%>%` is no longer exported; use the pipe of R (`|>`) or load magrittr.
- `engine = "blme"` needs the blme package to be installed. The Shiny app needs shiny and bslib.
- The default optimizer is now `nloptwrap` instead of optimx. Estimates can differ in the third or fourth decimal. To get the previous results, install optimx and use `control = glmerControl(optimizer = "optimx", calc.derivs = FALSE, optCtrl = list(method = "nlminb", starttests = FALSE, kkt = FALSE))`.
- Partial credit models, estimated from the data of `polyreformat()`, now use the exact likelihood of the responses. Previous versions treated the comparisons of neighbouring categories as independent responses, which makes persons and steps look more similar than they are. Set `engine = "lme4"` to get the previous results. Models with several random effects still use this approximation.
- `marginalplot()` calculates the probabilities itself instead of using ggeffects. Numeric predictors that are not in the plot are held at their mean.
- The package no longer prints a message when it is loaded. Use `citation("eirm")` to see how to cite it.

## New features

- `eirm_interpret()` turns estimates into odds ratios with confidence intervals, shows how many percent the odds increase or decrease, highlights significant effects, and explains each parameter in a sentence. Its `plot()` method shows the odds ratios.
- `eirm()` estimates two-parameter (2PL) models with the new argument `discrimination`, either with one discrimination for each item or explained by item covariates.
- `eirm_zones()` draws a new figure for two-parameter models, the transition zone plot, which shows difficulty, discrimination, and persons on one scale.
- With polytomous data, `discrimination = "item"` gives the generalized partial credit model.
- The new `engine = "mml"` estimates models with one random effect for persons with marginal maximum likelihood and adaptive quadrature. It is more accurate than the Laplace approximation of lme4 and usually faster.
- `eirm(quick = TRUE)` gives fast, approximate results for exploring large data.
- `eirm_compare()` (and `anova()`) compares models and shows how much of the differences between items the covariates explain.
- `eirm_dif()` tests for differential item functioning.
- `eirm_ability()` returns ability estimates with standard errors and reliability.
- `eirm_items()` returns the easiness, difficulty, and discrimination of each item, and `eirm_icc()` plots item characteristic curves, item information, and test information.
- `eirm_fit()` calculates infit and outfit for items and persons.
- `eirm_hte()` estimates how treatment effects vary across items.
- `eirm_long()` turns wide data into long data and adds item covariates.
- `eirm_simulate()` simulates data.
- `polyreformat()` supports sequential coding and response trees with the new argument `coding`. The new argument `wide` does the same as `long.format` under a clearer name.
- Standard functions work directly with the results: `summary()`, `coef()`, `confint()`, `vcov()`, `logLik()`, `AIC()`, `BIC()`, `predict()`, `fitted()`, `residuals()`, and `simulate()`.
- `print()` marks significant parameters with stars.

## New Shiny app

- `eirmShiny()` opens a new app where users choose variables from menus, estimate and compare models, read the interpretation of each parameter, and download plots, a report, and the R code of the analysis. It builds on the original app by Huseyin Yildiz.

# eirm 0.5.1

## Results that may change

- `polyreformat()` no longer treats missing responses as an extra response category. Previously, missing values added a false `cat_NA` category in which every response in the highest category was scored as 0, and these rows entered the estimation. **Polytomous models estimated from data with missing responses should be re-run.** Results from data without missing responses do not change.
- `polyreformat()` now keeps the order of factor levels when it reshapes wide data (`long.format = TRUE`). Previously, categories were sorted alphabetically (e.g., high, low, medium). Items that list their levels in conflicting orders now give an error.
- `polyreformat()` drops response categories that do not occur in the data. Previously, an unused factor level between two observed categories led to incorrect coding.

## Bug fixes

- The Analyse tab in the Shiny app shows the model results again. Previously, it always stopped with "incorrect number of dimensions".
- The Shiny app accepts any name for the response variable (previously, only `r2`), reads `.xls` files, and explains what is missing or wrong in the input.
- `polyreformat()` works with two response categories, with tibbles, and with data that include columns called `variable` or `value`.
- `eirm()` accepts a formula object (not only a quoted formula) with `engine = "blme"`.
- `eirm()` stops if `engine` is neither "lme4" nor "blme". Previously, any other value was treated as "blme".
- `plot()` works for models with random slopes. In models with several random effects, the new `person` argument selects the one that represents persons.

## Other changes

- Automated tests were added.

# eirm 0.5

- A bug in the `polyreformat` function was fixed.
- A new citation for eirm was included.
- The `blme` package was linked with `eirm` for Maximum a posteriori estimation in a Bayesian setting. See the `engine` option in the `eirm` function.

# eirm 0.4

- A marginal effect plot was added. 

# eirm 0.3

- A Shiny app was added to run `eirm` with a GUI.
- The pipe operator (`%>%`) was added to the package. 
- Citation information was updated.

# eirm 0.2.0

- The package is now available on CRAN.
- The `polyreformat` function was fixed.
- Typos in the function descriptions were removed.
