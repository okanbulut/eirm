
<!-- README.md is generated from README.Rmd. Please edit that file -->

# eirm: Explanatory Item Response Modeling <img src="man/figures/logo.png" align="right" width="120" alt="eirm logo" />

[![R build
status](https://github.com/okanbulut/eirm/workflows/R-CMD-check/badge.svg)](https://github.com/okanbulut/eirm/actions)
[![](https://www.r-pkg.org/badges/version/eirm?color=orange)](https://cran.r-project.org/package=eirm)
[![](https://img.shields.io/badge/devel%20version-1.0.0-yellow.svg)](https://github.com/okanbulut/eirm)
[![](http://cranlogs.r-pkg.org/badges/grand-total/eirm?color=blue)](https://cran.r-project.org/package=eirm)
[![](http://cranlogs.r-pkg.org/badges/eirm)](https://cranlogs.r-pkg.org/)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.4556285.svg)](https://doi.org/10.5281/zenodo.4556285)
[![Rbadge](https://img.shields.io/badge/Build%20with-♥%20and%20R-red)](https://github.com/okanbulut/eirm)

The `eirm` package provides a simple and easy-to-use set of tools for
preparing data, estimating **explanatory** item response theory (IRT)
models, interpreting the results, and visualizing them. Models are
estimated as generalized linear mixed models with the `lme4` package, or
with the package’s own marginal maximum likelihood engine, which also
estimates two-parameter (2PL) models.

| What you want to do                              | Function                                                 |
|--------------------------------------------------|----------------------------------------------------------|
| Prepare wide or polytomous data                  | `eirm_long()`, `polyreformat()`                          |
| Estimate a model                                 | `eirm()`                                                 |
| Understand the parameters as odds                | `eirm_interpret()`                                       |
| Plot persons, items, and predicted probabilities | `plot()`, `eirm_zones()`, `marginalplot()`, `eirm_icc()` |
| Compare models                                   | `eirm_compare()`                                         |
| Check items and test for DIF                     | `eirm_fit()`, `eirm_dif()`                               |
| Estimate abilities                               | `eirm_ability()`                                         |
| Study treatment effects that vary across items   | `eirm_hte()`                                             |
| Do all of this without programming               | `eirmShiny()`                                            |

### Installing `eirm`

The latest version on CRAN can be installed by:

``` r
install.packages("eirm")
```

The development version can be installed by:

``` r
devtools::install_github(repo = "okanbulut/eirm")
```

### Citing `eirm`

To cite `eirm` in your work, please use the following APA-style
citation:

> Bulut, O. (2026). *eirm: Explanatory item response modeling for
> dichotomous and polytomous item responses*, R package version 1.0.0.
> doi: 10.5281/zenodo.4556285 Available from
> <https://CRAN.R-project.org/package=eirm>.

> Bulut, O., Gorgun, G., & Yildirim-Erbasli, S. N. (2021). Estimating
> explanatory extensions of dichotomous and polytomous Rasch models: The
> eirm package in R. *Psych, 3*(3), 308-321. <doi:10.3390/psych3030023>

You can also use `print(citation("eirm"), bibtex = TRUE)` to view the
citations in BibTeX format.

------------------------------------------------------------------------

### Shiny app

`eirmShiny()` opens an app where you can choose variables from menus,
estimate and compare models, read what each parameter means, and
download plots, a report, and the R code of your analysis:

``` r
install.packages(c("shiny", "bslib"))
eirmShiny()
```

![](man/figures/eirm-app.png)

This is a new version of the app. The original app was developed by
Huseyin Yildiz.

------------------------------------------------------------------------

### Examples

Please visit <https://okanbulut.github.io/eirm> for documentation and
vignettes. For questions about the functionality, you may either contact
me via email or also file an issue.

The following example uses the verbal aggression data set (see
`?VerbAgg` for further details), where 316 persons answered whether they
would react aggressively in 24 situations.

``` r
data("VerbAgg")
head(VerbAgg)
#>   Anger Gender        item    resp id btype  situ mode r2
#> 1    20      M S1WantCurse      no  1 curse other want  N
#> 2    11      M S1WantCurse      no  2 curse other want  N
#> 3    17      F S1WantCurse perhaps  3 curse other want  Y
#> 4    21      F S1WantCurse perhaps  4 curse other want  Y
#> 5    17      F S1WantCurse perhaps  5 curse other want  Y
#> 6    21      F S1WantCurse     yes  6 curse other want  Y
```

A model is defined with a regression-like formula:

``` r
mod1 <- eirm(formula = "r2 ~ -1 + situ + btype + mode + (1|id)", data = VerbAgg)
print(mod1)
#> EIRM formula: "r2 ~ -1 + situ + btype + mode + (1|id)" 
#> 
#> Number of persons: 316 
#> 
#> Number of observations: 7584 
#> 
#> Number of predictors: 5 
#> 
#> Parameter Estimates:
#> 
#>              Easiness       S.E.    z-value       p-value    
#> situother   1.7437117 0.10145108  17.187709  3.282502e-66 ***
#> situself    0.7158266 0.09775397   7.322737  2.429633e-13 ***
#> btypescold -1.0551542 0.06803577 -15.508815  3.024106e-54 ***
#> btypeshout -2.0421901 0.07292873 -28.002547 1.512813e-172 ***
#> modedo     -0.6715854 0.05621054 -11.947676  6.676611e-33 ***
#> 
#> Note: The estimated parameters above represent 'easiness'.
#> Significance: *** p < 0.001, ** p < 0.01, * p < 0.05
#> Use difficulty = TRUE to get difficulty parameters, and eirm_interpret() to see odds ratios.
```

In the formula,

- `r2` is the variable for dichotomous item responses
- `-1` removes the intercept from the model, so that the first predictor
  has a parameter for each of its categories
- `situ`, `btype`, and `mode` are item covariates that explain why some
  items are easier than others. With `item` instead, each item would
  have its own parameter, as in the Rasch model.
- `(1|id)` refers to the random effects for persons represented by the
  `id` column in the data set.

By default, `eirm` returns **easiness** parameters: positive values make
a response more likely. Use `print(mod1, difficulty = TRUE)` to see
difficulty parameters instead.

`eirm_interpret` explains the parameters in terms of odds:

``` r
eirm_interpret(mod1, outcome = "an aggressive response")
#> Interpretation of the parameters
#> 
#>             Logit exp(Logit)         95% CI Change p-value        Meaning
#> situother   1.744      5.719 [4.687, 6.977]         <0.001 ***       odds
#> situself    0.716      2.046 [1.689, 2.478]         <0.001 ***       odds
#> btypescold -1.055      0.348 [0.305, 0.398]   -65%  <0.001 *** odds ratio
#> btypeshout -2.042      0.130 [0.112, 0.150]   -87%  <0.001 *** odds ratio
#> modedo     -0.672      0.511 [0.458, 0.570]   -49%  <0.001 *** odds ratio
#> 
#> Significance: *** p < 0.001, ** p < 0.01, * p < 0.05
#> 
#> - For situ = other, the odds of an aggressive response are 5.72 for a person of average ability,
#>   a probability of 85%.
#> - For situ = self, the odds of an aggressive response are 2.05 for a person of average ability, a
#>   probability of 67%.
#> - btype = scold: the odds of an aggressive response are 65% lower compared with curse, which
#>   makes items more difficult.
#> - btype = shout: the odds of an aggressive response are 87% lower compared with curse, which
#>   makes items more difficult.
#> - mode = do: the odds of an aggressive response are 49% lower compared with want, which makes
#>   items more difficult.
```

The person-item map shows persons and items on the same scale. The dots
are the difficulties of the items, and the lines are their 95%
confidence intervals:

``` r
plot(mod1, difficulty = TRUE, item = "item", latdim = "Verbal Aggression")
```

<img src="man/figures/README-person-item-map-1.png" width="100%" />

In a two-parameter model, items also differ in their discrimination. The
transition zone plot shows difficulty, discrimination, and persons
together. Each bar covers the part of the scale where the probability of
a response rises from 25% to 75%, so shorter bars mean a higher
discrimination:

``` r
mod2 <- eirm(formula = "r2 ~ -1 + item + (1|id)", data = VerbAgg, discrimination = "item")
eirm_zones(mod2, latdim = "Verbal Aggression")
```

<img src="man/figures/README-transition-zones-1.png" width="100%" />

The vignettes show more examples:

1.  [Estimating dichotomous explanatory IRT
    models](https://okanbulut.github.io/eirm/articles/dich_vignette.html)
    with binary data (e.g., 0 = Wrong, 1 = Right)
2.  [Estimating polytomous explanatory IRT
    models](https://okanbulut.github.io/eirm/articles/poly_vignette.html)
    with ordinal data (e.g., 1 = No, 2 = Maybe, 3 = Yes)
3.  Interpreting models, estimating 2PL models, comparing models, and
    testing for DIF: `vignette("analysis_vignette", package = "eirm")`
4.  Reading and customizing the transition zone plot:
    `vignette("zones_vignette", package = "eirm")`
