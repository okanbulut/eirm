---
title: Explanatory item response modeling in R
---

::: {.hero}
::: {.hero-text}

<img src="logo.svg" class="hero-logo" alt="eirm logo">

## Understand items and test takers {.headline}

eirm estimates explanatory item response models in R. It shows why some items are harder and why some test takers do better, and tells you what the results mean in plain language.

```r
remotes::install_github("okanbulut/eirm")
```

[Version 1.0.0 is on GitHub now and will follow on CRAN. `install.packages("eirm")` may still give you the previous version.]{.install-note}

[Get started](articles/dich_vignette.html){.btn .btn-primary} [See all functions](reference/index.html){.btn .btn-outline-primary}

:::
::: {.hero-figure}

<video class="tour" src="eirm-video.mp4" controls muted playsinline preload="none" width="1920" height="1080" poster="eirm-video-poster.jpg" aria-label="Animated tour of the eirm package, 83 seconds, no sound" aria-describedby="tour-text"> <a href="eirm-video.mp4">Watch the video</a> </video>

[The video asks what makes items harder and why some people score higher, then answers with real data. 83 seconds, no sound.]{#tour-text}

:::
:::

## From a formula to an answer

Do people find it easier to say that they *want* to react aggressively than that they *would do* it? Describe the items and persons in a formula, and read the answer.

::: {.example}
::: {.example-code}
```r
library(eirm)
data("VerbAgg")

model <- eirm(
  r2 ~ -1 + btype + situ + mode + Gender + (1 | id),
  data = VerbAgg
)

eirm_interpret(model, outcome = "an aggressive response")
```
:::

::: {.effects}
::: {.effect .down}
**−49%** [Doing instead of wanting]{.name} [The odds of an aggressive response are 49% lower.]{.what}
:::
::: {.effect .down}
**−64%** [Own fault instead of others' fault]{.name} [The odds are 64% lower.]{.what}
:::
::: {.effect .none}
**+35%** [Men compared with women]{.name} [The difference is not statistically significant.]{.what}
:::
:::
:::

## Items and test takers on one scale

::: {.zones}
<img src="reference/figures/README-transition-zones-1.png" alt="Transition zone plot of 24 verbal aggression items. The ability distribution is at the top, and each item is a bar whose position shows its difficulty and whose length shows its discrimination.">

::: {.zones-text}
The transition zone plot shows difficulty, discrimination, and persons together. Each bar covers the part of the scale where the probability of a response rises from 25% to 75%, so shorter bars mean a higher discrimination.

```r
model_2pl <- eirm(
  r2 ~ -1 + item + (1 | id),
  data = VerbAgg,
  discrimination = "item"
)

eirm_zones(model_2pl)
```

[Read the guide](articles/zones_vignette.html){.btn .btn-outline-primary}
:::
:::

## What you can do

| | |
|---|---|
| Prepare wide or polytomous data | [`eirm_long()`](reference/eirm_long.html) [`polyreformat()`](reference/polyreformat.html) |
| Estimate Rasch, explanatory, partial credit, and 2PL models | [`eirm()`](reference/eirm.html) |
| Read parameters as odds ratios and percent changes | [`eirm_interpret()`](reference/eirm_interpret.html) |
| See persons and items on one scale | [`plot()`](reference/plot.eirm.html) [`eirm_zones()`](reference/eirm_zones.html) |
| Compare models and explain item differences | [`eirm_compare()`](reference/eirm_compare.html) |
| Check item fit and test for DIF | [`eirm_fit()`](reference/eirm_fit.html) [`eirm_dif()`](reference/eirm_dif.html) |
| Estimate abilities and their reliability | [`eirm_ability()`](reference/eirm_ability.html) |
| Study treatment effects that vary across items | [`eirm_hte()`](reference/eirm_hte.html) |

::: {.app}
::: {.app-text}
## No programming needed

The Shiny app does the same analyses from menus, and gives you the plots, a report, and the R code.

```r
eirmShiny()
```

This is a new version of the app. Huseyin Yildiz developed the original one.
:::
<img src="reference/figures/eirm-app.png" alt="The interpretation page of the eirm app">
:::

## Cite eirm

Bulut, O., Gorgun, G., & Yildirim-Erbasli, S. N. (2021). Estimating explanatory extensions of dichotomous and polytomous Rasch models: The eirm package in R. *Psych, 3*(3), 308–321. <https://doi.org/10.3390/psych3030023>
