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
