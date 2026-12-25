f <- "r2 ~ -1 + btype + Gender + (1|id)"
models <- list(lme4 = eirm(f, small_verbagg), mml = eirm(f, small_verbagg, engine = "mml"),
               two = eirm(f, small_verbagg, discrimination = "btype"))

test_that("standard methods work for every engine", {
  for (mod in models) {
    n <- nrow(small_verbagg)
    expect_length(coef(mod), 4)
    expect_equal(dim(vcov(mod)), c(4, 4))
    expect_equal(nobs(mod), n)
    expect_equal(AIC(mod), -2 * as.numeric(logLik(mod)) + 2 * attr(logLik(mod), "df"))
    expect_equal(nrow(ranef(mod)$id), 80)
    expect_length(fitted(mod), n)
    expect_true(all(fitted(mod) > 0 & fitted(mod) < 1))
    expect_equal(unname(plogis(predict(mod, type = "link"))), unname(fitted(mod)))
    expect_equal(mean(residuals(mod)), 0, tolerance = 0.02)
    expect_output(print(summary(mod)), "AIC")
    expect_output(print(mod, difficulty = TRUE), "Difficulty")

    interval <- confint(mod, difficulty = TRUE)
    expect_true(all(interval[, 1] < interval[, 2]))
    expect_equal(rowMeans(interval), coef(mod, difficulty = TRUE))

    simulated <- simulate(mod, nsim = 2, seed = 1)
    expect_equal(dim(simulated), c(n, 2))
    expect_true(all(unlist(simulated) %in% 0:1))
    expect_equal(mean(simulated[[1]]), mean(observed(mod)), tolerance = 0.15)
  }
})

test_that("models can be compared", {
  small <- eirm("r2 ~ 1 + (1|id)", small_verbagg)
  out <- eirm_compare(models$lme4, null = small)
  expect_equal(rownames(out), c("null", "models$lme4"))
  ref <- anova(small$model, models$lme4$model)
  expect_equal(out$Chisq[2], ref$Chisq[2])
  expect_equal(out$p.value[2], ref[["Pr(>Chisq)"]][2])
  expect_equal(anova(models$lme4, small)$AIC, out$AIC)
  expect_output(print(out), "Model comparison")

  expect_warning(eirm_compare(models$lme4, models$mml), "engines")
  expect_error(eirm_compare(small), "two")
  expect_error(eirm_compare(small, eirm("r2 ~ 1 + (1|id)", small_verbagg[-1, ])), "same responses")
})

test_that("comparisons show how well covariates explain the items", {
  rasch <- eirm("r2 ~ -1 + item + (1|id)", small_verbagg, engine = "mml")
  lltm <- eirm("r2 ~ -1 + btype + situ + mode + (1|id)", small_verbagg, engine = "mml")
  null <- eirm("r2 ~ 1 + (1|id)", small_verbagg, engine = "mml")
  out <- eirm_compare(rasch, lltm, null, item = "item")
  expect_equal(out["rasch", "R2.items"], 1)
  expect_equal(out["null", "R2.items"], 0)
  expect_true(out["lltm", "R2.items"] > 0.5 && out["lltm", "R2.items"] < 1)
})
