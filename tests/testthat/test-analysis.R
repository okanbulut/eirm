test_that("DIF is found where it was simulated", {
  set.seed(3)
  dif <- c(-1, rep(0, 14))
  d <- eirm_simulate(1000, 15, easiness = 0, group.effect = 0.5, dif = dif)
  out <- eirm_dif(d, "response", "item", "person", "group", anchor = sprintf("item%02d", 6:15))
  expect_equal(out$item[out$effect == "C"], "item01")
  # DIF is positive if the item is more difficult for the focal group
  expect_lt(abs(out$DIF[1] - 1) / out$S.E.[1], 3)
  expect_lt(out$p.adjusted[1], 0.001)
  expect_equal(sum(out$DIF[6:15]), 0, tolerance = 1e-8)
  expect_no_error(ggplot2::ggplot_build(plot(out)))
  expect_output(print(out), "significant")
})

test_that("DIF estimates do not depend on contrasts, covariates or the engine", {
  few <- droplevels(subset(small_verbagg, as.integer(item) <= 6))
  base <- eirm_dif(few, "r2", "item", "id", "Gender")
  sums <- few
  contrasts(sums$Gender) <- stats::contr.sum(2)
  expect_equal(eirm_dif(sums, "r2", "item", "id", "Gender")$DIF, base$DIF, tolerance = 1e-4)
  # The Laplace approximation of lme4 differs slightly from quadrature with this few items, and the last digits
  # depend on the platform. The difference must be negligible compared to the standard errors.
  laplace <- eirm_dif(few, "r2", "item", "id", "Gender", engine = "lme4")
  expect_lt(max(abs(laplace$DIF - base$DIF) / base$S.E.), 0.05)

  with_covariate <- eirm_dif(few, "r2", "item", "id", "Gender", covariates = "Anger")
  model <- attr(with_covariate, "model")
  interactions <- -fixef(model)[grep(":GenderM$", names(fixef(model)))]
  expect_length(interactions, 6)
  expect_equal(with_covariate$DIF, unname(interactions - mean(interactions)))
})

test_that("DIF works for several groups and explains wrong input", {
  few <- droplevels(subset(small_verbagg, as.integer(item) <= 4))
  few$third <- factor(c("a", "b", "c")[as.integer(few$id) %% 3 + 1])
  out <- eirm_dif(few, "r2", "item", "id", "third")
  expect_equal(nrow(out), 8)
  expect_equal(as.vector(tapply(out$DIF, out$group, sum)), c(0, 0), tolerance = 1e-8)
  expect_error(eirm_dif(few, "r2", "item", "id", "nope"), "nope")
  expect_error(eirm_dif(few, "r2", "item", "id", "third", anchor = "x"), "anchor")
})

test_that("ability estimates come with standard errors and reliability", {
  for (engine in c("lme4", "mml")) {
    mod <- eirm("r2 ~ -1 + btype + Gender + (1|id)", small_verbagg, engine = engine)
    out <- eirm_ability(mod)
    expect_equal(out$ability, ranef(mod)$id[["(Intercept)"]])
    expect_true(all(out$se > 0 & out$se < person_sd(mod) + 0.01))
    expect_true(attr(out, "reliability") > 0.7 && attr(out, "reliability") < 1)

    total <- eirm_ability(mod, covariates = TRUE)
    male <- small_verbagg$Gender[match(out$person, small_verbagg$id)] == "M"
    expect_equal(total$ability - out$ability, ifelse(male, fixef(mod)[["GenderM"]], 0))
    expect_output(print(out), "reliability")
  }
})

test_that("item tables and curves follow from the parameters", {
  mod <- eirm("r2 ~ -1 + btype + Gender + (1|id)", small_verbagg)
  items <- eirm_items(mod)
  expect_equal(as.character(items$item), c("curse", "scold", "shout"))
  expect_equal(items$easiness, unname(fixef(mod)[1:3]))
  expect_equal(items$easiness.se, mod$parameters[["S.E."]][1:3])
  expect_equal(sum(items$n), nobs(mod))

  for (type in c("icc", "information", "test")) {
    expect_no_error(ggplot2::ggplot_build(eirm_icc(mod, item = "item", type = type)))
  }
  expect_no_error(ggplot2::ggplot_build(eirm_icc(mod, items = "curse")))
  expect_error(eirm_icc(mod, items = "nope"), "nope")
})

test_that("fit statistics are close to 1 for data that fit and high for a bad item", {
  set.seed(5)
  d <- eirm_simulate(800, 12, sd = 1.5, discrimination = c(0, rep(1, 11)))
  mod <- eirm("response ~ -1 + item + (1|person)", d, engine = "mml")
  fit <- eirm_fit(mod, item = "item")
  expect_equal(which.max(fit$outfit), 1)
  expect_gt(fit$infit[1], 1.2)
  expect_true(all(abs(fit$infit[-1] - 1) < 0.2))
  expect_equal(fit$observed, fit$expected, tolerance = 0.05)
  expect_no_error(ggplot2::ggplot_build(plot(fit)))

  persons <- eirm_fit(mod, by = "person")
  expect_equal(nrow(persons), 800)
  expect_no_error(ggplot2::ggplot_build(plot(persons)))
  expect_output(print(fit), "outside")
  expect_error(eirm_fit(mod), "item")
})

test_that("treatment effects that vary across items are detected", {
  set.seed(9)
  effect <- rep(c(-0.6, 0.6), 6)
  d <- eirm_simulate(500, 12, group.effect = 0.4, dif = effect)
  out <- eirm_hte(d, "response", "item", "person", "group")
  expect_equal(out$average[["estimate"]], 0.4, tolerance = 0.6)
  expect_true(out$sd > 0.3 && out$sd < 1)
  expect_lt(out$test[["p.value"]], 0.001)
  expect_gt(cor(out$items$effect, effect), 0.9)
  expect_no_error(ggplot2::ggplot_build(plot(out)))
  expect_output(print(out), "prediction interval")
})

test_that("simulated data have the requested structure", {
  set.seed(1)
  types <- data.frame(type = rep(c("text", "visual"), each = 3))
  d <- eirm_simulate(50, 6, item.data = types, item.effects = 2, missing = 0.1)
  expect_equal(names(d), c("person", "item", "response", "type"))
  expect_equal(nrow(d), 300)
  expect_true(anyNA(d$response))
  expect_equal(attr(d, "truth")$items$easiness, c(0, 0, 0, 2, 2, 2))
  expect_error(eirm_simulate(10, 5, easiness = 1:2), "easiness")
  expect_error(eirm_simulate(10, 6, item.data = types), "item.effects")
})
