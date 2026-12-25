f_string <- "r2 ~ -1 + btype + (1|id)"
f_object <- r2 ~ -1 + btype + (1 | id)

test_that("eirm matches a direct glmer fit", {
  mod <- eirm(f_string, data = small_verbagg)
  ref <- lme4::glmer(f_object, data = small_verbagg, family = binomial)

  expect_s3_class(mod, "eirm")
  expect_named(mod, c("eirm_formula", "engine", "parameters", "persons", "model"))
  expect_equal(names(mod$parameters), c("Easiness", "S.E.", "z-value", "p-value"))
  expect_equal(lme4::fixef(mod$model), lme4::fixef(ref), tolerance = 1e-3)
  expect_equal(mod$parameters$Easiness, unname(lme4::fixef(mod$model)))
})

test_that("both engines accept a string or a formula, with or without weights", {
  w <- rep(1:2, length.out = nrow(small_verbagg))
  for (engine in c("lme4", "blme")) {
    expect_equal(eirm(f_object, data = small_verbagg, engine = engine)$parameters,
                 eirm(f_string, data = small_verbagg, engine = engine)$parameters)

    weighted <- eirm(f_object, data = small_verbagg, engine = engine, weights = w)
    expect_equal(weighted$parameters,
                 eirm(f_string, data = small_verbagg, engine = engine, weights = w)$parameters)
    expect_equal(unname(weights(weighted$model)), w)
  }
})

test_that("variables next to a formula object are still found", {
  fit <- function() {
    half <- small_verbagg$Anger / 2
    eirm(r2 ~ 1 + half + (1 | id), data = small_verbagg)
  }
  expect_true("half" %in% rownames(fit()$parameters))
})

test_that("an unknown engine is an error", {
  expect_error(eirm(f_string, data = small_verbagg, engine = "lm4"), "engine")
})

test_that("printing reports the parameters", {
  mod <- eirm(f_string, data = small_verbagg)
  expect_output(print(mod), "Number of persons: 80")
  expect_output(print(mod), "Easiness")
  expect_output(print(mod, difficulty = TRUE), "Difficulty")
})
