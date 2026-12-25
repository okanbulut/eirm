test_that("person-item maps draw for a simple model", {
  mod <- eirm("r2 ~ -1 + btype + (1|id)", data = small_verbagg)
  expect_silent(with_null_device(plot(mod)))
  expect_silent(with_null_device(plot(mod, difficulty = TRUE, sorted = FALSE)))
  expect_silent(with_null_device(plot(mod, theta = rnorm(50))))
})

test_that("person-item maps can be told which random effect holds the persons", {
  few <- droplevels(subset(small_verbagg, as.integer(id) <= 15))
  mod <- suppressWarnings(eirm("r2 ~ 1 + btype + (1|item) + (1|id)", data = few))
  ref <- lme4::ranef(mod$model)

  expect_silent(theta <- person_theta(mod$model, person = "id"))
  expect_equal(theta, ref$id[["(Intercept)"]])
  expect_message(theta <- person_theta(mod$model), "person")
  expect_equal(theta, ref$item[["(Intercept)"]])
  expect_silent(with_null_device(plot(mod, person = "id")))
  expect_error(with_null_device(plot(mod, person = "nobody")), "person")
})

test_that("person-item maps work with random slopes", {
  mod <- suppressWarnings(eirm("r2 ~ -1 + btype + (1 + mode|id)", data = small_verbagg))
  expect_equal(person_theta(mod$model), lme4::ranef(mod$model)$id[["(Intercept)"]])
  expect_silent(with_null_device(plot(mod)))
})

test_that("person-item maps explain a missing random intercept", {
  mod <- suppressWarnings(eirm("r2 ~ -1 + btype + (0 + mode|id)", data = small_verbagg))
  expect_error(with_null_device(plot(mod)), "random intercept")
  expect_silent(with_null_device(plot(mod, theta = rnorm(50))))
})

test_that("marginal plots are built for one to three predictors", {
  mod <- eirm("r2 ~ -1 + situ + btype + mode + (1|id)", data = small_verbagg)
  for (terms in list("situ", c("situ", "btype"), c("situ", "btype", "mode"))) {
    expect_s3_class(suppressWarnings(marginalplot(mod, predictors = terms)), "ggplot")
  }
})
