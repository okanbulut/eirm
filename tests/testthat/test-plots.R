built <- function(p) ggplot2::ggplot_build(p)

test_that("person-item maps show items and persons on one scale", {
  mod <- eirm("r2 ~ -1 + btype + Gender + (1|id)", data = small_verbagg)
  p <- plot(mod)
  expect_s3_class(p, "ggplot")
  expect_no_error(built(p))

  # Person covariates are not items
  items <- map_locations(mod, difficulty = TRUE, item = NULL)
  expect_equal(items$label, c("btypecurse", "btypescold", "btypeshout"))
  expect_equal(items$location, -mod$parameters$Easiness[1:3])

  expect_no_error(built(plot(mod, difficulty = TRUE, sorted = FALSE, theta = rnorm(50), conf.int = NULL)))
  expect_no_error(built(plot(mod, theta = data.frame(theta = c(0, 0)))))
})

test_that("person-item maps can show the items behind the parameters", {
  mod <- eirm("r2 ~ -1 + btype + (1|id)", data = small_verbagg)
  items <- map_locations(mod, difficulty = FALSE, item = "item")
  expect_equal(nrow(items), 24)
  expect_equal(length(unique(round(items$location, 8))), 3)
  expect_no_error(built(plot(mod, item = "item")))
  expect_error(plot(mod, item = "nothing"), "nothing")
})

test_that("models with several random effects know who the persons are", {
  few <- droplevels(subset(small_verbagg, as.integer(id) <= 15))
  f <- "r2 ~ 1 + btype + (1|item) + (1|id)"
  expect_message(mod <- eirm(f, data = few), "'item' as the person")
  expect_equal(mod$person, "item")

  expect_no_message(mod <- eirm(f, data = few, person = "id"))
  ref <- lme4::ranef(mod$model)
  expect_equal(person_table(mod)$ability, ref$id[["(Intercept)"]])
  expect_equal(person_table(mod, "item")$ability, ref$item[["(Intercept)"]])
  expect_error(plot(mod, person = "nobody"), "person")

  # Item locations combine the covariates with the random item effects
  items <- eirm_items(mod)
  first <- few[match(items$item, few$item), ]
  expected <- predict(mod$model, first, re.form = ~ (1 | item))
  expect_equal(items$easiness, unname(expected))
})

test_that("person-item maps work with random slopes", {
  mod <- suppressWarnings(eirm("r2 ~ -1 + btype + (1 + mode|id)", data = small_verbagg))
  expect_equal(person_table(mod)$ability, lme4::ranef(mod$model)$id[["(Intercept)"]])
  expect_no_error(built(plot(mod)))

  mod <- suppressWarnings(eirm("r2 ~ -1 + btype + (0 + mode|id)", data = small_verbagg))
  expect_error(plot(mod), "random intercept")
  expect_no_error(built(plot(mod, theta = rnorm(50))))
})

test_that("marginal effects agree with predictions from lme4", {
  mod <- eirm("r2 ~ -1 + situ + btype + mode + Anger + (1|id)", data = small_verbagg)
  out <- marginal_effects(mod, c("situ", "btype"))
  grid <- data.frame(situ = out$x, btype = out$group, mode = "want", Anger = mean(small_verbagg$Anger))
  expect_equal(out$predicted, unname(predict(mod$model, grid, re.form = NA, type = "response")))
  expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))

  for (terms in list("situ", "Anger", c("Anger", "btype"), c("situ", "Anger"), c("situ", "btype", "mode"))) {
    expect_no_error(built(marginalplot(mod, predictors = terms)))
  }
  expect_error(marginalplot(mod, "nope"), "Available: situ, btype, mode, Anger")
  expect_error(marginalplot(mod, "id"), "Not a predictor")
})

test_that("marginal effects handle transformed predictors and interactions", {
  mod <- eirm(r2 ~ poly(Anger, 2) + btype * Gender + (1 | id), data = small_verbagg)
  out <- marginal_effects(mod, c("Anger", "Gender"))
  grid <- data.frame(Anger = out$x, Gender = out$group, btype = "curse")
  expect_equal(out$predicted, unname(predict(mod$model, grid, re.form = NA, type = "response")))
})
