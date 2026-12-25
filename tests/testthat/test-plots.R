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

test_that("transition zones end where the model reaches the probabilities", {
  mod <- eirm("r2 ~ -1 + item + Gender + (1|id)", data = VerbAgg, discrimination = "item")
  p <- eirm_zones(mod)
  expect_no_error(built(p))
  zones <- p$data
  items <- eirm_items(mod)
  row <- match(zones$item, items$item)
  expect_equal(plogis(items$easiness[row] + items$discrimination[row] * zones$lower), rep(0.25, 24))
  expect_equal(plogis(items$easiness[row] + items$discrimination[row] * zones$upper), rep(0.75, 24))
  expect_equal(order(zones$width), order(-zones$discrimination))
  expect_false(is.unsorted(zones$difficulty))

  # The labels follow the model and the cutoffs
  text <- function(p) unlist(lapply(built(p)$data, function(layer) layer$label))
  ability <- eirm_ability(mod, covariates = TRUE)$ability
  expect_true(paste("Mean =", two_digits(mean(ability))) %in% text(p))
  expect_true(paste0("+1 SD\n(", two_digits(sd(ability)), ")") %in% text(p))
  expect_equal(p$labels$x, "Latent Trait")
  expect_match(eirm_zones(mod, prob = c(0.1, 0.9))$labels$subtitle, "from 10% to 90%")
  expect_equal(two_digits(-0.001), "0.00")

  # Persons inside a zone have predicted probabilities between its ends, including their covariates
  probability <- predict(mod)
  inside <- tapply(probability >= 0.25 & probability <= 0.75, VerbAgg$item, mean)
  expect_equal(zones$persons, as.vector(inside[as.character(zones$item)]))
})

test_that("transition zones work for other models and options", {
  mod <- eirm("r2 ~ -1 + btype + (1|id)", data = small_verbagg)
  p <- eirm_zones(mod, prob = c(0.8, 0.2), sorted = FALSE, labels = FALSE)
  expect_no_error(built(p))
  expect_equal(p$data$width, rep(2 * qlogis(0.8), 3))
  expect_equal(nrow(eirm_zones(mod, item = "item")$data), 24)
  expect_error(eirm_zones(mod, prob = 0.5), "two different")

  # The whole scale adds a layer, but the zones stay the same
  full <- eirm_zones(mod, full = TRUE)
  expect_no_error(built(full))
  expect_equal(full$data, eirm_zones(mod)$data)

  items <- data.frame(item = c("a", "b"), difficulty = 0, difficulty.se = 0.1, discrimination = c(1, -1), discrimination.se = 0.1)
  zones <- zone_table(items, 0, c(0.25, 0.75))
  expect_true(all(zones$lower < zones$upper))
  items$discrimination <- c(1, 0)
  expect_error(zone_table(items, 0, c(0.25, 0.75)), "b")
})
