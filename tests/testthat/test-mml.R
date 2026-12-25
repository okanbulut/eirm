rasch <- "r2 ~ -1 + item + (1|id)"
# Two-parameter models need more persons than the other tests
six <- droplevels(subset(VerbAgg, as.integer(item) <= 6))

test_that("the mml engine agrees with adaptive quadrature in lme4", {
  mod <- eirm("r2 ~ -1 + btype + Gender + (1|id)", data = small_verbagg, engine = "mml")
  ref <- lme4::glmer(r2 ~ -1 + btype + Gender + (1 | id), data = small_verbagg, family = binomial, nAGQ = 25)
  expect_equal(fixef(mod), lme4::fixef(ref), tolerance = 1e-3)
  expect_equal(unname(sqrt(diag(vcov(mod)))), unname(sqrt(diag(as.matrix(vcov(ref))))), tolerance = 1e-2)
  expect_equal(as.numeric(logLik(mod)), as.numeric(logLik(ref)), tolerance = 1e-5)
  expect_equal(person_sd(mod), unname(lme4::getME(ref, "theta")), tolerance = 1e-3)
  expect_equal(attr(logLik(mod), "df"), attr(logLik(ref), "df"))
  # Expected a posteriori estimates and conditional modes are different, but close
  expect_gt(cor(ranef(mod)$id[[1]], lme4::ranef(ref)$id[[1]]), 0.999)
})

test_that("the likelihood of a 2PL model is correct", {
  mod <- eirm(rasch, data = six, discrimination = "item")
  wide <- tapply(as.integer(six$r2) - 1, list(six$id, six$item), c)
  a <- mod$model$alpha
  d <- fixef(mod)
  person_likelihood <- apply(wide, 1, function(y) {
    stats::integrate(function(theta) vapply(theta, function(t) {
      prod(stats::dbinom(y, 1, stats::plogis(d + a * t))) * stats::dnorm(t)
    }, numeric(1)), -8, 8, rel.tol = 1e-8)$value
  })
  expect_equal(as.numeric(logLik(mod)), sum(log(person_likelihood)), tolerance = 1e-5)
  expect_equal(attr(logLik(mod), "df"), 12)
})

test_that("the gradient is correct, with weights, person covariates and discrimination covariates", {
  set.seed(1)
  X <- cbind(1, rnorm(60), rep(rnorm(12), each = 5))
  D <- cbind(1, rep(0:1, 30))
  objective <- mml_objective(X, rbinom(60, 1, 0.5), D, rep(1:12, each = 5), runif(60, 0.5, 2), rnorm(60, 0, 0.1),
                             c(FALSE, FALSE, TRUE), gauss_hermite(9), rnorm(12, 0, 0.3), runif(12, 0.5, 1))
  par <- c(0.2, -0.4, 0.3, 1.1, 0.4)
  numeric <- vapply(1:5, function(i) {
    step <- replace(numeric(5), i, 1e-5)
    (objective$fn(par + step) - objective$fn(par - step)) / 2e-5
  }, numeric(1))
  expect_equal(objective$gr(par), numeric, tolerance = 1e-6)
})

test_that("2PL estimates recover the parameters of simulated data", {
  set.seed(42)
  a <- rep(c(0.6, 1, 1.6, 2.2), 3)
  b <- seq(-1.5, 1.5, length.out = 12)
  d <- eirm_simulate(2500, 12, easiness = -a * b, discrimination = a, group.effect = 0.5)
  mod <- eirm("response ~ -1 + item + group + (1|person)", data = d, discrimination = "item")
  items <- eirm_items(mod, "item")
  expect_lt(max(abs(items$discrimination - a) / items$discrimination.se), 3.5)
  expect_lt(max(abs(items$difficulty - b) / items$difficulty.se), 3.5)
  expect_equal(fixef(mod)[["groupgroup2"]], 0.5, tolerance = 0.2)
  expect_gt(cor(eirm_ability(mod, covariates = TRUE)$ability, attr(d, "truth")$ability), 0.85)
})

test_that("a constant discrimination gives the one-parameter model", {
  f <- "r2 ~ -1 + item + Gender + (1|id)"
  one <- eirm(f, data = six, engine = "mml")
  same <- eirm(f, data = six, discrimination = ~ 1)
  expect_equal(as.numeric(logLik(one)), as.numeric(logLik(same)), tolerance = 1e-6)
  # The effect of a person covariate is on the scale of the latent trait
  expect_equal(fixef(same)[["GenderM"]] * same$model$alpha[[1]], fixef(one)[["GenderM"]], tolerance = 1e-2)
  expect_equal(predict(one), predict(same), tolerance = 1e-3)
})

test_that("discriminations can be explained by item covariates", {
  mod <- eirm(rasch, data = small_verbagg, discrimination = ~ btype)
  expect_equal(rownames(mod$discrimination), c("(Intercept)", "btypescold", "btypeshout"))
  expect_equal(length(unique(round(eirm_items(mod, "item")$discrimination, 8))), 3)
  expect_no_error(ggplot2::ggplot_build(marginalplot(mod, "item")))
})

test_that("predictions of 2PL models are the same for old data given as new data", {
  mod <- eirm("r2 ~ -1 + item + Gender + (1|id)", data = six, discrimination = "item")
  expect_equal(predict(mod, newdata = six), predict(mod), ignore_attr = TRUE)
  expect_equal(predict(mod, newdata = six, random = FALSE), predict(mod, random = FALSE), ignore_attr = TRUE)
  new <- transform(six[1:3, ], id = "somebody else")
  expect_equal(predict(mod, new), predict(mod, new, random = FALSE))
})

test_that("missing responses and unused levels do not matter", {
  gaps <- small_verbagg
  gaps$r2[seq(1, nrow(gaps), by = 7)] <- NA
  mod <- eirm(rasch, data = gaps, discrimination = "item")
  dropped <- eirm(rasch, data = gaps[!is.na(gaps$r2), ], discrimination = "item")
  expect_equal(mod$parameters, dropped$parameters)
  expect_equal(mod$discrimination, dropped$discrimination)
})

test_that("unsuitable models are explained", {
  expect_error(eirm("r2 ~ 1 + (1|item) + (1|id)", small_verbagg, engine = "mml"), "one random intercept")
  expect_error(eirm(rasch, small_verbagg, engine = "lme4", discrimination = "item"), "mml")
  expect_error(eirm(rasch, small_verbagg, discrimination = "nope"), "discrimination")
  expect_error(eirm("resp ~ -1 + item + (1|id)", small_verbagg, engine = "mml"), "two categories")
  expect_error(eirm("r2 ~ -1 + Gender + item + (1|id)", small_verbagg, discrimination = "item"), "before")
})
