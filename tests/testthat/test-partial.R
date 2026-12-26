five <- droplevels(subset(VerbAgg, as.integer(item) <= 5))
five$resp[seq(1, nrow(five), by = 11)] <- NA
poly <- poly_long(five)
pcm <- "polyresponse ~ -1 + polyitem + Gender + (1|id)"

# The likelihood of the original responses, calculated without any code of the package
direct_loglik <- function(mod, discrimination, gender) {
  easiness <- fixef(mod)
  data <- five[!is.na(five$resp), ]
  sum(vapply(split(data, data$id, drop = TRUE), function(d) {
    log(stats::integrate(function(theta) vapply(theta, function(z) {
      stats::dnorm(z) * prod(vapply(seq_len(nrow(d)), function(j) {
        item <- as.character(d$item[j])
        trait <- z + gender * (d$Gender[j] == "M")
        steps <- discrimination[[item]] * trait + easiness[paste0("polyitem", item, c(".cat_perhaps", ".cat_yes"))]
        numerators <- exp(c(0, cumsum(steps)))
        numerators[as.integer(d$resp[j])] / sum(numerators)
      }, numeric(1)))
    }, numeric(1)), -8, 8, rel.tol = 1e-8)$value)
  }, numeric(1)))
}

test_that("the likelihood of partial credit models is exact", {
  expect_message(mod <- eirm(pcm, data = poly), "exactly")
  expect_equal(mod$engine, "mml")
  sd <- person_sd(mod)
  equal <- stats::setNames(rep(sd, 5), levels(five$item))
  expect_equal(as.numeric(logLik(mod)), direct_loglik(mod, equal, fixef(mod)[["GenderM"]] / sd), tolerance = 1e-5)
  expect_equal(nobs(mod), sum(!is.na(five$resp)))

  gpcm <- eirm(pcm, data = poly, discrimination = "item")
  expect_equal(as.numeric(logLik(gpcm)), direct_loglik(gpcm, gpcm$model$alpha, fixef(gpcm)[["GenderM"]]), tolerance = 1e-5)
  expect_equal(nrow(gpcm$discrimination), 5)
  expect_equal(eirm_compare(mod, gpcm)$Df[2], 4)
})

test_that("the gradient is correct for responses with several categories", {
  set.seed(3)
  X <- cbind(1, rnorm(90), rep(rep(rnorm(10), each = 3), 3))
  objective <- mml_objective(X, rep(0, 90), cbind(1, rnorm(90)), rep(rep(1:10, each = 3), 3), rep(runif(30, 0.5, 2), 3),
                             rnorm(90, 0, 0.1), c(FALSE, FALSE, TRUE), gauss_hermite(9), rnorm(10, 0, 0.3),
                             runif(10, 0.5, 1), partial = list(n = 3, category = sample(0:3, 30, TRUE)))
  par <- c(0.2, -0.4, 0.3, 1.1, 0.4)
  numeric <- vapply(1:5, function(i) {
    step <- replace(numeric(5), i, 1e-5)
    (objective$fn(par + step) - objective$fn(par - step)) / 2e-5
  }, numeric(1))
  expect_equal(objective$gr(par), numeric, tolerance = 1e-6)
})

test_that("partial credit models recover the parameters of simulated data", {
  skip_on_cran()
  set.seed(7)
  n <- 1500
  theta <- rnorm(n, 0, 1.2)
  steps <- cbind(seq(-1.5, 0.5, length.out = 8), seq(-0.5, 1.5, length.out = 8))
  wide <- as.data.frame(lapply(1:8, function(i) {
    numerators <- cbind(1, exp(theta - steps[i, 1]), exp(2 * theta - sum(steps[i, ])))
    rowSums(runif(n) > t(apply(numerators / rowSums(numerators), 1, cumsum))[, 1:2])
  }), col.names = paste0("i", 1:8))
  data <- polyreformat(cbind(id = 1:n, wide), id.var = "id", wide = TRUE)
  mod <- suppressMessages(eirm("polyresponse ~ -1 + polyitem + (1|id)", data = data))
  error <- (-mod$parameters$Easiness - as.vector(steps)) / mod$parameters[["S.E."]]
  expect_lt(max(abs(error)), 3.5)
  expect_equal(person_sd(mod), 1.2, tolerance = 0.07)
})

test_that("the order of the rows does not matter, but missing rows do", {
  mod <- eirm(pcm, data = poly, engine = "mml")
  set.seed(1)
  mixed <- eirm(pcm, data = poly[sample(nrow(poly)), ], engine = "mml")
  expect_equal(mixed$parameters, mod$parameters, tolerance = 1e-5)
  expect_warning(eirm(pcm, data = poly[!is.na(poly$polyresponse), ], engine = "mml"), "approximated")

  # Responses without complete predictors are dropped as a whole
  gap <- poly
  gap$Anger[5] <- NA
  mod <- eirm("polyresponse ~ -1 + polyitem + Anger + (1|id)", data = gap, engine = "mml")
  expect_equal(nobs(mod), sum(!is.na(five$resp)) - !is.na(five$resp[order(five$item)][5]))
})

test_that("the exact likelihood is only used where it applies", {
  sequential <- polyreformat(five, id.var = "id", coding = "sequential")
  expect_null(partial_credit(as.formula(pcm), sequential))
  expect_null(partial_credit(r2 ~ 1 + (1 | id), poly))
  expect_no_message(mod <- eirm(pcm, data = poly, quick = TRUE))
  expect_equal(mod$engine, "lme4")
  expect_equal(eirm(pcm, data = poly, engine = "lme4")$engine, "lme4")
  expect_message(eirm("polyresponse ~ 1 + polycategory + (1|item) + (1|id)", data = poly, person = "id"), "approximates")
})

test_that("methods use the original responses of partial credit models", {
  mod <- eirm(pcm, data = poly, engine = "mml")
  expect_equal(predict(mod, newdata = poly)[names(predict(mod))], predict(mod))

  fit <- eirm_fit(mod, item = "item")
  observed <- tapply(as.integer(five$resp) - 1, five$item, mean, na.rm = TRUE)
  expect_equal(fit$observed, as.vector(observed))
  # Shrunken abilities still reproduce the means closely
  expect_equal(fit$expected, fit$observed, tolerance = 0.05)
  expect_equal(sum(eirm_fit(mod, by = "person")$n), nobs(mod))
  expect_equal(nrow(eirm_fit(mod, item = "polyitem")), 10)

  # Models from lme4 have no exact likelihood, so their fit refers to the steps
  approximate <- eirm(pcm, data = poly, quick = TRUE)
  expect_equal(sum(eirm_fit(approximate, item = "item")$n), nobs(approximate))

  # Simulated data have the form of polyreformat() and can be analysed again
  sims <- simulate(mod, nsim = 2, seed = 1)
  expect_equal(dim(sims), c(2 * nobs(mod), 2))
  again <- poly
  again$polyresponse <- NA
  again[rownames(sims), "polyresponse"] <- sims$sim_1
  expect_false(is.null(partial_credit(as.formula(pcm), again)))
  expect_equal(nobs(eirm(pcm, data = again, engine = "mml")), nobs(mod))
})
