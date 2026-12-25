f_string <- "r2 ~ -1 + btype + (1|id)"
f_object <- r2 ~ -1 + btype + (1 | id)

test_that("eirm matches a direct glmer fit", {
  mod <- eirm(f_string, data = small_verbagg)
  ref <- lme4::glmer(f_object, data = small_verbagg, family = binomial)

  expect_s3_class(mod, "eirm")
  expect_equal(names(mod)[1:5], c("eirm_formula", "engine", "parameters", "persons", "model"))
  expect_equal(names(mod$parameters), c("Easiness", "S.E.", "z-value", "p-value"))
  expect_equal(lme4::fixef(mod$model), lme4::fixef(ref), tolerance = 1e-3)
  expect_equal(mod$parameters$Easiness, unname(lme4::fixef(mod$model)))
})

test_that("both engines accept a string or a formula, with or without weights", {
  w <- rep(1:2, length.out = nrow(small_verbagg))
  for (engine in c("lme4", if (requireNamespace("blme", quietly = TRUE)) "blme", "mml")) {
    expect_equal(eirm(f_object, data = small_verbagg, engine = engine)$parameters,
                 eirm(f_string, data = small_verbagg, engine = engine)$parameters)

    weighted <- eirm(f_object, data = small_verbagg, engine = engine, weights = w)
    expect_equal(weighted$parameters,
                 eirm(f_string, data = small_verbagg, engine = engine, weights = w)$parameters)
    expect_false(isTRUE(all.equal(weighted$parameters, eirm(f_string, data = small_verbagg, engine = engine)$parameters)))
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

test_that("difficulty changes the sign of item parameters only", {
  mod <- eirm("r2 ~ -1 + btype + Gender + Anger + (1|id)", data = small_verbagg)
  expect_equal(unname(mod$type), c("item", "item", "item", "person", "person"))

  easy <- parameter_table(mod)
  hard <- parameter_table(mod, difficulty = TRUE)
  sign <- c(-1, -1, -1, 1, 1)
  expect_equal(hard$Difficulty, sign * easy$Easiness)
  expect_equal(hard[["z-value"]], sign * easy[["z-value"]])
  expect_equal(hard[["p-value"]], easy[["p-value"]])
  expect_equal(unname(coef(mod, difficulty = TRUE)), hard$Difficulty)
  expect_output(print(mod, difficulty = TRUE), "GenderM, Anger")

  # An interaction between items and persons describes items
  dif <- eirm("r2 ~ 1 + btype * Gender + (1|id)", data = small_verbagg)
  expect_equal(names(dif$type)[dif$type == "person"], "GenderM")
})

test_that("a person factor that absorbs the intercept is pointed out", {
  mod <- eirm("r2 ~ -1 + Gender + btype + (1|id)", data = small_verbagg)
  expect_output(print(mod, difficulty = TRUE), "overall level of the items")
  expect_false(intercept_in_persons(eirm("r2 ~ -1 + btype + Gender + (1|id)", data = small_verbagg)))
})

test_that("the quick approximation is close", {
  expect_equal(fixef(eirm(f_string, small_verbagg, quick = TRUE)), fixef(eirm(f_string, small_verbagg)),
               tolerance = 0.1)
})

test_that("loading the package only attaches lme4", {
  depends <- utils::packageDescription("eirm")$Depends
  expect_false(grepl("reshape2|optimx|blme", depends))
})
