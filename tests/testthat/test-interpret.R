test_that("estimates are turned into odds with the right meaning", {
  mod <- eirm("r2 ~ -1 + btype + situ * Gender + Anger + (1|id)", small_verbagg)
  out <- eirm_interpret(mod)
  expect_equal(out$meaning, c(rep("odds", 3), rep("odds ratio", 3), "ratio of odds ratios"))
  expect_equal(out$odds, exp(unname(fixef(mod))))
  expect_equal(log(c(out$conf.low[4], out$conf.high[4])), unname(confint(mod)[4, ]))
  expect_equal(out$change[4], 100 * (out$odds[4] - 1))
  expect_equal(out$probability[1], plogis(fixef(mod)[[1]]))
  expect_equal(out$significant, mod$parameters[["p-value"]] < 0.05)
  expect_match(out$interpretation[4], "situ = self: .* lower compared with other, which makes items more difficult")
  expect_match(out$interpretation[1], "btype = curse")
  expect_match(out$interpretation[out$parameter == "Anger"], "one unit")
  expect_output(print(out), "exp\\(Logit\\)")
  expect_no_error(ggplot2::ggplot_build(plot(out)))
})

test_that("the wording follows size, direction and significance", {
  row <- data.frame(meaning = "odds ratio", type = "person", logit = log(2.5), odds = 2.5, change = 150, significant = TRUE)
  expect_equal(describe_effect(row, "g = b", "a", "success"), "g = b: the odds of success are 2.50 times as high compared with a.")
  row[c("logit", "odds", "change")] <- c(log(0.8), 0.8, -20)
  row$significant <- FALSE
  expect_equal(describe_effect(row, "g = b", "a", "success"),
               "g = b: the odds of success are 20% lower compared with a, but this difference is not statistically significant.")
})

test_that("other contrasts are not described as comparisons with a level", {
  sums <- small_verbagg
  contrasts(sums$btype) <- stats::contr.sum(3)
  out <- eirm_interpret(eirm(r2 ~ btype + (1 | id), sums))
  expect_match(out$interpretation[2], "contrast")
})

test_that("person effects in 2PL models are not odds", {
  mod <- eirm("r2 ~ -1 + btype + Gender + (1|id)", VerbAgg, discrimination = "btype")
  out <- eirm_interpret(mod)
  expect_equal(out$meaning[4], "latent trait")
  expect_true(is.na(out$odds[4]))
  expect_match(out$interpretation[4], "standard deviations")
  expect_error(plot(out), "no odds ratios")
})

test_that("significant lines are highlighted only when the console supports it", {
  expect_equal(highlight("a", "32"), "a")
  old <- options(eirm.colour = TRUE)
  on.exit(options(old))
  expect_equal(highlight(c("a", "b"), c("32", NA)), c("\033[32ma\033[39m", "b"))
})
