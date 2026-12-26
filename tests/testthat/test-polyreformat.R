test_that("complete responses get adjacent-category coding", {
  out <- poly_long(VerbAgg)

  expect_equal(nrow(out), 2 * nrow(VerbAgg))
  expect_equal(names(out), c(names(VerbAgg), "polycategory", "polyresponse", "polyitem", "polyid"))
  expect_equal(levels(out$polycategory), c("cat_perhaps", "cat_yes"))

  first <- out[out$polycategory == "cat_perhaps", ]
  expect_equal(first$polyresponse, unname(c(no = 0, perhaps = 1, yes = NA)[as.character(first$resp)]))
  second <- out[out$polycategory == "cat_yes", ]
  expect_equal(second$polyresponse, unname(c(no = NA, perhaps = 0, yes = 1)[as.character(second$resp)]))
})

test_that("missing responses are not treated as a category", {
  with_na <- small_verbagg
  missing <- seq(3, nrow(with_na), by = 11)
  with_na$resp[missing] <- NA
  out <- poly_long(with_na)

  expect_equal(levels(out$polycategory), c("cat_perhaps", "cat_yes"))
  expect_equal(nrow(out), 2 * nrow(with_na))
  expect_true(all(is.na(out$polyresponse[is.na(out$resp)])))

  # Same estimates as when the missing rows are removed beforehand
  f <- "polyresponse ~ -1 + btype + situ + (1|id)"
  fit_na <- eirm(f, data = out)
  fit_dropped <- eirm(f, data = poly_long(with_na[-missing, ]))
  expect_equal(nobs(fit_na$model), nobs(fit_dropped$model))
  expect_equal(fit_na$parameters, fit_dropped$parameters, tolerance = 1e-4)
})

test_that("a missing-value factor level is not treated as a category", {
  with_na <- small_verbagg
  with_na$resp[1:20] <- NA
  with_na$resp <- addNA(with_na$resp)

  expect_equal(levels(poly_long(with_na)$polycategory), c("cat_perhaps", "cat_yes"))
})

test_that("unused response levels do not distort the coding", {
  gap <- small_verbagg
  gap$resp <- factor(as.character(gap$resp), levels = c("no", "never used", "perhaps", "yes"))

  out <- poly_long(gap)
  ref <- poly_long(small_verbagg)
  expect_equal(out$polyresponse, ref$polyresponse)
  expect_equal(out$polycategory, ref$polycategory)
})

test_that("two response categories work and one is rejected", {
  two <- subset(small_verbagg, resp != "yes")
  out <- poly_long(two)
  expect_equal(nrow(out), nrow(two))
  expect_equal(levels(out$polycategory), "cat_perhaps")
  expect_equal(out$polyresponse, as.numeric(out$resp == "perhaps"))

  expect_error(poly_long(subset(small_verbagg, resp == "no")), "at least two")
})

test_that("wide data give the same result as long data", {
  wide <- polyreformat(VerbAggWide, id.var = c("id", "Anger", "Gender"), long.format = TRUE)
  expect_equal(nrow(wide), 2 * 24 * nrow(VerbAggWide))
  expect_equal(levels(wide$polycategory), c("cat_1", "cat_2"))
  expect_equal(sum(wide$polyresponse, na.rm = TRUE),
               sum(poly_long(VerbAgg)$polyresponse, na.rm = TRUE))
})

test_that("wide data keep the order of factor levels", {
  lev <- c("low", "medium", "high")
  wide <- data.frame(id = 1:6,
                     item1 = factor(rep(lev, 2), levels = lev),
                     item2 = factor(rep(c("low", "high"), 3), levels = c("low", "high")))
  out <- polyreformat(wide, id.var = "id", long.format = TRUE)
  expect_equal(levels(out$resp), lev)
  expect_equal(levels(out$polycategory), c("cat_medium", "cat_high"))

  wide$item2 <- factor(wide$item2, levels = c("high", "low"))
  expect_error(polyreformat(wide, id.var = "id", long.format = TRUE), "same order")
})

test_that("columns called 'variable' and 'value' are left alone", {
  extra <- small_verbagg
  extra$variable <- "a"
  extra$value <- 5
  out <- poly_long(extra)
  expect_equal(out$variable, rep("a", nrow(out)))
  expect_equal(out$value, rep(5, nrow(out)))
  expect_equal(out$polyitem, poly_long(small_verbagg)$polyitem)
})

test_that("sequential coding follows the steps through the categories", {
  out <- polyreformat(small_verbagg, id.var = "id", coding = "sequential")
  first <- out[out$polycategory == "cat_perhaps", ]
  expect_equal(first$polyresponse, unname(c(no = 0, perhaps = 1, yes = 1)[as.character(first$resp)]))
  second <- out[out$polycategory == "cat_yes", ]
  expect_equal(second$polyresponse, unname(c(no = NA, perhaps = 0, yes = 1)[as.character(second$resp)]))

  expect_equal(attr(out$polycategory, "steps"), c("perhaps or higher", "yes"))
  two <- polyreformat(small_verbagg, id.var = "id", val.name = "r2", coding = "sequential")
  expect_equal(attr(two$polycategory, "steps"), "Y")

  # The same process written as a tree
  tree <- cbind(cat_perhaps = c(0, 1, 1), cat_yes = c(NA, 0, 1))
  expect_equal(polyreformat(small_verbagg, id.var = "id", coding = tree), out, ignore_attr = "steps")
  rownames(tree) <- c("no", "perhaps", "yes")
  expect_equal(polyreformat(small_verbagg, id.var = "id", coding = tree[3:1, ]), out, ignore_attr = "steps")
})

test_that("unsuitable codings are explained", {
  expect_error(polyreformat(small_verbagg, "id", coding = "other"), "adjacent")
  expect_error(polyreformat(small_verbagg, "id", coding = matrix(0, 2, 2)), "one row")
  expect_error(polyreformat(small_verbagg, "id", coding = matrix(2, 3, 2)), "0, 1")
})

test_that("'wide' does the same as 'long.format'", {
  ids <- c("id", "Anger", "Gender")
  expect_equal(polyreformat(VerbAggWide, ids, wide = TRUE), polyreformat(VerbAggWide, ids, long.format = TRUE))
})
