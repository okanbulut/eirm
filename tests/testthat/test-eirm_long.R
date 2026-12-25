items <- names(VerbAggWide)[-(1:3)]

test_that("wide data become long, with item covariates", {
  item_data <- data.frame(item = rev(items), do = grepl("Do", rev(items)))
  long <- eirm_long(VerbAggWide, id = "id", items = items, item.data = item_data)
  expect_equal(names(long), c("id", "Anger", "Gender", "item", "response", "do"))
  expect_equal(nrow(long), 316 * 24)
  expect_equal(long$do, grepl("Do", long$item))
  row <- long[long$id == 7 & long$item == items[5], ]
  expect_equal(as.character(row$response), as.character(VerbAggWide[VerbAggWide$id == 7, items[5]]))
})

test_that("defaults and missing responses work", {
  wide <- data.frame(i1 = c(1, NA), i2 = c(0, 1), g = c("a", "b"))
  long <- eirm_long(wide, covariates = "g", na.rm = TRUE)
  expect_equal(nrow(long), 3)
  expect_equal(names(long), c("person", "g", "item", "response"))
  expect_equal(levels(long$item), c("i1", "i2"))
})

test_that("mistakes are explained", {
  expect_error(eirm_long(VerbAggWide, id = "id", items = "nope"), "nope")
  expect_error(eirm_long(small_verbagg, id = "id", items = "resp"), "long format")
  expect_error(eirm_long(VerbAggWide, "id", items, item.data = data.frame(item = "x")), "no row")
})
