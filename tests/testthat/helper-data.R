data("VerbAgg", package = "lme4")

# A smaller data set keeps the model fits quick
small_verbagg <- droplevels(subset(VerbAgg, as.integer(id) <= 80))

poly_long <- function(data) {
  polyreformat(data, id.var = "id", var.name = "item", val.name = "resp")
}

# Draw to a throwaway device so that tests leave no Rplots.pdf behind
with_null_device <- function(code) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  force(code)
}
