#' @title Simulate data for explanatory IRT models
#' @description
#' This function simulates dichotomous responses in the long format of the \code{\link{eirm}} function, for power
#' analysis, teaching, or checking a model. Use \code{\link[base]{set.seed}} to get the same data again.
#'
#' @param n.persons,n.items Number of persons and items.
#' @param easiness Easiness of each item. By default, drawn from a standard normal distribution. If
#' \code{item.data} is given, this is the part that the item covariates do not explain (default: 0).
#' @param discrimination Discrimination of each item, or one value for all items.
#' @param sd Standard deviation of the latent trait.
#' @param item.data An optional data frame of item covariates with one row for each item.
#' @param item.effects Effects of the item covariates on easiness, in the order of the columns that
#' \code{model.matrix(~ ., item.data)} creates (without the intercept).
#' @param group.effect Difference between two equally large groups of persons on the latent trait. NULL gives data
#' without groups.
#' @param dif Additional effect of the second group on the easiness of each item, or one value for all items.
#' @param missing Proportion of responses that are missing at random.
#'
#' @return A data frame with the variables \code{person}, \code{item}, \code{response}, \code{group} (if any), and
#' the item covariates. The attribute \code{truth} contains the item and person parameters.
#'
#' @examples
#' set.seed(1)
#' d <- eirm_simulate(n.persons = 200, n.items = 10)
#' head(d)
#'
#' # Items of two types, where visual items are easier by 1 logit
#' types <- data.frame(type = rep(c("text", "visual"), each = 5))
#' d <- eirm_simulate(200, 10, item.data = types, item.effects = 1, easiness = rnorm(10, 0, 0.3))
#' @export

eirm_simulate <- function(n.persons = 500, n.items = 20, easiness = NULL, discrimination = 1, sd = 1,
                          item.data = NULL, item.effects = NULL, group.effect = NULL, dif = 0, missing = 0) {
  per_item <- function(value, name) {
    if (!length(value) %in% c(1, n.items)) {
      stop("'", name, "' must have one value or one value for each item.", call. = FALSE)
    }
    rep_len(value, n.items)
  }
  if (missing < 0 || missing >= 1) stop("'missing' must be at least 0 and less than 1.", call. = FALSE)
  if (is.null(easiness)) easiness <- if (is.null(item.data)) stats::rnorm(n.items) else 0
  easiness <- per_item(easiness, "easiness")
  discrimination <- per_item(discrimination, "discrimination")
  dif <- per_item(dif, "dif")

  if (!is.null(item.data)) {
    item.data <- as.data.frame(item.data)
    if (nrow(item.data) != n.items) stop("'item.data' needs one row for each item.", call. = FALSE)
    clash <- intersect(names(item.data), c("person", "item", "response", "group"))
    if (length(clash)) stop("Please rename '", clash[1], "' in 'item.data'.", call. = FALSE)
    design <- stats::model.matrix(~ ., item.data)[, -1, drop = FALSE]
    if (length(item.effects) != ncol(design)) {
      stop("'item.effects' needs one value for each of: ", paste(colnames(design), collapse = ", "), ".", call. = FALSE)
    }
    easiness <- easiness + drop(design %*% item.effects)
  } else if (!is.null(item.effects)) {
    stop("'item.effects' needs 'item.data'.", call. = FALSE)
  }

  grouped <- !is.null(group.effect) || any(dif != 0)
  second <- if (grouped) rep_len(0:1, n.persons) else rep(0, n.persons)
  ability <- stats::rnorm(n.persons, sd = sd) + second * if (is.null(group.effect)) 0 else group.effect

  labels <- paste0("item", formatC(seq_len(n.items), width = nchar(n.items), flag = "0"))
  person <- rep(seq_len(n.persons), each = n.items)
  item <- rep(seq_len(n.items), n.persons)
  eta <- easiness[item] + dif[item] * second[person] + discrimination[item] * ability[person]
  response <- stats::rbinom(length(eta), 1, stats::plogis(eta))
  if (missing > 0) response[stats::runif(length(response)) < missing] <- NA

  out <- data.frame(person = factor(person), item = factor(labels[item], levels = labels), response = response)
  if (grouped) out$group <- factor(c("group1", "group2")[second[person] + 1])
  if (!is.null(item.data)) out <- cbind(out, item.data[item, , drop = FALSE])
  rownames(out) <- NULL
  attr(out, "truth") <- list(items = data.frame(item = labels, easiness = easiness, discrimination = discrimination,
                                                dif = dif),
                             ability = ability)
  out
}
