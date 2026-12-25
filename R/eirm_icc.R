#' @title Item parameters, characteristic curves, and information
#' @description
#' \code{eirm_items} returns the parameters of each item that a model implies, for example, for a linear
#' logistic test model where only item covariates are estimated. \code{eirm_icc} plots item characteristic
#' curves, item information, or test information.
#'
#' @param x An object returned from the \code{\link{eirm}} function.
#' @param item Name of the variable that represents items. By default, rows with the same item predictors
#' count as one item, so that a linear logistic test model has one curve for each combination of item covariates.
#' @param type What to plot: "icc" for the probability of a response at each level of ability, "information" for
#' item information, or "test" for the information and standard error of the whole test.
#' @param items Names of the items to plot (default: all items).
#' @param facet Whether to plot each item in its own panel. By default, this is the case with more than eight items.
#' @param theta Range of ability to plot.
#'
#' @details
#' Item parameters refer to persons whose covariates have no effect (e.g., the reference group). If the model
#' includes interactions between items and persons, they are averaged over persons. For polytomous
#' data prepared with \code{\link{polyreformat}}, items have one row or curve for each step if the model gives their
#' steps different parameters; test information does not apply to such data.
#'
#' @return \code{eirm_items} returns a data frame with the number of responses (n), easiness, difficulty,
#' discrimination, and their standard errors. \code{eirm_icc} returns a ggplot2 object.
#'
#' @examples
#' data("VerbAgg")
#' mod <- eirm("r2 ~ -1 + btype + situ + (1|id)", data = VerbAgg)
#' eirm_items(mod)
#' eirm_icc(mod)
#' eirm_icc(mod, type = "test", item = "item")
#' @export

eirm_icc <- function(x, item = NULL, type = c("icc", "information", "test"), items = NULL, facet = NULL,
                     theta = c(-4, 4)) {
  type <- match.arg(type)
  table <- eirm_items(x, item)
  if (!is.null(items)) {
    unknown <- setdiff(items, table$item)
    if (length(unknown)) stop("Unknown items: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
    table <- droplevels(table[match(items, table$item), ])
  }
  grid <- seq(min(theta), max(theta), length.out = 161)
  curves <- table[rep(seq_len(nrow(table)), each = length(grid)), c("item", "easiness", "discrimination")]
  curves$theta <- rep(grid, nrow(table))
  probability <- stats::plogis(curves$easiness + curves$discrimination * curves$theta)
  curves$probability <- probability
  curves$information <- curves$discrimination^2 * probability * (1 - probability)

  if (type == "test") {
    total <- as.vector(rowsum(curves$information, rep(seq_along(grid), nrow(table))))
    test <- data.frame(theta = grid, value = c(total, 1 / sqrt(total)),
                       what = factor(rep(c("Test information", "Standard error"), each = length(grid)),
                                     levels = c("Test information", "Standard error")))
    return(ggplot(test, aes(x = .data$theta, y = .data$value)) +
             ggplot2::geom_line(colour = eirm_colours[["navy"]], linewidth = 0.9) +
             ggplot2::facet_wrap(ggplot2::vars(.data$what), scales = "free_y") +
             ggplot2::expand_limits(y = 0) +
             ggplot2::labs(x = "Ability", y = NULL, title = "Test Information") + theme_eirm())
  }

  curves$y <- curves[[if (type == "icc") "probability" else "information"]]
  if (is.null(facet)) facet <- nrow(table) > 8
  p <- ggplot(curves, aes(x = .data$theta, y = .data$y))
  p <- if (facet) {
    p + ggplot2::geom_line(colour = eirm_colours[["navy"]], linewidth = 0.8) +
      ggplot2::facet_wrap(ggplot2::vars(.data$item))
  } else {
    p + ggplot2::geom_line(aes(colour = .data$item), linewidth = 0.8) +
      ggplot2::scale_colour_manual(values = eirm_palette(nrow(table)))
  }
  if (type == "icc") p <- p + ggplot2::scale_y_continuous(limits = c(0, 1))
  p + ggplot2::labs(x = "Ability", y = if (type == "icc") "Probability" else "Information", colour = NULL,
                    title = if (type == "icc") "Item Characteristic Curves" else "Item Information") +
    theme_eirm()
}

#' @rdname eirm_icc
#' @export
eirm_items <- function(x, item = NULL) {
  check_eirm(x)
  item_table(x, item)
}
