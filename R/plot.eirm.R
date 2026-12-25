#' @title Person-Item Map for Explanatory IRT Models
#' @importFrom ggplot2 ggplot aes .data
#' @description
#' This function creates a person-item map for an object returned from the \code{\link{eirm}} function. The
#' upper part shows how persons are distributed on the latent dimension, and the lower part shows the
#' location of the items (or item covariates) with their confidence intervals on the same scale.
#'
#' @param x An object returned from the \code{\link{eirm}} function.
#' @param difficulty Whether difficulty should be used instead of easiness (default: FALSE). Persons and items
#' can only be compared directly on the difficulty scale: a person has a 50\% chance of success on an item with
#' a difficulty equal to the person's ability.
#' @param theta A vector of estimated theta values. If NULL, then theta values are obtained from the
#' estimated eirm model. It might be better to save the theta values from a baseline model (e.g., Rasch)
#' and use them when creating a person-item map.
#' @param sorted Whether the parameters should be sorted in the plot (default: TRUE).
#' @param main Main title for the person-item map.
#' @param latdim Label of the x-axis, i.e., the name of the latent trait.
#' @param pplabel Label for the upper part displaying the person parameter distribution.
#' @param cex.gen A numerical value giving the amount by which plotting text and symbols should
#' be magnified (default: 1).
#' @param person Name of the random effect that represents persons (e.g., "id" for \code{(1|id)}). By default,
#' the one that was used in the estimation.
#' @param item Name of the variable that represents items. If given, the map shows the location of each item
#' that the model implies, instead of the model parameters. This also adds random item effects.
#' @param conf.int Confidence level of the intervals around the items, or NULL to omit them.
#' @param bins Number of bins for the distribution of persons.
#' @param  ... Not used.
#'
#' @return A ggplot2 object, which can be modified further.
#' @seealso \code{\link{eirm_zones}} for a plot that also shows the discrimination of items in two-parameter models.
#'
#' @examples
#' data("VerbAgg")
#' mod0 <- eirm(formula = "r2 ~ -1 + situ + btype + (1|id)", data = VerbAgg)
#' plot(mod0)
#' plot(mod0, difficulty = TRUE) # Plot difficulty instead of easiness
#' plot(mod0, difficulty = TRUE, item = "item") # Plot the items instead of the parameters
#' @method plot eirm
#' @export

plot.eirm <- function(x, difficulty = FALSE, sorted = TRUE, theta = NULL, main = "Person-Item Map",
                      latdim = "Latent Trait", pplabel = "Ability Distribution",
                      cex.gen = 1, person = NULL, item = NULL, conf.int = 0.95, bins = 30, ...) {
  check_eirm(x)

  theta <- if (is.null(theta)) person_table(x, person)$ability else as.numeric(unlist(theta))
  theta <- theta[is.finite(theta)]
  if (!length(theta)) stop("There are no theta values to plot.", call. = FALSE)

  items <- map_locations(x, difficulty, item)
  if (sorted) items <- items[order(items$location, decreasing = TRUE), ]
  n <- nrow(items)
  items$y <- rev(seq_len(n))
  z <- if (is.null(conf.int)) 0 else stats::qnorm((1 + conf.int) / 2)
  items$low <- items$location - z * items$se
  items$high <- items$location + z * items$se

  # The persons take up the top quarter of the plot, above the items
  base <- n + 0.75
  height <- max(n / 3, 1)
  breaks <- seq(min(theta), max(theta), length.out = max(2, bins + 1))
  if (min(theta) == max(theta)) breaks <- theta[1] + c(-0.1, 0.1)
  counts <- graphics::hist(theta, breaks = breaks, plot = FALSE)$counts
  persons <- data.frame(left = breaks[-length(breaks)], right = breaks[-1],
                        top = base + height * counts / max(counts))

  size <- 12 * cex.gen
  p <- ggplot() +
    ggplot2::geom_rect(aes(xmin = .data$left, xmax = .data$right, ymin = base, ymax = .data$top),
                       data = persons, fill = eirm_colours[["light"]], colour = "white", linewidth = 0.3) +
    ggplot2::geom_hline(yintercept = base, colour = eirm_colours[["grey"]], linewidth = 0.4) +
    ggplot2::geom_segment(aes(x = mean(theta), xend = mean(theta), y = -Inf, yend = base + height),
                          data = data.frame(mean = mean(theta)), colour = eirm_colours[["blue"]],
                          linetype = "dashed", linewidth = 0.4)
  if (z > 0) {
    p <- p + ggplot2::geom_segment(aes(x = .data$low, xend = .data$high, y = .data$y, yend = .data$y),
                                   data = items[!is.na(items$se), ], colour = eirm_colours[["blue"]],
                                   linewidth = 0.8 * cex.gen, alpha = 0.6)
  }
  p +
    ggplot2::geom_point(aes(x = .data$location, y = .data$y), data = items,
                        colour = eirm_colours[["navy"]], size = 2.4 * cex.gen) +
    ggplot2::scale_y_continuous(breaks = rev(items$y), labels = rev(items$label),
                                expand = ggplot2::expansion(add = c(0.5, 0.2))) +
    ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), hjust = 0, vjust = 1, size = 3.3 * cex.gen,
                       fontface = "bold", colour = "#3C4657",
                       data = data.frame(x = min(theta, items$low, na.rm = TRUE), y = base + height, label = pplabel)) +
    ggplot2::labs(title = main, x = latdim, y = NULL,
                  subtitle = paste0("Items show ", if (difficulty) "difficulty" else "easiness",
                                    "; the dashed line is the person mean")) +
    theme_eirm(size)
}

# Item parameters, or the locations of the items they imply
map_locations <- function(x, difficulty, item) {
  if (!is.null(item) || (difficulty && is_2pl(x))) {
    items <- item_table(x, item)
    metric <- if (difficulty) "difficulty" else "easiness"
    return(data.frame(label = as.character(items$item), location = items[[metric]],
                      se = items[[paste0(metric, ".se")]]))
  }
  parameters <- parameter_table(x, difficulty)[x$type == "item", ]
  if (!nrow(parameters)) stop("The model has no item parameters to plot.", call. = FALSE)
  data.frame(label = rownames(parameters), location = parameters[[1]], se = parameters[["S.E."]])
}
