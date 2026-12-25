#' @title Person-Item Map for Explanatory IRT Models
#' @importFrom ggplot2 ggplot aes .data
#' @description
#' This function creates a person-item map for an object returned from the \code{\link{eirm}} function. The
#' upper part shows how persons are distributed on the latent dimension. The dashed line is the mean of the estimated
#' abilities, and the darker area reaches one standard deviation to each side of it. The lower part shows the
#' location of the items (or item parameters) on the same scale. The lines around them are confidence intervals.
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
#' @param  ... Not used.
#'
#' @details
#' Persons are shown at their estimated latent trait, including the effects of person covariates.
#'
#' Items with more than two response categories, prepared with \code{\link{polyreformat}}, have one difficulty for
#' each step from one category to another. If the model gives the steps of an item different parameters, the map shows
#' them in the same row, with one colour and shape for each step. This needs \code{item} or a model with one
#' parameter for each step (\code{polyitem}), as in the partial credit model.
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
#'
#' # Partial credit model: one row for each item, with a mark for each step
#' poly <- polyreformat(VerbAgg, id.var = "id", var.name = "item", val.name = "resp")
#' pcm <- eirm("polyresponse ~ -1 + polyitem + (1|id)", data = poly, quick = TRUE)
#' plot(pcm, difficulty = TRUE)
#' @method plot eirm
#' @export

plot.eirm <- function(x, difficulty = FALSE, sorted = TRUE, theta = NULL, main = "Person-Item Map",
                      latdim = "Latent Trait", pplabel = "Ability Distribution",
                      cex.gen = 1, person = NULL, item = NULL, conf.int = 0.95, ...) {
  check_eirm(x)

  theta <- if (is.null(theta)) {
    eirm_ability(x, covariates = TRUE, person = person)$ability
  } else {
    as.numeric(unlist(theta))
  }
  theta <- theta[is.finite(theta)]
  if (!length(theta)) stop("There are no theta values to plot.", call. = FALSE)

  items <- map_locations(x, difficulty, item)
  title <- if (is.null(attr(items, "title"))) "Items" else attr(items, "title")
  attr(items, "title") <- NULL
  rows <- unique(items$label)
  if (sorted) {
    center <- vapply(rows, function(label) mean(items$location[items$label == label]), numeric(1))
    rows <- rows[order(center, decreasing = TRUE)]
  }
  n <- length(rows)
  steps <- levels(items$step)
  if (!length(steps)) items$step <- factor("item")
  # The steps of an item stand slightly above and below each other
  shift <- min(0.2, 0.6 / max(length(steps), 1))
  items$y <- n + 1 - match(items$label, rows)
  if (length(steps)) items$y <- items$y + shift * ((length(steps) + 1) / 2 - as.integer(items$step))
  z <- if (is.null(conf.int)) 0 else stats::qnorm((1 + conf.int) / 2)
  items$low <- items$location - z * items$se
  items$high <- items$location + z * items$se

  # The scale covers the persons and all locations. Very long intervals are cut off at its ends.
  range <- range(theta, items$location)
  margin <- max(0.1 * diff(range), 0.5)
  range <- range + c(-1, 1) * margin
  range <- c(max(min(items$low, range[1], na.rm = TRUE), range[1] - margin),
             min(max(items$high, range[2], na.rm = TRUE), range[2] + margin))
  lines <- items[!is.na(items$se), ]
  lines$low <- pmax(lines$low, range[1])
  lines$high <- pmin(lines$high, range[2])

  base <- n + 0.8
  height <- max(n / 3.5, 2.2)
  ability <- ability_layers(theta, range, base, height, pplabel, cex.gen)
  colours <- if (length(steps)) eirm_palette(length(steps)) else eirm_colours[["navy"]]
  shapes <- rep(c(16, 17, 15, 18), length.out = length(colours))

  p <- ggplot(items) + ability$distribution + ability$mean
  if (z > 0) {
    p <- p + ggplot2::geom_segment(aes(x = .data$low, xend = .data$high, y = .data$y, yend = .data$y,
                                       colour = .data$step),
                                   data = lines, linewidth = (if (length(steps)) 0.9 else 1.1) * cex.gen, alpha = 0.45)
  }
  metric <- if (difficulty) "Difficulty" else "Easiness"
  subtitle <- paste0(if (length(steps)) paste("Mark =", metric, "of each step.") else paste0("Dot = ", metric, "."),
                     if (z > 0) paste0(" Line = ", format(100 * conf.int), "% confidence interval."))
  p +
    ggplot2::geom_point(aes(x = .data$location, y = .data$y, colour = .data$step, shape = .data$step),
                        size = 2.6 * cex.gen) +
    ggplot2::scale_colour_manual(name = NULL, values = colours, guide = if (length(steps)) "legend" else "none") +
    ggplot2::scale_shape_manual(name = NULL, values = shapes, guide = if (length(steps)) "legend" else "none") +
    ggplot2::scale_y_continuous(breaks = n:1, labels = rows,
                                expand = ggplot2::expansion(add = c(0.6, max(0.12 * height, 0.4)))) +
    ggplot2::scale_x_continuous(limits = range, expand = ggplot2::expansion(mult = 0.01)) +
    ggplot2::labs(title = main, x = latdim, y = title, subtitle = subtitle) +
    theme_map(n, base + height, cex.gen)
}

# Item parameters, or the locations of the items they imply
map_locations <- function(x, difficulty, item) {
  parameters <- parameter_table(x, difficulty)[x$type == "item", ]
  # One parameter for each step of each item, as in the partial credit model
  if (is.null(item) && nrow(parameters) && "polyitem" %in% names(x$data) &&
      all(startsWith(rownames(parameters), "polyitem"))) item <- "polyitem"

  if (!is.null(item) || (difficulty && is_2pl(x))) {
    items <- item_table(x, item)
    metric <- if (difficulty) "difficulty" else "easiness"
    out <- data.frame(label = as.character(items$item), location = items[[metric]],
                      se = items[[paste0(metric, ".se")]])
    steps <- attr(items, "steps")
    if (!is.null(steps)) {
      out$label <- steps$item
      out$step <- factor(steps$step, labels = step_labels(x, levels(steps$step)))
    }
    return(out)
  }
  if (!nrow(parameters)) stop("The model has no item parameters to plot.", call. = FALSE)
  label <- rownames(parameters)
  # In the Rasch model, the parameters are the items
  items <- sub("^item", "", label)
  is_item <- all(startsWith(label, "item")) && all(items %in% as.character(x$data$item))
  structure(data.frame(label = if (is_item) items else label, location = parameters[[1]], se = parameters[["S.E."]]),
            title = if (is_item) "Items" else "Item Parameters")
}

# Names of the steps for the legend. Changes to the data after polyreformat() can remove the description of the
# steps, and then the names of the categories are used.
step_labels <- function(x, steps) {
  category <- x$data$polycategory
  known <- attr(category, "steps")
  text <- if (length(known) == nlevels(category)) known[match(steps, levels(category))] else sub("^cat_", "", steps)
  if (all(startsWith(steps, "cat_"))) paste0("Step ", match(steps, levels(category)), ": ", text) else steps
}
