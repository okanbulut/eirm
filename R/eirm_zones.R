#' @title Transition zone plot
#' @description
#' Shows item difficulty, item discrimination, and the distribution of persons on a single scale. Each item
#' is a bar that covers its transition zone: the part of the latent trait where the probability of a response
#' rises from 25\% to 75\%. The mark inside the bar is the difficulty, and the length of the bar shows the
#' discrimination: the shorter the bar, the more sharply the item separates persons. The dashed line is the mean of the
#' estimated abilities, and the darker area reaches one standard deviation to each side of it.
#'
#' @param x An object returned from the \code{\link{eirm}} function, usually a two-parameter model that was
#' estimated with the argument \code{discrimination}.
#' @param item Name of the variable that represents items. By default, rows with the same item predictors
#' count as one item (see \code{\link{eirm_items}}).
#' @param prob Two probabilities that define the zone (default: 0.25 and 0.75). See Details.
#' @param full Whether to shade each item over the whole scale, with the probability going from 0\% to 100\%,
#' in addition to the zone (default: FALSE).
#' @param sorted Whether the items should be sorted by their difficulty (default: TRUE).
#' @param labels Whether to print the discrimination of each item and the percentage of persons in its zone
#' next to the bars (default: TRUE).
#' @param main Main title of the plot.
#' @param latdim Label of the x-axis, i.e., the name of the latent trait (default: "Latent Trait").
#' @param cex.gen A numerical value giving the amount by which plotting text and symbols should
#' be magnified (default: 1).
#'
#' @details
#' A person-item map places persons and items on the same scale. This is enough for the Rasch model, where the
#' distance between a person and an item determines the probability of a response. With different discriminations,
#' the same distance can stand for different probabilities. The transition zone brings the discrimination back to the
#' scale of the persons: with discrimination \eqn{a} and difficulty \eqn{b}, the zone for the probabilities
#' \eqn{p_1} and \eqn{p_2} runs from \eqn{b + logit(p_1) / a} to \eqn{b + logit(p_2) / a}. With the default
#' probabilities, the zone is \eqn{2.2 / a} wide. Persons to the left of a zone are unlikely to respond, persons to
#' the right are likely to respond, and the item is most informative for the persons inside.
#'
#' Because the probability never reaches 0 or 1, a zone needs limits, and these are a convention that can be changed
#' with \code{prob}. The default limits are symmetric around the difficulty, where the probability is 50\%, and an item
#' gives at least 75\% of its maximum information to the persons between them. Wider limits, such as
#' \code{prob = c(0.1, 0.9)}, include persons for whom the item is less informative (at least 36\% of the maximum).
#'
#' Persons are shown at their estimated latent trait, including the effects of person covariates. If all items have
#' the same discrimination, as in the Rasch model, all zones have the same length.
#'
#' @return A ggplot2 object. Its element \code{data} contains the zones: difficulty, discrimination, lower
#' and upper end, width, and the proportion of persons inside.
#'
#' @seealso \code{\link{plot.eirm}} for person-item maps and \code{\link{eirm_icc}} for item characteristic curves.
#' @examples
#' data("VerbAgg")
#' mod <- eirm("r2 ~ -1 + item + (1|id)", data = VerbAgg, discrimination = "item")
#' zones <- eirm_zones(mod)
#' zones
#' head(zones$data)
#'
#' # A wider zone, and shading over the whole scale
#' eirm_zones(mod, prob = c(0.1, 0.9))
#' eirm_zones(mod, full = TRUE)
#'
#' # Name the latent trait
#' eirm_zones(mod, latdim = "Verbal Aggression")
#' @export

eirm_zones <- function(x, item = NULL, prob = c(0.25, 0.75), full = FALSE, sorted = TRUE, labels = TRUE,
                       main = "Transition Zones", latdim = "Latent Trait", cex.gen = 1) {
  check_eirm(x)
  if (!is.numeric(prob) || length(prob) != 2 || anyNA(prob) || any(prob <= 0 | prob >= 1) || prob[1] == prob[2]) {
    stop("'prob' must be two different probabilities between 0 and 1.", call. = FALSE)
  }
  prob <- sort(prob)
  theta <- eirm_ability(x, covariates = TRUE)$ability
  zones <- zone_table(item_table(x, item), theta, prob)
  if (sorted) zones <- zones[order(zones$difficulty), ]
  n <- nrow(zones)
  zones$y <- if (sorted) seq_len(n) else rev(seq_len(n))

  # The scale covers the persons and all difficulties. Very long zones are cut off at its ends.
  range <- range(theta, zones$difficulty)
  margin <- max(0.15 * diff(range), 0.5)
  range <- range + c(-1, 1) * margin
  range <- c(max(min(zones$lower, range[1]), range[1] - margin), min(max(zones$upper, range[2]), range[2] + margin))
  bars <- data.frame(left = pmax(zones$lower, range[1]), right = pmin(zones$upper, range[2]))

  shades <- shade(zones, bars$left, bars$right, steps = 50)
  limits <- if (full) c(0, 1) else prob

  base <- n + 0.8
  height <- max(n / 3.5, 2.2)
  density <- stats::density(theta, from = range[1], to = range[2])
  persons <- data.frame(x = density$x, y = base + height * density$y / max(density$y))
  center <- mean(theta)
  spread <- stats::sd(theta)
  middle <- persons[abs(persons$x - center) <= spread, ]

  text <- 3.3 * cex.gen
  p <- ggplot(zones)
  if (full) {
    p <- p + ggplot2::geom_rect(aes(xmin = .data$left, xmax = .data$right, ymin = .data$y - 0.08, ymax = .data$y + 0.08,
                                    fill = .data$probability),
                                data = shade(zones, rep(range[1], n), rep(range[2], n), steps = 150))
  }
  p <- p +
    ggplot2::geom_ribbon(aes(x = .data$x, ymin = base, ymax = .data$y), data = persons,
                         fill = eirm_colours[["light"]]) +
    ggplot2::geom_ribbon(aes(x = .data$x, ymin = base, ymax = .data$y), data = middle, fill = "#7F9FD9") +
    ggplot2::geom_line(aes(x = .data$x, y = .data$y), data = persons, colour = eirm_colours[["blue"]]) +
    ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), size = text, fontface = "bold",
                       colour = "white", lineheight = 0.9,
                       data = data.frame(x = center + c(-0.5, 0.5) * spread, y = base + 0.2 * height,
                                         label = paste0(c("-1 SD", "+1 SD"), "\n(", two_digits(spread), ")"))) +
    ggplot2::geom_rect(aes(xmin = .data$left, xmax = .data$right, ymin = .data$y - 0.3, ymax = .data$y + 0.3,
                           fill = .data$probability), data = shades) +
    # The mean is prominent in the distribution and faint behind the items
    ggplot2::geom_segment(aes(x = .data$x, xend = .data$x, y = .data$y, yend = .data$yend, alpha = .data$alpha,
                              linewidth = .data$linewidth),
                          data = data.frame(x = center, y = c(0.4, base), yend = c(base, base + 1.05 * height),
                                            alpha = c(0.35, 1), linewidth = c(0.5, 1) * cex.gen),
                          colour = eirm_colours[["navy"]], linetype = "dashed") +
    ggplot2::scale_alpha_identity() +
    ggplot2::scale_linewidth_identity() +
    ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), size = 1.15 * text, fontface = "bold",
                       colour = eirm_colours[["navy"]], vjust = 0,
                       data = data.frame(x = center, y = base + 1.08 * height,
                                         label = paste("Mean =", two_digits(center)))) +
    ggplot2::geom_segment(aes(x = .data$difficulty, xend = .data$difficulty,
                              y = .data$y - 0.4, yend = .data$y + 0.4),
                          colour = eirm_colours[["navy"]], linewidth = 1.1 * cex.gen) +
    ggplot2::scale_fill_gradient(low = "#F6E2CB", high = eirm_colours[["accent"]], limits = limits,
                                 breaks = c(limits[1], mean(limits), limits[2]), labels = percent,
                                 name = "Probability of a response") +
    ggplot2::scale_y_continuous(breaks = zones$y, labels = as.character(zones$item),
                                expand = ggplot2::expansion(add = c(0.6, max(0.12 * height, 0.4)))) +
    ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), hjust = 0, vjust = 1, size = text,
                       fontface = "bold", colour = "#3C4657",
                       data = data.frame(x = range[1], y = base + height,
                                         label = paste0("Ability Distribution\n(", length(theta), " persons)"))) +
    ggplot2::labs(title = main, x = latdim, y = "Items",
                  subtitle = paste0("Bar = Zone where the probability of a response rises from ", percent(prob[1]), " to ",
                                    percent(prob[2]), ". Mark = Difficulty.\nDisc. = Item discrimination. The higher it is, the shorter the bar.")) +
    theme_eirm(12 * cex.gen) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   # Centered on the items, not on the whole plot
                   axis.title.y = ggplot2::element_text(face = "bold", hjust = (n / 2 + 0.5) / (base + height)))

  breaks <- pretty(range, 5)
  breaks <- breaks[breaks >= range[1] & breaks <= range[2]]
  columns <- range[2] + c(0.12, 0.26) * diff(range)
  if (labels) {
    values <- data.frame(x = rep(columns, each = n), y = zones$y,
                         label = c(formatC(zones$discrimination, format = "f", digits = 2), percent(zones$persons)))
    heads <- data.frame(x = columns, y = base + 0.1, label = c("Disc.", "Persons\nin Zone"))
    p <- p +
      ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), data = values, hjust = 1,
                         size = text, colour = "#3C4657") +
      ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), data = heads, hjust = 1, vjust = 0,
                         size = text, lineheight = 0.9, colour = "#3C4657")
  }
  p + ggplot2::scale_x_continuous(breaks = breaks, limits = c(range[1], if (labels) columns[2] else range[2]),
                                  expand = ggplot2::expansion(mult = 0.01))
}

# Bars that are shaded by the probability. Each step is painted over the previous one up to the end of
# the bar, which leaves no gaps.
shade <- function(zones, left, right, steps) {
  row <- rep(seq_along(left), each = steps)
  step <- ((right - left) / steps)[row]
  start <- left[row] + step * (seq_len(steps) - 1)
  data.frame(left = start, right = right[row], y = zones$y[row],
             probability = stats::plogis(zones$discrimination[row] * (start + step / 2 - zones$difficulty[row])))
}

zone_table <- function(items, theta, prob) {
  a <- items$discrimination
  flat <- abs(a) < 1e-6
  if (any(flat)) {
    stop("Items without any discrimination have no transition zone: ",
         paste(items$item[flat], collapse = ", "), ".", call. = FALSE)
  }
  ends <- cbind(items$difficulty + stats::qlogis(prob[1]) / a, items$difficulty + stats::qlogis(prob[2]) / a)
  out <- items[c("item", "difficulty", "difficulty.se", "discrimination", "discrimination.se")]
  # The ends change places if an item discriminates in the wrong direction
  out$lower <- pmin(ends[, 1], ends[, 2])
  out$upper <- pmax(ends[, 1], ends[, 2])
  out$width <- out$upper - out$lower
  out$persons <- vapply(seq_len(nrow(out)), function(i) mean(theta >= out$lower[i] & theta <= out$upper[i]), numeric(1))
  out
}

percent <- function(x) paste0(round(100 * x), "%")

# Two decimals, without a minus sign in front of zero
two_digits <- function(x) formatC(round(x, 2) + 0, format = "f", digits = 2)
