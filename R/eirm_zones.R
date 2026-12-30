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
#' @param labels Whether to print the discrimination of each item and the expected percentage of persons in its
#' zone next to the bars (default: TRUE).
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
#' Persons are shown at their estimated latent trait, including the effects of person covariates. The percentage of
#' persons in a zone also considers the standard errors of these estimates: it is the average probability that the
#' latent trait of a person lies in the zone. Counting the estimates instead would be misleading if a test is not very
#' reliable, because estimates are closer to the mean than the latent trait itself.
#'
#' If all items have
#' the same discrimination, as in the Rasch model, all zones have the same length.
#'
#' @return A ggplot2 object. Its element \code{data} contains the zones: difficulty, discrimination, lower
#' and upper end, width, and the expected proportion of persons inside.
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
  persons <- eirm_ability(x, covariates = TRUE)
  theta <- persons$ability
  zones <- zone_table(item_table(x, item), theta, prob, persons$se)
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
  ability <- ability_layers(theta, range, base, height, cex.gen = cex.gen)

  text <- 3.3 * cex.gen
  p <- ggplot(zones)
  if (full) {
    p <- p + ggplot2::geom_rect(aes(xmin = .data$left, xmax = .data$right, ymin = .data$y - 0.08, ymax = .data$y + 0.08,
                                    fill = .data$probability),
                                data = shade(zones, rep(range[1], n), rep(range[2], n), steps = 150))
  }
  p <- p +
    ability$distribution +
    ggplot2::geom_rect(aes(xmin = .data$left, xmax = .data$right, ymin = .data$y - 0.3, ymax = .data$y + 0.3,
                           fill = .data$probability), data = shades) +
    ability$mean +
    ggplot2::geom_segment(aes(x = .data$difficulty, xend = .data$difficulty,
                              y = .data$y - 0.4, yend = .data$y + 0.4),
                          colour = eirm_colours[["navy"]], linewidth = 1.1 * cex.gen) +
    ggplot2::scale_fill_gradient(low = "#F6E2CB", high = eirm_colours[["accent"]], limits = limits,
                                 breaks = c(limits[1], mean(limits), limits[2]), labels = percent,
                                 name = "Probability of a response") +
    ggplot2::scale_y_continuous(breaks = zones$y, labels = as.character(zones$item),
                                expand = ggplot2::expansion(add = c(0.6, max(0.12 * height, 0.4)))) +
    ggplot2::labs(title = main, x = latdim, y = "Items",
                  subtitle = paste0("Bar = Zone where the probability of a response rises from ", percent(prob[1]), " to ",
                                    percent(prob[2]), ". Mark = Difficulty.\nDisc. = Item discrimination. The higher it is, the shorter the bar.")) +
    theme_map(n, base + height, cex.gen)

  p <- p + ggplot2::scale_x_continuous(limits = range, expand = ggplot2::expansion(mult = 0.01))
  if (!labels) return(p)

  # The columns stand outside the panel, so that the axis title and the legend are centered on the scale
  column <- function(label, head, position) {
    top <- base + height
    grob <- grid::textGrob(
      c(label, head), x = grid::unit(1, "npc") + grid::unit(position * cex.gen, "cm"),
      y = grid::unit(c(zones$y, base + 0.1) / top, "npc"), hjust = 1, vjust = c(rep(0.5, n), 0),
      gp = grid::gpar(col = "#3C4657", fontsize = text * ggplot2::.pt, lineheight = 0.9))
    ggplot2::annotation_custom(grob, ymin = 0, ymax = top)
  }
  p + column(formatC(zones$discrimination, format = "f", digits = 2), "Disc.", 1.3) +
    column(percent(zones$persons), "Persons\nin Zone", 3) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme(plot.margin = ggplot2::margin(0.2, 3.2 * cex.gen, 0.2, 0.2, "cm"))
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

# Estimated abilities vary less than the abilities themselves. Counting the estimates in a zone would therefore
# give too many persons in the middle of the scale, so that each person counts with the probability of being there.
zone_table <- function(items, theta, prob, se = 0) {
  se[is.na(se)] <- 0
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
  out$persons <- vapply(seq_len(nrow(out)), function(i) {
    mean(stats::pnorm(out$upper[i], theta, se) - stats::pnorm(out$lower[i], theta, se))
  }, numeric(1))
  out
}

percent <- function(x) paste0(round(100 * x), "%")
