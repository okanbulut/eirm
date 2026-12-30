# Colours follow the eirm logo
eirm_colours <- c(navy = "#1F3F7F", blue = "#4472C4", light = "#B4C7E7", accent = "#D9822B", grey = "#7A869A")

# Up to eight colours that can be told apart, for groups and items
eirm_palette <- function(n) {
  base <- c("#1F3F7F", "#D9822B", "#2E8B7A", "#A23B72", "#4472C4", "#8C6D1F", "#6B7A8F", "#C0504D")
  if (n <= length(base)) base[seq_len(n)] else grDevices::hcl.colors(n, "Dark 3")
}

theme_eirm <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#E6EAF0", linewidth = 0.4),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      plot.title = ggplot2::element_text(face = "bold"),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(colour = "#5B6678"),
      axis.title = ggplot2::element_text(colour = "#3C4657"),
      legend.position = "bottom")
}

# Parts that the person-item map and the transition zone plot share ------------------------------------

# The distribution of persons above the items, with its mean and standard deviation
ability_layers <- function(theta, range, base, height, label = "Ability Distribution", cex.gen = 1) {
  bandwidth <- if (length(unique(theta)) > 1) "nrd0" else diff(range) / 50
  density <- stats::density(theta, bw = bandwidth, from = range[1], to = range[2])
  persons <- data.frame(x = density$x, y = base + height * density$y / max(density$y))
  center <- mean(theta)
  spread <- if (length(theta) > 1) stats::sd(theta) else 0
  text <- 3.3 * cex.gen

  # The label moves to the right if it would touch the curve on the left
  position <- (density$x - range[1]) / diff(range)
  left <- max(density$y[position < 0.24]) / max(density$y)
  right <- max(density$y[position > 0.76]) / max(density$y)
  side <- if (left > 0.65 && right < left) 2 else 1

  distribution <- list(
    ggplot2::geom_ribbon(aes(x = .data$x, ymin = base, ymax = .data$y), data = persons,
                         fill = eirm_colours[["light"]]),
    if (spread > 0) {
      ggplot2::geom_ribbon(aes(x = .data$x, ymin = base, ymax = .data$y), fill = "#7F9FD9",
                           data = persons[abs(persons$x - center) <= spread, ])
    },
    ggplot2::geom_line(aes(x = .data$x, y = .data$y), data = persons, colour = eirm_colours[["blue"]]),
    if (spread > 0) {
      ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), size = text, fontface = "bold",
                         colour = "white", lineheight = 0.9,
                         data = data.frame(x = center + c(-0.5, 0.5) * spread, y = base + 0.2 * height,
                                           label = paste0(c("-1 SD", "+1 SD"), "\n(", two_digits(spread), ")")))
    },
    ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), hjust = side - 1, vjust = 1, size = text,
                       fontface = "bold", colour = "#3C4657",
                       data = data.frame(x = range[side], y = base + height,
                                         label = paste0(label, "\n(", length(theta), " persons)"))))

  # The mean is prominent in the distribution and faint behind the items
  mean <- list(
    ggplot2::geom_segment(aes(x = .data$x, xend = .data$x, y = .data$y, yend = .data$yend, alpha = .data$alpha,
                              linewidth = .data$linewidth),
                          data = data.frame(x = center, y = c(0.4, base), yend = c(base, base + 1.05 * height),
                                            alpha = c(0.35, 1), linewidth = c(0.5, 1) * cex.gen),
                          colour = eirm_colours[["navy"]], linetype = "dashed"),
    ggplot2::scale_alpha_identity(),
    ggplot2::scale_linewidth_identity(),
    ggplot2::geom_text(aes(x = .data$x, y = .data$y, label = .data$label), size = 1.15 * text, fontface = "bold",
                       colour = eirm_colours[["navy"]], vjust = 0,
                       data = data.frame(x = center, y = base + 1.08 * height,
                                         label = paste("Mean =", two_digits(center)))))
  list(distribution = distribution, mean = mean)
}

# `n` items below a distribution that ends at `top`
theme_map <- function(n, top, cex.gen = 1) {
  theme_eirm(12 * cex.gen) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   # Centered on the items, not on the whole plot
                   axis.title.y = ggplot2::element_text(face = "bold", hjust = (n / 2 + 0.5) / top))
}

# Two decimals, without a minus sign in front of zero
two_digits <- function(x) formatC(round(x, 2) + 0, format = "f", digits = 2)
