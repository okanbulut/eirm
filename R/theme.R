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
