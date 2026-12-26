#' @title Item and person fit statistics
#' @description
#' This function calculates infit and outfit statistics, which show how well the responses to each item (or of each
#' person) agree with the model.
#'
#' @param x An object returned from the \code{\link{eirm}} function, or from \code{eirm_fit} for the methods.
#' @param item Name of the variable that represents items.
#' @param by Whether to calculate the fit of each "item" or "person".
#' @param limits Values of infit and outfit that are considered acceptable.
#' @param ... Other arguments for printing. Not used for plotting.
#'
#' @details
#' Outfit is the mean of the squared standardized residuals, and infit is the same mean weighted by the variance
#' of the responses. Values close to 1 indicate good fit, higher values indicate noisy responses, and lower values
#' indicate responses that are more predictable than expected. Because abilities are estimated from the same
#' responses, the values tend to be slightly below 1 even if the model is correct. The limits are rules of thumb,
#' not significance tests.
#'
#' @return A data frame of class \code{eirm_fit} with the number of responses (n), the observed and expected
#' proportion of responses, infit, and outfit. For partial credit models (see \code{\link{polyreformat}}), the
#' statistics refer to the whole response, and the observed and expected values are means of the categories 0, 1, 2, etc.
#'
#' @examples
#' data("VerbAgg")
#' mod <- eirm("r2 ~ -1 + btype + situ + (1|id)", data = VerbAgg)
#' fit <- eirm_fit(mod, item = "item")
#' fit
#' plot(fit)
#' @export

eirm_fit <- function(x, item = NULL, by = c("item", "person")) {
  check_eirm(x)
  by <- match.arg(by)
  if (by == "person") {
    unit <- grouping_factors(x$model)[[x$person]]
  } else {
    if (is.null(item)) stop("Please set 'item' to the name of the variable that represents items.", call. = FALSE)
    unit <- droplevels(as.factor(model_variable(x, item, "item variable")))
  }
  p <- unname(fitted(x))
  y <- observed(x)
  variance <- p * (1 - p)
  partial <- if (is_mml(x$model)) x$model$partial
  if (!is.null(partial)) {
    responses <- seq_along(partial$category)
    values <- if (by == "person") partial$person else as.factor(x$data[[item]])[partial$rows]
    # The fit of whole responses, unless the variable stands for single steps
    if (by == "person" || all(values == rep(values[responses], partial$n))) {
      unit <- droplevels(values[responses])
      moments <- category_moments(x$model)
      p <- moments$expected
      y <- partial$category
      variance <- moments$variance
    }
  }
  index <- as.integer(unit)
  total <- function(v) as.vector(rowsum(v, index))
  n <- total(rep(1, length(y)))
  out <- data.frame(levels(unit), n = n, observed = total(y) / n, expected = total(p) / n,
                    infit = total((y - p)^2) / total(variance),
                    outfit = total((y - p)^2 / variance) / n)
  names(out)[1] <- by
  structure(out, class = c("eirm_fit", "data.frame"))
}

#' @rdname eirm_fit
#' @export
print.eirm_fit <- function(x, limits = c(0.7, 1.3), ...) {
  outside <- x$infit < limits[1] | x$infit > limits[2] | x$outfit < limits[1] | x$outfit > limits[2]
  out <- x
  class(out) <- "data.frame"
  out[-(1:2)] <- round(out[-(1:2)], 3)
  out$flag <- ifelse(outside, "*", "")
  print(utils::head(out, 60), row.names = FALSE, ...)
  if (nrow(out) > 60) cat("...", nrow(out) - 60, "more rows\n")
  cat("\n", sum(outside), " of ", nrow(out), " outside of ", limits[1], " to ", limits[2], " (*)\n", sep = "")
  invisible(x)
}

#' @rdname eirm_fit
#' @export
plot.eirm_fit <- function(x, limits = c(0.7, 1.3), ...) {
  by <- names(x)[1]
  long <- data.frame(unit = rep(x[[1]], 2), value = c(x$infit, x$outfit),
                     statistic = rep(c("Infit", "Outfit"), each = nrow(x)))
  long$outside <- long$value < limits[1] | long$value > limits[2]
  colours <- c("FALSE" = eirm_colours[["navy"]], "TRUE" = eirm_colours[["accent"]])
  if (by == "person") {
    return(ggplot(long, aes(x = .data$value)) +
             ggplot2::geom_histogram(bins = 30, fill = eirm_colours[["light"]], colour = "white") +
             ggplot2::geom_vline(xintercept = limits, linetype = "dashed", colour = eirm_colours[["accent"]]) +
             ggplot2::facet_wrap(ggplot2::vars(.data$statistic), scales = "free_x") +
             ggplot2::labs(x = "Mean square", y = "Persons", title = "Person Fit") + theme_eirm())
  }
  long$unit <- factor(long$unit, levels = rev(unique(x[[1]])))
  ggplot(long, aes(x = .data$value, y = .data$unit, colour = .data$outside)) +
    ggplot2::geom_vline(xintercept = limits, linetype = "dashed", colour = eirm_colours[["grey"]]) +
    ggplot2::geom_vline(xintercept = 1, colour = eirm_colours[["grey"]], linewidth = 0.4) +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::facet_wrap(ggplot2::vars(.data$statistic)) +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::labs(x = "Mean square", y = NULL, title = "Item Fit") + theme_eirm()
}
