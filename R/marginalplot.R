#' @title Plots of Estimated Marginal Effects in Explanatory IRT Models
#' @name marginalplot
#' @description
#' This function calculates the probabilities that an explanatory IRT model estimated with the
#' \code{\link{eirm}} function predicts for a person with a random effect of zero, and plots them for up to
#' three predictors. All other predictors are held constant: factors at their first level, numeric
#' predictors at their mean.
#'
#' @param x An eirm object returned from the \code{\link{eirm}} function.
#' @param predictors Character vector with the names of up to three predictors from the eirm model. The first predictor
#' is plotted on the x-axis; the second predictor is used as a group variable; the third predictor is used as
#' a facet in the plot. If the first predictor is numeric, the plot shows a line. If the second or third is numeric,
#' it is shown at its mean and one standard deviation below and above.
#' @param conf.int Confidence interval to be used in the plot (default = 0.95 for 95\% confidence intervals).
#' @param plot.title A title to be used in the plot.
#' @return A ggplot2 object. Its \code{data} element holds the predicted probabilities.
#'
#' @examples
#' data("VerbAgg")
#' mod <- eirm(formula = "r2 ~ -1 + situ + btype + mode + (1|id)", data = VerbAgg)
#'
#' # Only one predictor
#' marginalplot(mod, predictors = "situ")
#'
#' # Two predictors
#' marginalplot(mod, predictors = c("situ", "btype"))
#'
#' # All three predictors
#' marginalplot(mod, predictors = c("situ", "btype", "mode"))
#' @export

marginalplot <- function(x, predictors, conf.int = 0.95, plot.title = NULL) {
  check_eirm(x)
  effects <- marginal_effects(x, predictors, conf.int)
  numeric_x <- is.numeric(effects$x)
  grouped <- length(predictors) > 1

  mapping <- if (grouped) {
    aes(x = .data$x, y = .data$predicted, ymin = .data$conf.low, ymax = .data$conf.high,
        colour = .data$group, group = .data$group)
  } else {
    aes(x = .data$x, y = .data$predicted, ymin = .data$conf.low, ymax = .data$conf.high)
  }
  p <- ggplot(effects, mapping)
  if (numeric_x) {
    ribbon <- if (grouped) {
      ggplot2::geom_ribbon(aes(fill = .data$group), alpha = 0.15, colour = NA)
    } else {
      ggplot2::geom_ribbon(fill = eirm_colours[["blue"]], alpha = 0.2)
    }
    line <- if (grouped) ggplot2::geom_line(linewidth = 0.9) else
      ggplot2::geom_line(linewidth = 0.9, colour = eirm_colours[["navy"]])
    p <- p + ribbon + line
  } else {
    dodge <- ggplot2::position_dodge(width = if (grouped) 0.4 else 0)
    p <- p + if (grouped) {
      list(ggplot2::geom_linerange(position = dodge, linewidth = 0.8, alpha = 0.6),
           ggplot2::geom_point(aes(shape = .data$group), position = dodge, size = 2.6))
    } else {
      list(ggplot2::geom_linerange(linewidth = 0.8, alpha = 0.6, colour = eirm_colours[["blue"]]),
           ggplot2::geom_point(size = 2.6, colour = eirm_colours[["navy"]]))
    }
  }
  if (grouped) {
    n <- nlevels(effects$group)
    p <- p + ggplot2::scale_colour_manual(values = eirm_palette(n), aesthetics = c("colour", "fill")) +
      ggplot2::scale_shape_manual(values = rep(c(16, 17, 15, 18, 8, 3), length.out = n)) +
      ggplot2::labs(colour = predictors[2], shape = predictors[2], fill = predictors[2])
  }
  if (length(predictors) == 3) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$facet))
  p + ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(title = plot.title, x = predictors[1], y = "Predicted Probability") +
    theme_eirm()
}

# Predicted probabilities with delta-method confidence limits, computed on the log-odds scale
marginal_effects <- function(x, predictors, conf.int = 0.95) {
  if (!is.character(predictors) || !length(predictors) %in% 1:3) {
    stop("'predictors' must name one to three predictors.", call. = FALSE)
  }
  available <- setdiff(all.vars(formula(x)[[3]]), names(grouping_factors(x$model)))
  if (is_2pl(x)) available <- union(available, all.vars(x$model$D.terms))
  unknown <- setdiff(predictors, available)
  if (length(unknown)) {
    stop("Not a predictor in the model: ", paste(unknown, collapse = ", "), ". Available: ",
         paste(available, collapse = ", "), ".", call. = FALSE)
  }

  values <- lapply(stats::setNames(available, available), function(v) {
    column <- model_variable(x, v)
    focus <- match(v, predictors)
    if (is.numeric(column)) {
      if (is.na(focus)) return(mean(column))
      if (length(unique(column)) <= 5) return(sort(unique(column)))
      if (focus == 1) return(seq(min(column), max(column), length.out = 40))
      return(mean(column) + c(-1, 0, 1) * stats::sd(column))
    }
    observed <- droplevels(as.factor(column))
    if (is.na(focus)) levels(observed)[1] else levels(observed)
  })
  # The first predictor varies fastest
  order <- c(predictors, setdiff(available, predictors))
  grid <- expand.grid(values[order], KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  for (v in available) {
    column <- model_variable(x, v)
    if (is.factor(column)) grid[[v]] <- factor(grid[[v]], levels = levels(column))
    if (is.logical(column)) grid[[v]] <- as.logical(grid[[v]])
  }

  fit <- linear_predictor(x, new_design(x, grid))
  z <- stats::qnorm((1 + conf.int) / 2)
  as_group <- function(value) if (is.numeric(value)) factor(round(value, 2)) else droplevels(as.factor(value))
  first <- grid[[predictors[1]]]
  out <- data.frame(x = if (is.numeric(first)) first else as_group(first),
                    predicted = stats::plogis(fit$estimate), std.error = fit$se,
                    conf.low = stats::plogis(fit$estimate - z * fit$se),
                    conf.high = stats::plogis(fit$estimate + z * fit$se))
  if (length(predictors) > 1) out$group <- as_group(grid[[predictors[2]]])
  if (length(predictors) > 2) out$facet <- as_group(grid[[predictors[3]]])
  out
}
