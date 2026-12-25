#' @title Treatment effects that vary across items
#' @description
#' This function estimates how the effect of a treatment (or any other difference between two groups of persons)
#' varies across items, i.e., item-level heterogeneous treatment effects.
#'
#' @param data A data frame in a long format.
#' @param response,item,person Names of the variables that contain the responses (two categories), items, and persons.
#' @param treatment Name of the treatment variable, which must have two values. The second one (or the higher one)
#' is the treatment condition.
#' @param covariates Names of further predictors.
#' @param conf.int Confidence level for the intervals.
#' @param ... Other arguments for \code{\link{eirm}}, or not used in the methods.
#' @param x An object returned from \code{eirm_hte}.
#'
#' @details
#' The model includes random effects of items and lets the treatment effect vary across them:
#' \code{response ~ treatment + (1|person) + (1 + treatment|item)}. It is compared with a model where the treatment
#' effect is the same for all items. The p-value of this test accounts for the fact that a variance
#' cannot be negative, with an equal mixture of chi-square distributions with 1 and 2 degrees of freedom.
#'
#' The prediction interval shows the range of treatment effects that one can expect for other items of the same kind.
#'
#' @references
#' Gilbert, J. B., Himmelsbach, Z., Soland, J., Joshi, M., & Domingue, B. W. (2024). Estimating heterogeneous
#' treatment effects with item-level outcome data: Insights from item response theory. \emph{arXiv:2405.00161}.
#'
#' @return A list of class \code{eirm_hte} with the average treatment effect (average), the standard deviation of the effects
#' across items (sd), the prediction interval (prediction), the test of heterogeneity (test), the effect for each item (items),
#' and the two models (model, constant). All effects are in logits.
#'
#' @examples
#' \donttest{
#' set.seed(1)
#' d <- eirm_simulate(n.persons = 300, n.items = 15, group.effect = 0.3, dif = rnorm(15, 0, 0.5))
#' hte <- eirm_hte(d, response = "response", item = "item", person = "person", treatment = "group")
#' hte
#' plot(hte)
#' }
#' @export

eirm_hte <- function(data, response, item, person, treatment, covariates = NULL, conf.int = 0.95, ...) {
  data <- as.data.frame(data)
  vars <- c(response, item, person, treatment, covariates)
  unknown <- setdiff(vars, names(data))
  if (length(unknown)) stop("Not in the data: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  if (".treatment" %in% covariates) stop("Please rename the variable '.treatment'.", call. = FALSE)
  data <- data[stats::complete.cases(data[vars]), vars]
  condition <- droplevels(as.factor(data[[treatment]]))
  if (nlevels(condition) != 2) stop("'", treatment, "' must have two values.", call. = FALSE)
  data$.treatment <- as.integer(condition) - 1
  data[[item]] <- as.factor(data[[item]])

  quoted <- function(v) paste0("`", v, "`")
  fixed <- paste(c(paste(quoted(response), "~ .treatment"), if (length(covariates)) quoted(covariates),
                   paste0("(1 | ", quoted(person), ")")), collapse = " + ")
  model <- eirm(paste0(fixed, " + (1 + .treatment | ", quoted(item), ")"), data = data, person = person, ...)
  constant <- eirm(paste0(fixed, " + (1 | ", quoted(item), ")"), data = data, person = person, ...)

  z <- stats::qnorm((1 + conf.int) / 2)
  estimate <- fixef(model)[[".treatment"]]
  se <- model$parameters[".treatment", "S.E."]
  spread <- sqrt(as.matrix(lme4::VarCorr(model$model)[[item]])[".treatment", ".treatment"])
  chisq <- max(0, 2 * as.numeric(logLik(model) - logLik(constant)))
  p <- mean(stats::pchisq(chisq, 1:2, lower.tail = FALSE))

  effects <- model$persons[[item]]
  column <- match(".treatment", names(effects))
  deviation <- effects[[column]]
  deviation_se <- sqrt(attr(effects, "postVar")[column, column, ])
  items <- data.frame(item = rownames(effects), effect = estimate + deviation, se = deviation_se,
                      conf.low = estimate + deviation - z * deviation_se,
                      conf.high = estimate + deviation + z * deviation_se)
  structure(list(average = c(estimate = estimate, se = se, conf.low = estimate - z * se,
                             conf.high = estimate + z * se),
                 sd = spread,
                 prediction = estimate + c(-1, 1) * z * sqrt(se^2 + spread^2),
                 test = c(Chisq = chisq, p.value = p), items = items,
                 levels = levels(condition), conf.int = conf.int, model = model, constant = constant),
            class = "eirm_hte")
}

#' @rdname eirm_hte
#' @export
print.eirm_hte <- function(x, ...) {
  percent <- paste0(format(100 * x$conf.int), "%")
  number <- function(v) formatC(v, format = "f", digits = 3)
  cat("Treatment effect across items (", x$levels[2], " compared with ", x$levels[1], ", in logits)\n\n", sep = "")
  cat("Average effect: ", number(x$average[["estimate"]]), " (S.E. = ", number(x$average[["se"]]), ", ", percent,
      " CI ", number(x$average[["conf.low"]]), " to ", number(x$average[["conf.high"]]), ")\n", sep = "")
  cat("SD of the effect across items:", number(x$sd), "\n")
  cat(percent, " prediction interval for a new item: ", number(x$prediction[1]), " to ", number(x$prediction[2]),
      "\n", sep = "")
  cat("Test of heterogeneity: Chisq = ", number(x$test[["Chisq"]]), ", p = ",
      format.pval(x$test[["p.value"]], digits = 3, eps = 1e-4), "\n", sep = "")
  invisible(x)
}

#' @rdname eirm_hte
#' @export
plot.eirm_hte <- function(x, ...) {
  items <- x$items
  items$item <- factor(items$item, levels = items$item[order(items$effect)])
  band <- data.frame(low = x$average[["conf.low"]], high = x$average[["conf.high"]])
  ggplot(items, aes(x = .data$effect, y = .data$item)) +
    ggplot2::geom_rect(aes(xmin = .data$low, xmax = .data$high, ymin = -Inf, ymax = Inf), data = band,
                       inherit.aes = FALSE, fill = eirm_colours[["light"]], alpha = 0.4) +
    ggplot2::geom_vline(xintercept = 0, colour = eirm_colours[["grey"]], linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = x$average[["estimate"]], colour = eirm_colours[["accent"]], linewidth = 0.7) +
    ggplot2::geom_segment(aes(x = .data$conf.low, xend = .data$conf.high, yend = .data$item),
                          colour = eirm_colours[["blue"]], linewidth = 0.8, alpha = 0.6) +
    ggplot2::geom_point(colour = eirm_colours[["navy"]], size = 2.4) +
    ggplot2::labs(x = "Treatment effect in logits", y = NULL, title = "Treatment Effects by Item",
                  subtitle = "The orange line and shaded area show the average effect and its confidence interval") +
    theme_eirm()
}
