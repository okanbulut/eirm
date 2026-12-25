#' @title Interpret the parameters of explanatory IRT models
#' @description
#' This function explains the estimated parameters of a model in terms of odds. It turns each estimate from logits
#' into an odds ratio with a confidence interval, shows by how many percent the odds increase or decrease, marks
#' significant effects, and describes the result in a sentence.
#'
#' @param x An object returned from the \code{\link{eirm}} function, or from \code{eirm_interpret} for the methods.
#' @param conf.int Confidence level for the intervals.
#' @param alpha Significance level.
#' @param outcome Description of a response that is scored as 1, to be used in the sentences (e.g., "a correct answer").
#' @param digits Number of decimals.
#' @param sentences Whether to print the sentences below the table.
#' @param ... Not used.
#'
#' @details
#' Estimates from explanatory IRT models are in logits, i.e., log-odds. The odds are the probability of a
#' response divided by the probability of no response. The exponential of an estimate has one of the following
#' meanings, shown in the column \code{meaning}:
#' \describe{
#' \item{odds}{Intercepts, and all levels of a factor in a model without an intercept (e.g., the items in a Rasch
#' model): the odds themselves, for a person with an average ability, when all other predictors are zero or at
#' their reference level. The column \code{probability} shows the same as a probability.}
#' \item{odds ratio}{Effects: the odds are multiplied by this value, compared with the reference level or for each
#' increase of one unit. A value of 1 means no effect, 2 means that the odds double, and 0.5 that they are cut in half.}
#' \item{ratio of odds ratios}{Interactions: the effect of one predictor is multiplied by this value.}
#' \item{latent trait}{Person parameters in models with discriminations. They are differences on the latent trait
#' in standard deviation units, and thus not odds.}
#' }
#' Odds ratios compare responses of the same person (or of persons with the same remaining ability). They describe the
#' easiness of items: values above 1 mean that a response becomes more likely. Odds ratios are not ratios of
#' probabilities, so "twice the odds" does not mean "twice as likely". See \code{\link{marginalplot}} for probabilities.
#'
#' The p-value tests whether an estimate differs from 0 logits. For odds, this means whether they differ from 1 (i.e., a
#' probability of 50\%), which is rarely of interest.
#'
#' @return A data frame of class \code{eirm_interpret} with one row for each parameter. The \code{plot} method
#' returns a ggplot2 object.
#'
#' @examples
#' data("VerbAgg")
#' mod <- eirm("r2 ~ -1 + btype + situ + Gender + (1|id)", data = VerbAgg)
#' effects <- eirm_interpret(mod, outcome = "an aggressive response")
#' effects
#' plot(effects)
#' @export

eirm_interpret <- function(x, conf.int = 0.95, alpha = 0.05, outcome = "a response of 1") {
  check_eirm(x)
  parameters <- x$parameters
  roles <- parameter_roles(x)
  estimate <- parameters[["Easiness"]]
  half <- stats::qnorm((1 + conf.int) / 2) * parameters[["S.E."]]
  p <- parameters[["p-value"]]

  on_trait <- is_2pl(x) & x$type == "person"
  meaning <- unname(ifelse(on_trait, "latent trait", roles$meaning))
  odds <- ifelse(on_trait, NA, exp(estimate))
  significant <- !is.na(p) & p < alpha
  effect <- !meaning %in% "odds"
  direction <- ifelse(!significant, "not significant", ifelse(estimate > 0, "increase", "decrease"))

  out <- data.frame(
    parameter = rownames(parameters), type = unname(x$type), meaning = meaning,
    logit = estimate, odds = odds,
    conf.low = ifelse(on_trait, NA, exp(estimate - half)),
    conf.high = ifelse(on_trait, NA, exp(estimate + half)),
    change = ifelse(effect, 100 * (odds - 1), NA),
    probability = ifelse(meaning == "odds", stats::plogis(estimate), NA),
    p.value = p, significant = significant, direction = ifelse(effect, direction, NA),
    interpretation = NA_character_)
  out$interpretation <- vapply(seq_len(nrow(out)), function(i) {
    describe_effect(out[i, ], roles$subject[i], roles$comparison[i], outcome)
  }, character(1))
  structure(out, class = c("eirm_interpret", "data.frame"), conf.int = conf.int, alpha = alpha, outcome = outcome)
}

# What does each coefficient stand for? Compares the design matrix with the predictors, so that this does not
# depend on the names of the coefficients or on the contrasts.
parameter_roles <- function(x) {
  mod <- x$model
  frame <- stats::model.frame(mod)
  if (is_mml(mod)) {
    tt <- mod$terms
    contrasts <- mod$contrasts
  } else {
    tt <- stats::terms(mod, fixed.only = TRUE)
    contrasts <- attr(getME(mod, "X"), "contrasts")
  }
  X <- stats::model.matrix(stats::delete.response(tt), frame, contrasts.arg = contrasts)
  assign <- attr(X, "assign")
  labels <- attr(tt, "term.labels")
  order <- attr(tt, "order")

  roles <- lapply(seq_len(ncol(X)), function(j) {
    name <- colnames(X)[j]
    if (assign[j] == 0) return(c("odds", "the reference level", ""))
    label <- labels[assign[j]]
    if (order[assign[j]] > 1) return(c("ratio of odds ratios", name, ""))

    variable <- gsub("^`|`$", "", label)
    value <- if (variable %in% names(frame)) frame[[variable]] else NULL
    if (is.null(value) || is.numeric(value) || !is.null(dim(value))) return(c("odds ratio", variable, "unit"))

    value <- as.factor(value)
    first <- match(levels(value), value)
    first <- first[!is.na(first)]
    codes <- X[first, assign == assign[j], drop = FALSE]
    code <- X[first, j]
    level <- as.character(value[first])
    if (!all(code %in% 0:1) || sum(code) != 1) return(c("odds ratio", name, "contrast"))
    reference <- level[rowSums(abs(codes)) == 0]
    if (length(reference) == 1) {
      c("odds ratio", paste0(variable, " = ", level[code == 1]), reference)
    } else {
      c("odds", paste0(variable, " = ", level[code == 1]), "")
    }
  })
  roles <- as.data.frame(do.call(rbind, roles))
  names(roles) <- c("meaning", "subject", "comparison")
  roles[match(names(fixef(mod)), colnames(X)), ]
}

describe_effect <- function(row, subject, comparison, outcome) {
  number <- function(v) formatC(v, format = "f", digits = if (abs(v) < 0.1) 3 else 2, big.mark = ",")
  uncertain <- if (row$significant) "" else ", but this difference is not statistically significant"

  if (row$meaning == "odds") {
    return(paste0("For ", subject, ", the odds of ", outcome, " are ", number(row$odds),
                  " for a person of average ability, a probability of ", round(100 * row$probability), "%."))
  }
  compared <- switch(comparison, unit = "for each increase of one unit", contrast = "for each unit of this contrast",
                     paste0("compared with ", comparison))
  if (row$meaning == "latent trait") {
    return(paste0(subject, ": the latent trait is ", number(abs(row$logit)), " standard deviations ",
                  if (row$logit > 0) "higher " else "lower ", compared, uncertain, "."))
  }
  if (row$meaning == "ratio of odds ratios") {
    return(paste0(subject, " (interaction): the effect of one predictor on the odds is multiplied by ",
                  number(row$odds), if (row$significant) "." else ", but this is not statistically significant."))
  }

  size <- if (row$change >= 100) {
    paste0(number(row$odds), " times as high ")
  } else {
    paste0(round(abs(row$change)), "% ", if (row$change > 0) "higher " else "lower ")
  }
  consequence <- if (row$significant && row$type == "item" && comparison != "contrast") {
    if (row$logit > 0) ", which makes items easier" else ", which makes items more difficult"
  } else ""
  paste0(subject, ": the odds of ", outcome, " are ", size, compared, consequence, uncertain, ".")
}

significance_stars <- function(p) {
  as.character(cut(p, c(-Inf, 0.001, 0.01, 0.05, Inf), labels = c("***", "**", "*", ""), right = FALSE))
}

#' @rdname eirm_interpret
#' @export
print.eirm_interpret <- function(x, digits = 3, sentences = TRUE, ...) {
  number <- function(v) ifelse(is.na(v), "", formatC(v, format = "f", digits = digits))
  level <- paste0(format(100 * attr(x, "conf.int")), "% CI")
  table <- data.frame(
    Logit = number(x$logit), Odds = number(x$odds),
    CI = ifelse(is.na(x$odds), "", paste0("[", number(x$conf.low), ", ", number(x$conf.high), "]")),
    Change = ifelse(is.na(x$change), "", paste0(ifelse(x$change > 0, "+", ""), round(x$change), "%")),
    p = format.pval(x$p.value, digits = 2, eps = 0.001), Sig = significance_stars(x$p.value),
    Meaning = x$meaning, row.names = x$parameter)
  names(table)[c(2, 3, 5, 6)] <- c("exp(Logit)", level, "p-value", "")

  cat("Interpretation of the parameters\n\n")
  lines <- utils::capture.output(print(table))
  # Green for effects that increase the odds, red for those that decrease them, grey for the rest
  colour <- c(increase = "32", decrease = "31", `not significant` = "90")[x$direction]
  if (length(lines) == nrow(x) + 1) lines <- c(lines[1], highlight(lines[-1], colour))
  cat(lines, sep = "\n")
  cat("\nSignificance: *** p < 0.001, ** p < 0.01, * p < 0.05\n")
  if (sentences) {
    cat("\n")
    text <- lapply(x$interpretation, strwrap, width = max(40, getOption("width") - 2), prefix = "  ", initial = "- ")
    for (i in seq_along(text)) cat(highlight(text[[i]], colour[i]), sep = "\n")
  }
  invisible(x)
}

# Colour lines if the console supports it
highlight <- function(lines, colour) {
  supported <- getOption("eirm.colour", sink.number() == 0 && !nzchar(Sys.getenv("NO_COLOR")) &&
                           !isTRUE(getOption("knitr.in.progress")) &&
                           ((isatty(stdout()) && !Sys.getenv("TERM") %in% c("", "dumb")) ||
                              nzchar(Sys.getenv("RSTUDIO_CONSOLE_COLOR"))))
  if (!supported) return(lines)
  ifelse(is.na(colour), lines, paste0("\033[", colour, "m", lines, "\033[39m"))
}

#' @rdname eirm_interpret
#' @export
plot.eirm_interpret <- function(x, ...) {
  effects <- x[!x$meaning %in% c("odds", "latent trait"), ]
  class(effects) <- "data.frame"
  if (!nrow(effects)) {
    stop("The model has no odds ratios to plot. See ?marginalplot for probabilities.", call. = FALSE)
  }
  effects$parameter <- factor(effects$parameter, levels = rev(effects$parameter))
  effects$direction <- factor(effects$direction, levels = c("increase", "decrease", "not significant"),
                              labels = c("Higher odds", "Lower odds", "Not significant"))
  ggplot(effects, aes(x = .data$odds, y = .data$parameter, colour = .data$direction)) +
    ggplot2::geom_vline(xintercept = 1, colour = eirm_colours[["grey"]], linewidth = 0.4) +
    ggplot2::geom_segment(aes(x = .data$conf.low, xend = .data$conf.high, yend = .data$parameter),
                          linewidth = 0.9, alpha = 0.6) +
    ggplot2::geom_point(size = 2.8) +
    ggplot2::scale_x_log10() +
    ggplot2::scale_colour_manual(values = c("Higher odds" = "#2E8B7A", "Lower odds" = eirm_colours[["accent"]],
                                            "Not significant" = eirm_colours[["grey"]])) +
    ggplot2::labs(x = paste("Odds ratio for", attr(x, "outcome"), "(log scale)"), y = NULL, colour = NULL,
                  title = "Odds Ratios") +
    theme_eirm()
}
