#' @title Methods for Explanatory IRT Models
#' @name eirm-methods
#' @description
#' Standard R functions for the results of the \code{\link{eirm}} function. They work in the same way for all
#' estimation engines.
#'
#' @param object An object returned from the \code{\link{eirm}} function.
#' @param x For \code{print}, a summary of an eirm object.
#' @param formula For \code{formula} and \code{model.frame}, an eirm object.
#' @param difficulty Whether difficulty should be used instead of easiness (default: FALSE). Only item
#' parameters change their sign. Person parameters, such as the effect of gender, stay the same.
#' @param parm Names or positions of the parameters (default: all parameters).
#' @param level Confidence level.
#' @param newdata A data frame for which to predict. By default, the data used in the estimation.
#' @param type For \code{predict}, whether to return probabilities ("response") or log-odds ("link"). For
#' \code{residuals}, the type of the residuals.
#' @param random Whether predictions should include the random effects, such as person abilities. New persons
#' and items have a random effect of zero.
#' @param nsim Number of simulated data sets.
#' @param seed A seed for the random number generator.
#' @param ... For \code{anova}, further eirm objects. Otherwise not used.
#'
#' @return \code{coef} and \code{fixef} return the estimated parameters, \code{ranef} the random effects,
#' \code{vcov} the covariance matrix of the parameters, \code{confint} Wald confidence intervals,
#' \code{logLik} the log-likelihood (which also enables \code{AIC} and \code{BIC}), \code{nobs} the number of
#' responses, \code{fitted} and \code{predict} predicted probabilities, \code{residuals} the residuals,
#' \code{simulate} a data frame with simulated responses (0 or 1), \code{anova} the same model comparison as
#' \code{\link{eirm_compare}}, and \code{summary} the parameters along with random effects and fit statistics.
#'
#' @details
#' For partial credit models (see \code{\link{polyreformat}}), \code{nobs} counts the original responses, and
#' predictions refer to \code{polyresponse}: the probability of a category if the response is either in this category or
#' in the one below it. \code{simulate} returns values for all steps of each response, with NA for those that are
#' not involved, so that they can replace \code{polyresponse} in the data.
#'
#' @examples
#' data("VerbAgg")
#' mod <- eirm("r2 ~ -1 + situ + btype + (1|id)", data = VerbAgg)
#' summary(mod)
#' confint(mod, difficulty = TRUE)
#' AIC(mod)
#' head(predict(mod))
NULL

#' @rdname eirm-methods
#' @export
coef.eirm <- function(object, difficulty = FALSE, ...) {
  fixef(object$model) * item_sign(object, difficulty)
}

#' @rdname eirm-methods
#' @export
fixef.eirm <- function(object, ...) fixef(object$model)

#' @rdname eirm-methods
#' @export
ranef.eirm <- function(object, ...) object$persons

#' @rdname eirm-methods
#' @export
vcov.eirm <- function(object, ...) as.matrix(stats::vcov(object$model))

#' @rdname eirm-methods
#' @export
confint.eirm <- function(object, parm, level = 0.95, difficulty = FALSE, ...) {
  estimate <- coef(object, difficulty = difficulty)
  half <- stats::qnorm((1 + level) / 2) * object$parameters[["S.E."]]
  out <- cbind(estimate - half, estimate + half)
  tails <- c((1 - level) / 2, (1 + level) / 2)
  dimnames(out) <- list(names(estimate), paste(format(100 * tails, trim = TRUE, digits = 3), "%"))
  if (missing(parm)) out else out[parm, , drop = FALSE]
}

#' @rdname eirm-methods
#' @export
logLik.eirm <- function(object, ...) stats::logLik(object$model)

#' @rdname eirm-methods
#' @export
nobs.eirm <- function(object, ...) stats::nobs(object$model)

#' @rdname eirm-methods
#' @export
formula.eirm <- function(x, ...) as.formula(x$eirm_formula)

#' @rdname eirm-methods
#' @export
model.frame.eirm <- function(formula, ...) stats::model.frame(formula$model)

#' @rdname eirm-methods
#' @export
predict.eirm <- function(object, newdata = NULL, type = c("response", "link"), random = TRUE, ...) {
  type <- match.arg(type)
  mod <- object$model
  if (!is_mml(mod)) {
    args <- list(mod, type = type, re.form = if (random) NULL else NA)
    if (!is.null(newdata)) args <- c(args, list(newdata = newdata, allow.new.levels = TRUE))
    return(do.call(stats::predict, args))
  }

  if (is.null(newdata)) {
    design <- list(X = mod$X, D = mod$D, offset = mod$offset)
    person <- mod$person
  } else {
    newdata <- as.data.frame(newdata)
    design <- new_design(object, newdata)
    person <- if (random) newdata[[mod$person.name]]
  }
  eta <- linear_predictor(object, design)$estimate
  if (random && !is.null(person)) {
    ability <- mod$persons[["(Intercept)"]][match(as.character(person), rownames(mod$persons))]
    ability[is.na(ability)] <- 0
    a <- if (is_2pl(object)) drop(design$D %*% mod$alpha) else 1
    eta <- eta + a * ability
  }
  names(eta) <- if (is.null(newdata)) rownames(mod$frame) else rownames(newdata)
  if (type == "response") stats::plogis(eta) else eta
}

#' @rdname eirm-methods
#' @export
fitted.eirm <- function(object, ...) predict(object, type = "response")

# Observed responses as 0 and 1
observed <- function(x) {
  if (is_mml(x$model)) return(x$model$y)
  binary_response(stats::model.response(stats::model.frame(x$model)))
}

#' @rdname eirm-methods
#' @export
residuals.eirm <- function(object, type = c("response", "pearson"), ...) {
  type <- match.arg(type)
  p <- fitted(object)
  residual <- observed(object) - p
  if (type == "pearson") residual / sqrt(p * (1 - p)) else residual
}

#' @rdname eirm-methods
#' @export
simulate.eirm <- function(object, nsim = 1, seed = NULL, ...) {
  if (!is.null(seed)) set.seed(seed)
  # New persons and items are drawn for each data set, so the random effects are not held constant
  if (!is_mml(object$model)) {
    out <- stats::simulate(object$model, nsim = nsim)
    out[] <- lapply(out, binary_response)
    return(as.data.frame(out))
  }
  mod <- object$model
  if (!is.null(mod$partial)) return(simulate_partial(object, nsim))
  eta <- predict(object, type = "link", random = FALSE)
  a <- drop(mod$D %*% mod$alpha)
  out <- lapply(seq_len(nsim), function(i) {
    trait <- stats::rnorm(nlevels(mod$person))[as.integer(mod$person)]
    stats::rbinom(length(eta), 1, stats::plogis(eta + a * trait))
  })
  names(out) <- paste0("sim_", seq_len(nsim))
  as.data.frame(out, row.names = rownames(mod$frame))
}

# Simulated responses with several categories, in the form of polyreformat(): one row for each step
simulate_partial <- function(x, nsim) {
  p <- x$model$partial
  out <- lapply(seq_len(nsim), function(i) {
    probability <- category_moments(x$model, stats::rnorm(nlevels(p$person)))$probability
    reached <- t(apply(probability, 1, cumsum))[, seq_len(p$n), drop = FALSE]
    category <- rowSums(stats::runif(nrow(reached)) > reached)
    step <- rep(seq_len(p$n), each = length(category))
    ifelse(step == category, 1, ifelse(step == category + 1, 0, NA))
  })
  names(out) <- paste0("sim_", seq_len(nsim))
  out <- as.data.frame(out, row.names = rownames(x$data)[p$rows])
  out[order(p$rows), , drop = FALSE]
}

#' @rdname eirm-methods
#' @export
summary.eirm <- function(object, difficulty = FALSE, ...) {
  check_eirm(object)
  groups <- grouping_factors(object$model)
  if (is_mml(object$model)) {
    random <- data.frame(Group = object$person, Effect = "(Intercept)", SD = person_sd(object))
  } else {
    random <- as.data.frame(lme4::VarCorr(object$model))
    random <- random[is.na(random$var2), c("grp", "var1", "sdcor")]
    names(random) <- c("Group", "Effect", "SD")
  }
  ll <- logLik(object)
  structure(list(formula = object$eirm_formula, engine = object$engine,
                 parameters = parameter_table(object, difficulty),
                 discrimination = object$discrimination,
                 random = random, groups = vapply(groups, nlevels, numeric(1)), nobs = nobs(object),
                 fit = c(logLik = as.numeric(ll), df = attr(ll, "df"), AIC = stats::AIC(ll),
                         BIC = stats::BIC(ll)),
                 difficulty = difficulty),
            class = "summary.eirm")
}

#' @rdname eirm-methods
#' @export
print.summary.eirm <- function(x, ...) {
  cat("EIRM formula:", formula_text(x$formula), "\n")
  cat("Engine:", x$engine, "\n")
  cat("Observations:", x$nobs, "  ", paste0(names(x$groups), ": ", x$groups, collapse = "  "), "\n\n")
  print(round(x$fit, 2))
  cat("\nRandom effects:\n")
  print(x$random, digits = 3, row.names = FALSE)
  cat("\nParameter estimates (item parameters represent '", if (x$difficulty) "difficulty" else "easiness",
      "'):\n", sep = "")
  stats::printCoefmat(as.matrix(x$parameters), P.values = TRUE, has.Pvalue = TRUE)
  if (!is.null(x$discrimination)) {
    cat("\nDiscriminations:\n")
    print(x$discrimination, digits = 3)
  }
  invisible(x)
}

#' @rdname eirm-methods
#' @export
anova.eirm <- function(object, ...) {
  models <- list(object, ...)
  names(models) <- vapply(as.list(substitute(list(object, ...)))[-1], deparse1, character(1))
  do.call(eirm_compare, models)
}

formula_text <- function(formula) {
  if (is.character(formula)) paste0("\"", formula, "\"") else deparse1(formula)
}
