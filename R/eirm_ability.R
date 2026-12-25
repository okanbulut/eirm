#' @title Ability estimates with standard errors and reliability
#' @description
#' This function returns the estimated ability of each person in a model estimated with the \code{\link{eirm}}
#' function.
#'
#' @param x An object returned from the \code{\link{eirm}} function, or from \code{eirm_ability} for \code{print}.
#' @param covariates Whether to add the effects of person covariates in the model (e.g., gender) to the
#' estimates. By default, estimates show how persons differ from others with the same covariates.
#' @param person Name of the random effect that represents persons, if it is not the one used in the estimation.
#' @param ... Other arguments for printing.
#'
#' @details
#' Estimates are conditional modes for the "lme4" and "blme" engines and expected a posteriori (EAP) estimates
#' for the "mml" engine. Reliability is the marginal reliability, 1 - mean(se^2) / variance, where the variance is
#' the estimated variance of the latent trait (after accounting for person covariates).
#'
#' @return A data frame of class \code{eirm_ability} with the person, ability, and standard error (se). The
#' attribute \code{reliability} contains the marginal reliability.
#'
#' @examples
#' data("VerbAgg")
#' mod <- eirm("r2 ~ -1 + btype + situ + (1|id)", data = VerbAgg)
#' ability <- eirm_ability(mod)
#' head(ability)
#' attr(ability, "reliability")
#' @export

eirm_ability <- function(x, covariates = FALSE, person = NULL, ...) {
  check_eirm(x)
  person <- if (is.null(person)) x$person else person_factor(x$model, person)
  out <- person_table(x, person)
  variance <- if (person == x$person) {
    person_sd(x)^2
  } else {
    as.matrix(lme4::VarCorr(x$model)[[person]])["(Intercept)", "(Intercept)"]
  }
  reliability <- 1 - mean(out$se^2) / variance
  if (covariates) {
    persons <- names(x$type)[x$type == "person"]
    X <- design_matrix(x$model)[, persons, drop = FALSE]
    ids <- grouping_factors(x$model)[[person]]
    first <- match(out$person, as.character(ids))
    out$ability <- out$ability + drop(X[first, , drop = FALSE] %*% fixef(x)[persons])
  }
  structure(out, class = c("eirm_ability", "data.frame"), reliability = max(reliability, 0))
}

#' @rdname eirm_ability
#' @export
print.eirm_ability <- function(x, ...) {
  reliability <- attr(x, "reliability")
  if (!is.null(reliability)) cat("Marginal reliability:", format(round(reliability, 3)), "\n\n")
  class(x) <- "data.frame"
  print(utils::head(x, 10), ...)
  if (nrow(x) > 10) cat("...", nrow(x) - 10, "more persons\n")
  invisible(x)
}
