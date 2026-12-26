#' @title Estimating explanatory item response models
#' @importFrom stats as.formula binomial
#' @description
#' The eirm function estimates explanatory item response models with item-related and
#' person-related covariates. The function requires the data to be in a long format where
#' items are nested within persons (see \code{\link{eirm_long}}). If item responses are polytomous,
#' then the data has to be reformatted using the \code{\link{polyreformat}} function.
#'
#' @param formula A regression-like formula that defines item responses as a dependent
#' variable and explanatory predictors as independent predictors, either quoted or unquoted.
#' For example, "response ~ -1 + predictor1 + predictor2 + (1|person)". Use -1 in the formula
#' to avoid the estimation of an intercept parameter.
#' @param data A data frame in a long format where there are multiple rows for
#' each person (i.e., nested data). The data should involve a variable that represents
#' item responses, a variable that represents persons, and additional predictors to be
#' used for 'explaining' item responses.
#' @param engine Estimation engine: "lme4" (default for most models) for \code{\link[lme4]{glmer}}, "blme" for maximum
#' a posteriori estimation (requires the \pkg{blme} package), or "mml" for the marginal maximum
#' likelihood engine of this package. See Details.
#' @param na.action How missing data should be handled (default: "na.omit").
#' @param weights Weights to be used in the estimation.
#' @param mustart,etastart Model specification arguments for glmer. See \code{\link[lme4]{glmer}} for details.
#' Used only when engine = "blme".
#' @param cov.prior A BLME prior or list of priors with the options of "wishart" (default), "invwishart",
#' "gamma", "invgamma", or NULL to impose a prior over the covariance of the random effects. Used only
#' when engine = "blme".
#' @param fixef.prior A BLME prior of family "normal", "t", "horseshoe", or NULL (default) to impose a prior over
#' the fixed effects. Used only when engine = "blme".
#' @param control Control settings for the glmer function in lme4 (see \code{\link[lme4]{glmerControl}}).
#' Not used when engine = "mml".
#' @param discrimination Item discriminations for two-parameter (2PL) models. Either the name of a variable
#' in the data (e.g., "item") to estimate one discrimination for each of its levels, or a one-sided formula
#' (e.g., \code{~ btype}) to explain discriminations with item covariates. The default, NULL, gives
#' models of the Rasch family, where all items discriminate equally. Requires (and selects) engine = "mml".
#' @param person Name of the variable that represents persons. Only needed for models with several random
#' effects. By default, the grouping variable with the most levels is used.
#' @param quick If TRUE, the lme4 and blme engines use a faster but less accurate approximation
#' (\code{nAGQ = 0}). Useful for exploring large data sets, but not for final results.
#' @param nodes Number of quadrature points when engine = "mml".
#'
#' @details
#' The "lme4" engine handles any random-effects structure, such as random item effects or random slopes.
#' The "mml" engine integrates over a normally distributed latent trait with adaptive Gauss-Hermite quadrature. It
#' needs exactly one random intercept, for persons, is usually faster, and is the only engine that estimates
#' discriminations.
#'
#' For polytomous responses from \code{\link{polyreformat}} with adjacent-category coding, the "mml" engine estimates
#' the partial credit model with its exact likelihood, or the generalized partial credit model if
#' \code{discrimination} is given. It is the default for such data if the model has only a random intercept for
#' persons. The other engines, and \code{quick = TRUE}, approximate the partial credit model.
#'
#' With \code{discrimination}, the log-odds of a correct response are
#' \eqn{x_{pi}'\beta + a_i (\theta_p + z_p'\gamma)}{x'beta + a (theta + z'gamma)}, where the latent trait
#' \eqn{\theta} has a variance of 1. Person covariates (\eqn{z}) thus predict the latent trait, and their
#' effects are in standard deviation units of the trait that they leave unexplained.
#'
#' @return An eirm-class list with the following elements:
#' \item{eirm_formula}{The formula used for the estimation.}
#' \item{engine}{The estimation engine.}
#' \item{parameters}{Estimated easiness parameters and effects of the covariates.}
#' \item{persons}{Ability estimates for persons and other random effects (if any).}
#' \item{model}{The fitted model, which is a \code{merMod} object from lme4 unless engine = "mml".}
#' \item{discrimination}{Estimated discrimination parameters (NULL without \code{discrimination}).}
#' \item{type}{Whether each parameter belongs to items or persons. A parameter is a person parameter if its
#' predictor does not vary within persons. Only item parameters change sign when difficulty is requested.}
#' \item{person}{Name of the variable that represents persons.}
#' \item{data}{The data.}
#'
#' @seealso \code{\link{eirm-methods}} for the methods that work with the results.
#' @examples
#' data("VerbAgg")
#' mod0 <- eirm(formula = "r2 ~ -1 + situ + btype + (1|id)", data = VerbAgg)
#' print(mod0) # To get easiness parameters
#' print(mod0, difficulty = TRUE) # To get difficulty parameters
#' plot(mod0)
#'
#' \donttest{
#' # Two-parameter model with a discrimination for each item
#' mod1 <- eirm(formula = "r2 ~ -1 + item + (1|id)", data = VerbAgg, discrimination = "item")
#' print(mod1, difficulty = TRUE)
#' }
#' @export

eirm <- function(formula, data, engine = "lme4", na.action = "na.omit", weights = NULL,
                 mustart = NULL, etastart = NULL, cov.prior = "wishart", fixef.prior = NULL,
                 control = glmerControl(optimizer = "nloptwrap", calc.derivs = FALSE),
                 discrimination = NULL, person = NULL, quick = FALSE, nodes = 15) {

  if (!is.null(discrimination) && missing(engine)) engine <- "mml"
  choose_engine <- missing(engine) && engine == "lme4" && !quick && missing(control)
  if (!is.character(engine) || length(engine) != 1 || !engine %in% c("lme4", "blme", "mml")) {
    stop("'engine' must be \"lme4\", \"blme\", or \"mml\".", call. = FALSE)
  }
  if (!is.null(discrimination) && engine != "mml") {
    stop("Discriminations can only be estimated with engine = \"mml\".", call. = FALSE)
  }

  data <- as.data.frame(data)
  eirm_formula <- as.formula(formula)
  if (choose_engine && !is.null(partial_credit(eirm_formula, data))) {
    if (one_random_intercept(eirm_formula, data)) {
      engine <- "mml"
      message("Using engine = \"mml\" to estimate the partial credit model exactly.")
    } else {
      message("The lme4 engine approximates the partial credit model. See ?polyreformat for the alternatives.")
    }
  }

  # The fitting functions look these arguments up in the environment of the formula. Without this step,
  # they are not found when the formula was created outside of this function.
  formula_env <- new.env(parent = environment(eirm_formula))
  formula_env$mustart <- mustart
  formula_env$etastart <- etastart
  if (!is.null(weights)) formula_env$weights <- weights
  environment(eirm_formula) <- formula_env

  if (engine == "mml") {
    mod <- mml(eirm_formula, data, discrimination, weights, na.action, nodes)
  } else {
    # The call refers to its arguments by name, so that the fitted model does not carry a copy of the data
    fit <- quote(glmer(formula = eirm_formula, data = data, family = binomial("logit"),
                       control = control, na.action = na.action))
    if (engine == "blme") {
      if (!requireNamespace("blme", quietly = TRUE)) {
        stop("engine = \"blme\" needs the blme package. Please install it.", call. = FALSE)
      }
      fit[[1]] <- quote(blme::bglmer)
      fit$mustart <- quote(mustart)
      fit$etastart <- quote(etastart)
      fit$cov.prior <- quote(cov.prior)
      fit$fixef.prior <- quote(fixef.prior)
    }
    if (!is.null(weights)) fit$weights <- quote(weights)
    if (quick) fit$nAGQ <- 0
    mod <- eval(fit)
  }

  person <- person_factor(mod, person)
  parameters <- as.data.frame(summary(mod)$coefficients)
  colnames(parameters) <- c("Easiness", "S.E.", "z-value", "p-value")

  structure(list(eirm_formula = formula,
                 engine = engine,
                 parameters = parameters,
                 persons = ranef(mod),
                 model = mod,
                 discrimination = if (!is.null(discrimination)) mod$discrimination,
                 type = parameter_type(mod, person),
                 person = person,
                 data = data),
            class = "eirm")
}

# Is (1 | person) the only random effect?
one_random_intercept <- function(formula, data) {
  labels <- attr(stats::terms(formula, data = data), "term.labels")
  random <- labels[grepl("|", labels, fixed = TRUE)]
  length(random) == 1 && grepl("^1 \\| [^/:|+]+$", random)
}
