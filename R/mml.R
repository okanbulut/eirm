# Marginal maximum likelihood engine for models with one random person intercept.
#
# The log-odds of a response in row j by person p are
#   x_j'beta + a_j * (z_p + w_p'gamma),   z_p ~ N(0, 1),   a_j = d_j'alpha
# Without a discrimination model, a is a single value: the standard deviation of the person intercept,
# and person covariates are part of x. Parameters are ordered as c(beta and gamma, alpha).
#
# For responses from polyreformat() with adjacent-category coding, these are the log-odds of category k instead of
# k - 1. The categories of a response are then estimated jointly, as in the (generalized) partial credit model.

mml <- function(formula, data, discrimination = NULL, weights = NULL, na.action = "na.omit", nodes = 15) {

  if (!is.numeric(nodes) || length(nodes) != 1 || nodes < 5) {
    stop("'nodes' must be a number of at least 5.", call. = FALSE)
  }
  D <- discrimination_design(discrimination, data)

  steps <- partial_credit(formula, data)
  original <- data
  # The likelihood of a response involves all steps of the item, also those that were coded as missing
  if (!is.null(steps)) data$polyresponse[steps$used & is.na(data$polyresponse)] <- 0

  parse <- quote(lme4::glFormula(formula, data = data, family = binomial("logit"), na.action = na.action))
  if (!is.null(weights)) parse$weights <- quote(weights)
  parsed <- eval(parse)
  if (length(parsed$reTrms$cnms) != 1 || !identical(parsed$reTrms$cnms[[1]], "(Intercept)")) {
    stop("engine = \"mml\" needs exactly one random intercept, for persons, such as (1|id). ",
         "Use engine = \"lme4\" for other random effects.", call. = FALSE)
  }

  if (!is.null(steps)) {
    # Missing predictors can remove some of the steps of a response, and then the response cannot be used
    rows <- match(rownames(parsed$fr), rownames(data))
    complete <- tabulate(steps$unit[rows], max(steps$unit)) == steps$n
    if (!all(complete[steps$unit[rows]])) {
      data$polyresponse[!complete[steps$unit]] <- NA
      parsed <- eval(parse)
      rows <- match(rownames(parsed$fr), rownames(data))
    }
  }

  frame <- parsed$fr
  X <- parsed$X
  y <- binary_response(stats::model.response(frame))
  person <- parsed$reTrms$flist[[1]]
  w <- stats::model.weights(frame)
  if (is.null(w)) w <- rep(1, length(y))
  offset <- stats::model.offset(frame)
  if (is.null(offset)) offset <- rep(0, length(y))

  if (is.null(D)) {
    D <- matrix(1, nrow(X), 1, dimnames = list(NULL, "SD"))
    latent <- rep(FALSE, ncol(X))
  } else {
    D_info <- attributes(D)
    D <- D[match(rownames(frame), rownames(data)), , drop = FALSE]
    latent <- column_type(X, person) == "person"
    if (any(latent) && absorbs_intercept(X[, latent, drop = FALSE])) {
      stop("Please put the item variables before the person variables in the formula, or remove -1.",
           call. = FALSE)
    }
  }

  # Rows with a response, and the arrangement of the rows for the likelihood
  observed <- rep(TRUE, length(y))
  sorted <- seq_along(y)
  partial <- NULL
  if (!is.null(steps)) {
    observed <- !is.na(original$polyresponse[rows])
    sorted <- order(steps$step[rows], steps$unit[rows])
    units <- length(sorted) / steps$n
    partial <- list(n = steps$n, category = steps$category[steps$unit[rows][sorted[seq_len(units)]]])
  }
  objective_at <- function(center, spread) {
    mml_objective(X[sorted, , drop = FALSE], y[sorted], D[sorted, , drop = FALSE], as.integer(person)[sorted],
                  w[sorted], offset[sorted], latent, quadrature, center, spread, partial)
  }

  # Starting values: a regression that ignores persons, and equal discriminations
  start <- suppressWarnings(stats::glm.fit(X[observed, , drop = FALSE], y[observed], w[observed],
                                           offset = offset[observed], family = binomial()))$coefficients
  start[is.na(start)] <- 0
  alpha <- qr.coef(qr(D), rep(1, nrow(D)))
  if (anyNA(alpha)) {
    stop("The discrimination model has redundant predictors.", call. = FALSE)
  }

  # Adaptive quadrature: place the nodes of each person around their own ability, which is estimated from the
  # previous round. This keeps a small number of nodes accurate, no matter how many items there are.
  quadrature <- gauss_hermite(nodes)
  center <- rep(0, nlevels(person))
  spread <- rep(1, nlevels(person))
  par <- c(start, alpha)
  previous <- -Inf
  for (round in 1:10) {
    objective <- objective_at(center, spread)
    opt <- stats::nlminb(par, objective$fn, objective$gr,
                         control = list(iter.max = 1000, eval.max = 2000, rel.tol = if (round == 1) 1e-6 else 1e-9))
    par <- opt$par
    if (abs(opt$objective - previous) < 1e-4) break
    previous <- opt$objective
    scores <- objective$scores(par)
    center <- scores$mean
    spread <- pmax(scores$sd, 1e-3)
  }
  if (opt$convergence != 0) {
    warning("The estimation may not have converged: ", opt$message, call. = FALSE)
  }

  # The direction of the latent trait is arbitrary, so let items discriminate positively
  is_alpha <- seq_along(par) > ncol(X)
  if (mean(D %*% par[is_alpha]) < 0) {
    flipped <- is_alpha | c(latent, rep(FALSE, ncol(D)))
    par[flipped] <- -par[flipped]
    objective <- objective_at(-center, spread)
  }
  names(par) <- c(colnames(X), colnames(D))

  hessian <- stats::optimHess(par, objective$fn, objective$gr)
  vcov <- tryCatch(solve(hessian), error = function(e) NULL)
  if (is.null(vcov) || any(diag(vcov) <= 0)) {
    extreme <- !is.null(discrimination) && max(abs(par[is_alpha])) > 10
    warning("Standard errors could not be computed. ",
            if (extreme) "At least one discrimination is extremely large, which can happen in small samples. ",
            "The model may be too complex for the data.", call. = FALSE)
    vcov <- matrix(NA_real_, length(par), length(par))
  }
  dimnames(vcov) <- list(names(par), names(par))

  scores <- objective$scores(par)
  scale <- if (is.null(discrimination)) par[[length(par)]] else 1
  persons <- data.frame(scores$mean * scale, row.names = levels(person))
  names(persons) <- "(Intercept)"
  attr(persons, "postVar") <- array((scores$sd * scale)^2, c(1, 1, nrow(persons)))

  fixed <- fixed_terms(formula, data)
  if (!is.null(partial)) {
    # Everything that is needed to calculate the probabilities of the categories
    partial <- c(partial, list(X = X[sorted, , drop = FALSE], D = D[sorted, , drop = FALSE], offset = offset[sorted],
                               person = person[sorted[seq_len(units)]], rows = rows[sorted]))
  }
  alpha_table <- wald_table(par[is_alpha], vcov[is_alpha, is_alpha, drop = FALSE])
  names(alpha_table)[1] <- "Discrimination"

  structure(list(beta = par[!is_alpha], alpha = par[is_alpha], vcov.full = vcov,
                 logLik = -objective$fn(par), latent = latent, two.parameter = !is.null(discrimination),
                 discrimination = alpha_table[, 1:2],
                 X = X[observed, , drop = FALSE], D = D[observed, , drop = FALSE], y = y[observed],
                 weights = w[observed], offset = offset[observed], frame = frame[observed, , drop = FALSE],
                 partial = partial, person = person[observed], person.name = names(parsed$reTrms$flist)[1],
                 persons = persons, scale = scale, nodes = nodes, convergence = opt$convergence,
                 terms = fixed$terms, xlevels = fixed$xlevels, contrasts = attr(X, "contrasts"),
                 D.terms = if (!is.null(discrimination)) D_info$model.terms,
                 D.xlevels = if (!is.null(discrimination)) D_info$model.xlevels,
                 D.contrasts = if (!is.null(discrimination)) D_info$contrasts),
            class = "eirm_mml")
}

# Negative log-likelihood, its gradient, and the posterior distribution of the latent trait. Each person has
# their own quadrature nodes: center + spread * nodes.
#
# `partial` describes responses with several categories: the number of steps and the observed category (0, 1, ...).
# The rows are then sorted by step and response, so that each step is a block with one row for each response.
mml_objective <- function(X, y, D, person, w, offset, latent, quadrature, center, spread, partial = NULL) {
  n_persons <- length(center)
  nodes <- matrix(quadrature$nodes, n_persons, length(quadrature$nodes), byrow = TRUE)
  z <- center + spread * nodes
  log_weights <- matrix(quadrature$log.weights, n_persons, ncol(z), byrow = TRUE) +
    nodes^2 / 2 - z^2 / 2 + log(spread)
  z_rows <- z[person, , drop = FALSE]
  sign <- 2 * y - 1
  weighted <- any(w != 1)
  if (!is.null(partial)) {
    responses <- seq_along(partial$category)
    response_person <- person[responses]
    response_w <- w[responses]
    passed <- as.numeric(rep(partial$category, partial$n) >= rep(seq_len(partial$n), each = length(responses)))
  } else {
    response_person <- person
    response_w <- w
  }
  n_beta <- ncol(X)
  X_item <- X[, !latent, drop = FALSE]
  X_person <- X[, latent, drop = FALSE]
  last <- list(par = NULL)

  # nlminb asks for the value and the gradient separately, so keep the last evaluation
  evaluate <- function(par) {
    if (identical(par, last$par)) return(last)
    beta <- par[seq_len(n_beta)]
    a <- drop(D %*% par[-seq_len(n_beta)])
    trait <- drop(X_person %*% beta[latent])
    eta <- a * z_rows + (drop(X_item %*% beta[!latent]) + offset + a * trait)
    if (is.null(partial)) {
      loglik <- stats::plogis(sign * eta, log.p = TRUE)
      # Observed minus expected response
      residual <- -sign * expm1(loglik)
    } else {
      categories <- category_probabilities(eta, partial$n)
      loglik <- categories$log.probability(partial$category)
      residual <- passed - categories$reached
    }
    joint <- rowsum(if (weighted) response_w * loglik else loglik, response_person, reorder = TRUE) + log_weights
    peak <- joint[cbind(seq_len(n_persons), max.col(joint, "first"))]
    posterior <- exp(joint - peak)
    total <- rowSums(posterior)
    last <<- list(par = par, a = a, trait = trait, residual = residual, posterior = posterior / total,
                  value = -sum(peak + log(total)))
    last
  }

  list(
    fn = function(par) evaluate(unname(par))$value,
    gr = function(par) {
      e <- evaluate(unname(par))
      # Weighted by the posterior of the person
      residual <- w * e$residual * e$posterior[person, , drop = FALSE]
      r0 <- rowSums(residual)
      r1 <- rowSums(residual * z_rows)
      beta <- numeric(n_beta)
      beta[!latent] <- crossprod(X_item, r0)
      beta[latent] <- crossprod(X_person, e$a * r0)
      -c(beta, crossprod(D, r1 + e$trait * r0))
    },
    scores = function(par) {
      posterior <- evaluate(unname(par))$posterior
      mean <- rowSums(posterior * z)
      list(mean = mean, sd = sqrt(pmax(rowSums(posterior * (z - mean)^2), 0)))
    }
  )
}

# Probabilities of response categories 0, ..., n from the log-odds of neighbouring categories. The rows of `eta` are
# sorted by step, with one row for each response. `reached` has the same shape as `eta` and contains the
# probability that the response is in the category above a step, or in a higher one.
category_probabilities <- function(eta, n) {
  eta <- as.matrix(eta)
  size <- nrow(eta) / n
  block <- function(k) seq_len(size) + (k - 1) * size
  cumulative <- eta
  for (k in seq_len(n)[-1]) cumulative[block(k), ] <- cumulative[block(k - 1), , drop = FALSE] + eta[block(k), , drop = FALSE]
  peak <- matrix(0, size, ncol(eta))
  for (k in seq_len(n)) peak <- pmax(peak, cumulative[block(k), , drop = FALSE])
  total <- exp(-peak)
  for (k in seq_len(n)) total <- total + exp(cumulative[block(k), , drop = FALSE] - peak)
  log_total <- peak + log(total)

  reached <- eta
  above <- 0
  for (k in rev(seq_len(n))) {
    above <- above + exp(cumulative[block(k), , drop = FALSE] - log_total)
    reached[block(k), ] <- above
  }
  list(reached = reached,
       log.probability = function(category) {
         out <- -log_total
         for (k in seq_len(n)) {
           here <- which(category == k)
           out[here, ] <- out[here, , drop = FALSE] + cumulative[here + (k - 1) * size, , drop = FALSE]
         }
         out
       })
}

# The steps of polytomous responses if the data come from polyreformat() with adjacent-category coding, or NULL.
partial_credit <- function(formula, data) {
  if (length(formula) != 3 || !identical(formula[[2]], quote(polyresponse)) ||
      !all(c("polyresponse", "polycategory", "polyid") %in% names(data))) return(NULL)
  category <- droplevels(as.factor(data$polycategory))
  n <- nlevels(category)
  if (n < 2 || anyNA(category) || anyNA(data$polyid)) return(NULL)
  step <- as.integer(category)
  unit <- match(data$polyid, unique(data$polyid))
  if (anyDuplicated(cbind(unit, step))) return(NULL)

  # In category k, step k was passed and step k + 1 was not. All other steps are missing.
  y <- binary_response(data$polyresponse[!is.na(data$polyresponse)])
  seen_unit <- unit[!is.na(data$polyresponse)]
  seen_step <- step[!is.na(data$polyresponse)]
  observed <- category_counts <- rep(0, max(unit))
  observed[unique(seen_unit)] <- 1
  category_counts[seen_unit[y == 1]] <- seen_step[y == 1]
  expected <- (step == category_counts[unit] | step == category_counts[unit] + 1) & observed[unit] == 1
  passed <- rep(NA_real_, length(step))
  passed[!is.na(data$polyresponse)] <- y
  if (!identical(expected, !is.na(passed)) || any(passed[expected] != (step == category_counts[unit])[expected])) {
    return(NULL)
  }
  if (any(tabulate(unit) != n)) {
    warning("The partial credit model is only approximated, because some rows from polyreformat() are missing. ",
            "Please keep the rows with a missing 'polyresponse'.", call. = FALSE)
    return(NULL)
  }
  list(n = n, unit = unit, step = step, category = category_counts, used = observed[unit] == 1)
}

# Expected value, variance, and probabilities of the categories at the estimated abilities (or at `trait`)
category_moments <- function(mod, trait = mod$persons[["(Intercept)"]] / mod$scale) {
  p <- mod$partial
  a <- drop(p$D %*% mod$alpha)
  latent <- mod$latent
  eta <- drop(p$X[, !latent, drop = FALSE] %*% mod$beta[!latent]) + p$offset +
    a * (rep(trait[as.integer(p$person)], p$n) + drop(p$X[, latent, drop = FALSE] %*% mod$beta[latent]))
  reached <- matrix(category_probabilities(eta, p$n)$reached, ncol = p$n)
  probability <- cbind(1, reached) - cbind(reached, 0)
  expected <- rowSums(reached)
  list(expected = expected, variance = drop(probability %*% (0:p$n)^2) - expected^2, probability = probability)
}

# Gauss-Hermite quadrature for a standard normal density (Golub & Welsch, 1969)
gauss_hermite <- function(n) {
  jacobi <- matrix(0, n, n)
  i <- seq_len(n - 1)
  jacobi[cbind(i, i + 1)] <- jacobi[cbind(i + 1, i)] <- sqrt(i)
  e <- eigen(jacobi, symmetric = TRUE)
  weights <- pmax(e$vectors[1, ]^2, .Machine$double.xmin)
  list(nodes = e$values, log.weights = log(weights))
}

discrimination_design <- function(discrimination, data) {
  if (is.null(discrimination)) return(NULL)
  one_per_level <- is.character(discrimination)
  if (one_per_level) {
    if (length(discrimination) != 1 || !discrimination %in% names(data)) {
      stop("'discrimination' must be the name of a variable in the data or a one-sided formula.",
           call. = FALSE)
    }
    data[[discrimination]] <- as.factor(data[[discrimination]])
    formula <- stats::reformulate(paste0("`", discrimination, "`"), intercept = FALSE)
  } else if (inherits(discrimination, "formula") && length(discrimination) == 2) {
    formula <- discrimination
  } else {
    stop("'discrimination' must be the name of a variable in the data or a one-sided formula.", call. = FALSE)
  }
  frame <- stats::model.frame(formula, data, na.action = stats::na.pass, drop.unused.levels = TRUE)
  if (anyNA(frame)) stop("The predictors of 'discrimination' have missing values.", call. = FALSE)
  D <- stats::model.matrix(formula, frame)
  if (one_per_level) colnames(D) <- levels(frame[[1]])
  attr(D, "model.terms") <- stats::terms(frame)
  attr(D, "model.xlevels") <- stats::.getXlevels(stats::terms(frame), frame)
  D
}

# Fixed-effects part of a mixed model formula, evaluated so that it can be applied to new data
fixed_terms <- function(formula, data) {
  all_terms <- stats::terms(formula, data = data)
  labels <- attr(all_terms, "term.labels")
  labels <- labels[!grepl("|", labels, fixed = TRUE)]
  offsets <- vapply(as.list(attr(all_terms, "variables"))[1 + attr(all_terms, "offset")],
                    deparse1, character(1))
  labels <- c(labels, offsets)
  fixed <- stats::reformulate(if (length(labels)) labels else "1", response = formula[[2]],
                              intercept = attr(all_terms, "intercept") == 1, env = environment(formula))
  frame <- stats::model.frame(fixed, data, drop.unused.levels = TRUE)
  list(terms = stats::terms(frame), xlevels = stats::.getXlevels(stats::terms(frame), frame))
}

binary_response <- function(y) {
  if (is.factor(y) && nlevels(droplevels(y)) <= 2) return(as.numeric(as.integer(y) > 1))
  if (is.logical(y) || (is.numeric(y) && is.null(dim(y)) && all(y %in% 0:1))) return(as.numeric(y))
  stop("The response variable must have two categories. Use polyreformat() for polytomous responses.",
       call. = FALSE)
}

wald_table <- function(estimate, vcov) {
  se <- sqrt(diag(vcov))
  z <- estimate / se
  data.frame(Estimate = estimate, `S.E.` = se, `z-value` = z,
             `p-value` = 2 * stats::pnorm(-abs(z)), row.names = names(estimate), check.names = FALSE)
}

#' @export
summary.eirm_mml <- function(object, ...) {
  fixed <- seq_along(object$beta)
  list(coefficients = as.matrix(wald_table(object$beta, object$vcov.full[fixed, fixed, drop = FALSE])))
}

#' @export
print.eirm_mml <- function(x, ...) {
  cat(if (x$two.parameter) "Two-parameter" else "One-parameter",
      "model fitted by marginal maximum likelihood\n")
  cat("Log-likelihood:", format(x$logLik), " Persons:", nlevels(x$person),
      " Observations:", nobs(x), "\n\nCoefficients:\n")
  print(x$beta)
  cat(if (x$two.parameter) "\nDiscriminations:\n" else "\nStandard deviation of persons:\n")
  print(x$alpha)
  invisible(x)
}

#' @export
fixef.eirm_mml <- function(object, ...) object$beta

#' @export
ranef.eirm_mml <- function(object, ...) {
  structure(stats::setNames(list(object$persons), object$person.name), class = "ranef.mer")
}

#' @export
logLik.eirm_mml <- function(object, ...) {
  structure(object$logLik, df = nrow(object$vcov.full), nobs = nobs(object), class = "logLik")
}

#' @export
nobs.eirm_mml <- function(object, ...) {
  if (is.null(object$partial)) length(object$y) else length(object$partial$category)
}

#' @export
vcov.eirm_mml <- function(object, ...) {
  fixed <- seq_along(object$beta)
  object$vcov.full[fixed, fixed, drop = FALSE]
}

#' @export
model.frame.eirm_mml <- function(formula, ...) formula$frame
