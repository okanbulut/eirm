# Helpers that hide the differences between the estimation engines -----------------------------------

is_mml <- function(mod) inherits(mod, "eirm_mml")
is_2pl <- function(x) !is.null(x$discrimination)

check_eirm <- function(x) {
  if (!inherits(x, "eirm")) stop("Use only with 'eirm' objects.", call. = FALSE)
}

grouping_factors <- function(mod) {
  if (is_mml(mod)) stats::setNames(list(mod$person), mod$person.name) else getME(mod, "flist")
}

design_matrix <- function(mod) if (is_mml(mod)) mod$X else getME(mod, "X")

# Name of the random effect that represents persons
person_factor <- function(mod, person = NULL) {
  groups <- unique(names(grouping_factors(mod)))
  if (is.null(person)) {
    sizes <- vapply(groups, function(g) nlevels(grouping_factors(mod)[[g]]), numeric(1))
    person <- groups[which.max(sizes)]
    if (length(groups) > 1) {
      message("Using '", person, "' as the person variable. Set the 'person' argument if this is not right.")
    }
  }
  if (length(person) != 1 || !person %in% groups) {
    stop("'person' must be one of the random effects in the model: ", paste(groups, collapse = ", "), ".",
         call. = FALSE)
  }
  person
}

# Does each column of the design matrix describe items or persons? ----------------------------------

column_type <- function(X, person) {
  first <- match(person, person)
  varies_within <- colSums(abs(X - X[first, , drop = FALSE]) > 1e-10) > 0
  constant <- colSums(abs(X - X[rep(1, nrow(X)), , drop = FALSE]) > 1e-10) == 0
  stats::setNames(ifelse(varies_within | constant, "item", "person"), colnames(X))
}

parameter_type <- function(mod, person) {
  X <- design_matrix(mod)
  column_type(X, grouping_factors(mod)[[person]])[names(fixef(mod))]
}

# TRUE if person columns contain an intercept, as in y ~ -1 + gender + item
absorbs_intercept <- function(X) {
  first <- !duplicated(X)
  X <- X[first, , drop = FALSE]
  qr(cbind(1, X))$rank == qr(X)$rank
}

intercept_in_persons <- function(x) {
  X <- design_matrix(x$model)
  persons <- names(x$type)[x$type == "person"]
  length(persons) > 0 && absorbs_intercept(X[, persons, drop = FALSE])
}

# Parameters -----------------------------------------------------------------------------------------

item_sign <- function(x, difficulty) ifelse(difficulty & x$type == "item", -1, 1)

# Parameter table on the easiness or difficulty metric. Person parameters keep their sign.
parameter_table <- function(x, difficulty = FALSE) {
  out <- x$parameters
  sign <- item_sign(x, difficulty)
  out[[1]] <- out[[1]] * sign
  out[["z-value"]] <- out[["z-value"]] * sign
  if (difficulty) names(out)[1] <- "Difficulty"
  out
}

# Covariance matrix of all estimated parameters, including discriminations
full_vcov <- function(x) {
  if (is_mml(x$model)) x$model$vcov.full else as.matrix(stats::vcov(x$model))
}

# Data and predictions -------------------------------------------------------------------------------

# Rows of the data that were used in the estimation
used_rows <- function(x) match(rownames(stats::model.frame(x$model)), rownames(x$data))

# A variable of the data (or of the formula), restricted to the rows used in the estimation
model_variable <- function(x, name, what = "variable") {
  if (is.character(name) && length(name) == 1) {
    if (name %in% names(x$data)) return(x$data[[name]][used_rows(x)])
    frame <- stats::model.frame(x$model)
    if (name %in% names(frame)) return(frame[[name]])
  }
  stop("The ", what, " '", paste(name, collapse = ", "), "' is not in the data.", call. = FALSE)
}

# Design matrices for new data: X for the coefficients, D for the discriminations
new_design <- function(x, newdata) {
  mod <- x$model
  if (is_mml(mod)) {
    tt <- mod$terms
    xlevels <- mod$xlevels
    contrasts <- mod$contrasts
  } else {
    tt <- stats::terms(mod, fixed.only = TRUE)
    frame <- stats::model.frame(mod)
    xlevels <- stats::.getXlevels(tt, frame)
    contrasts <- attr(getME(mod, "X"), "contrasts")
  }
  tt <- stats::delete.response(tt)
  frame <- stats::model.frame(tt, newdata, xlev = xlevels, na.action = stats::na.pass)
  X <- stats::model.matrix(tt, frame, contrasts.arg = contrasts)[, names(fixef(mod)), drop = FALSE]
  offset <- stats::model.offset(frame)

  D <- NULL
  if (is_2pl(x)) {
    data <- newdata
    for (v in names(mod$D.xlevels)) data[[v]] <- factor(data[[v]], levels = mod$D.xlevels[[v]])
    D_frame <- stats::model.frame(mod$D.terms, data, na.action = stats::na.pass)
    D <- stats::model.matrix(mod$D.terms, D_frame, contrasts.arg = mod$D.contrasts)
    colnames(D) <- names(mod$alpha)
  }
  list(X = X, D = D, offset = if (is.null(offset)) rep(0, nrow(X)) else offset)
}

# Log-odds and standard errors for a person with a random effect of zero
linear_predictor <- function(x, design) {
  beta <- fixef(x$model)
  X <- design$X
  gradient <- X
  if (is_2pl(x)) {
    latent <- x$model$latent
    a <- drop(design$D %*% x$model$alpha)
    trait <- drop(X[, latent, drop = FALSE] %*% beta[latent])
    X[, latent] <- X[, latent] * a
    gradient <- cbind(X, design$D * trait)
  } else if (is_mml(x$model)) {
    gradient <- cbind(X, 0)
  }
  data.frame(estimate = drop(X %*% beta) + design$offset, se = quadratic_se(gradient, full_vcov(x)))
}

quadratic_se <- function(gradient, vcov) sqrt(pmax(rowSums((gradient %*% vcov) * gradient), 0))

# Items ----------------------------------------------------------------------------------------------

# One row per item: easiness, difficulty, and discrimination, with standard errors. Without `item`,
# rows that share the same item predictors count as one item. Items with polytomous responses get one row
# per step if their steps differ (`split = NULL`) or always (`split = TRUE`), because an average over the steps
# would depend on how many persons reached each of them.
item_table <- function(x, item = NULL, split = NULL) {
  mod <- x$model
  X <- design_matrix(mod)
  persons <- x$type[colnames(X)] == "person"
  X[, persons] <- 0
  groups <- grouping_factors(mod)

  # A random effect for items marks the items
  if (is.null(item)) {
    others <- setdiff(names(groups), x$person)
    random <- others[vapply(others, function(g) "(Intercept)" %in% names(x$persons[[g]]), logical(1))]
    if (length(random)) item <- random[1]
  }

  D <- if (is_2pl(x)) mod$D else NULL
  steps <- NULL
  if (is.null(item)) {
    pattern <- do.call(paste, c(as.data.frame(cbind(X, D)), sep = "\r"))
    index <- match(pattern, unique(pattern))
    labels <- pattern_labels(x, index)
  } else {
    values <- as.factor(if (item %in% names(groups)) groups[[item]] else model_variable(x, item, "item variable"))
    values <- droplevels(values)
    index <- as.integer(values)
    labels <- units <- levels(values)
    steps <- item_steps(x, values)
    if (!is.null(steps)) {
      if (is.null(split)) split <- steps_differ(cbind(X, D), index, steps$index)
      if (split) {
        index <- steps$index
        labels <- steps$labels
        units <- units[steps$parent]
      }
    }
  }

  size <- tabulate(index)
  X <- rowsum(X, index) / size
  n_extra <- ncol(full_vcov(x)) - ncol(X)
  gradient <- cbind(X, matrix(0, nrow(X), n_extra))
  easiness <- drop(X %*% fixef(mod)[colnames(X)])
  variance <- quadratic_se(gradient, full_vcov(x))^2

  if (!is.null(item) && item %in% setdiff(names(groups), x$person)) {
    effects <- x$persons[[item]]
    if ("(Intercept)" %in% names(effects)) {
      row <- match(units, rownames(effects))
      easiness <- easiness + effects[["(Intercept)"]][row]
      post <- attr(effects, "postVar")
      if (is.array(post)) variance <- variance + post[1, 1, row]
    }
  }

  out <- data.frame(item = factor(labels, levels = unique(labels)), n = size, easiness = easiness,
                    easiness.se = sqrt(variance), difficulty = -easiness, difficulty.se = sqrt(variance),
                    discrimination = 1, discrimination.se = NA_real_, row.names = NULL)

  if (is_2pl(x)) {
    is_alpha <- seq_len(ncol(gradient)) > ncol(X)
    D <- rowsum(mod$D, index) / size
    a <- drop(D %*% mod$alpha)
    out$discrimination <- a
    out$discrimination.se <- quadratic_se(D, full_vcov(x)[is_alpha, is_alpha, drop = FALSE])
    # Delta method for b = -easiness / a
    out$difficulty <- -easiness / a
    gradient <- cbind(-X / a, D * easiness / a^2)
    out$difficulty.se <- quadratic_se(gradient, full_vcov(x))
  }
  if (!is.null(steps) && nrow(out) == length(steps$labels)) attr(out, "steps") <- steps[c("item", "step")]
  out
}

# The steps of polytomous items from polyreformat(), or NULL for other data. `values` are the items, or
# combinations of items and steps such as `polyitem`.
item_steps <- function(x, values) {
  if (!all(c("polycategory", "polyresponse") %in% names(x$data))) return(NULL)
  category <- droplevels(as.factor(model_variable(x, "polycategory")))
  if (nlevels(category) < 2) return(NULL)
  combined <- interaction(values, category, drop = TRUE)
  first <- match(levels(combined), combined)
  parent <- as.integer(values)[first]
  item <- as.character(values)[first]
  step <- category[first]
  labels <- levels(combined)
  if (!anyDuplicated(parent)) {
    # The values already stand for single steps
    ending <- paste0(".", step)
    if (!all(endsWith(item, ending))) return(NULL)
    order <- order(parent)
    labels <- item[order]
    item <- substr(item, 1, nchar(item) - nchar(ending))[order]
    step <- step[order]
    parent <- parent[order]
    combined <- values
  }
  list(index = as.integer(combined), labels = labels, parent = parent, item = item, step = step)
}

# Do the predictors of an item change from one step to another?
steps_differ <- function(X, item, step) {
  first <- match(seq_len(max(step)), step)
  by_step <- rowsum(X, step) / tabulate(step)
  by_item <- rowsum(X, item) / tabulate(item)
  any(abs(by_step - by_item[item[first], , drop = FALSE]) > 1e-8)
}

# Name each pattern of item predictors after the variables that define it
pattern_labels <- function(x, index) {
  frame <- stats::model.frame(x$model)
  first <- match(seq_len(max(index)), index)
  variables <- frame[-1]
  if (is_2pl(x)) {
    extra <- setdiff(all.vars(x$model$D.terms), names(variables))
    variables[extra] <- x$data[used_rows(x), extra, drop = FALSE]
  }
  keep <- vapply(names(variables), function(v) {
    value <- variables[[v]]
    !grepl("^\\(", v) && is.null(dim(value)) && all(value == value[first][index])
  }, logical(1))
  if (!any(keep)) return(paste0("Item ", seq_along(first)))
  labels <- do.call(paste, c(lapply(variables[first, keep, drop = FALSE], as.character), sep = ", "))
  make.unique(labels)
}

# Persons --------------------------------------------------------------------------------------------

# Estimates and standard errors of the latent trait
person_table <- function(x, person = NULL) {
  person <- if (is.null(person)) x$person else person_factor(x$model, person)
  effects <- x$persons[[person]]
  if (!"(Intercept)" %in% names(effects)) {
    stop("The model has no random intercept for '", person, "'.", call. = FALSE)
  }
  column <- match("(Intercept)", names(effects))
  post <- attr(effects, "postVar")
  se <- if (is.array(post)) sqrt(post[column, column, ]) else rep(NA_real_, nrow(effects))
  data.frame(person = rownames(effects), ability = effects[[column]], se = se)
}

person_sd <- function(x) {
  if (is_2pl(x)) return(1)
  if (is_mml(x$model)) return(abs(x$model$scale))
  sqrt(as.matrix(lme4::VarCorr(x$model)[[x$person]])["(Intercept)", "(Intercept)"])
}
