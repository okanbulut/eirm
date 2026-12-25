#' @title Printing Estimated Parameters for Explanatory IRT Models
#' @description
#' This generic function prints estimated parameters from an eirm object returned
#' from the \code{\link{eirm}} function.
#'
#' @param x An object returned from the \code{\link{eirm}} function.
#' @param difficulty Whether difficulty should be used instead of easiness (default: FALSE)
#' @param ... Other print-related arguments, such as \code{digits}.
#'
#' @details
#' With \code{difficulty = TRUE}, only item parameters change their sign (along with their z-value). Person
#' parameters, such as the effect of gender, stay the same because they describe persons rather than items.
#'
#' For two-parameter models, difficulties are divided by the item discriminations (i.e., -easiness /
#' discrimination), so that they are on the scale of the latent trait. They are thus reported for each item.
#'
#' @seealso \code{\link{eirm_interpret}} for odds ratios and their interpretation.
#' @return The eirm object, invisibly.
#'
#' @examples
#' data("VerbAgg")
#' mod0 <- eirm(formula = "r2 ~ -1 + situ + btype + Gender + (1|id)", data = VerbAgg)
#' print(mod0) # or, just mod0
#' print(mod0, difficulty = TRUE)
#' @method print eirm
#' @export

print.eirm <- function(x, difficulty = FALSE, ...) {
  check_eirm(x)
  groups <- grouping_factors(x$model)

  cat("EIRM formula:", formula_text(x$eirm_formula), "\n\n")
  cat("Number of persons:", nlevels(groups[[x$person]]), "\n\n")
  for (g in setdiff(names(groups), x$person)) cat("Number of levels in '", g, "': ", nlevels(groups[[g]]), "\n\n", sep = "")
  cat("Number of observations:", nobs(x), "\n\n")
  cat("Number of predictors:", nrow(x$parameters), "\n\n")
  cat("Parameter Estimates:\n\n")

  if (difficulty && is_2pl(x)) {
    items <- item_table(x)
    print(data.frame(Difficulty = items$difficulty, `S.E.` = items$difficulty.se,
                     Discrimination = items$discrimination, `S.E.` = items$discrimination.se,
                     row.names = items$item, check.names = FALSE), ...)
    persons <- x$type == "person"
    if (any(persons)) {
      cat("\nEffects on the latent trait:\n\n")
      effects <- x$parameters[persons, ]
      names(effects)[1] <- "Estimate"
      print(effects, ...)
    }
    cat("\nNote: The item parameters above represent 'difficulty' on the scale of the latent trait.\n")
    return(invisible(x))
  }

  parameters <- parameter_table(x, difficulty)
  parameters[[" "]] <- significance_stars(parameters[["p-value"]])
  print(parameters, ...)
  if (is_2pl(x)) {
    cat("\nDiscriminations:\n\n")
    print(x$discrimination, ...)
  }

  metric <- if (difficulty) "difficulty" else "easiness"
  if (any(x$type == "person")) {
    cat("\nNote: The item parameters above represent '", metric, "'. Person parameters (",
        paste(names(x$type)[x$type == "person"], collapse = ", "), ") are positive when they increase the ",
        "probability of a response.\n", sep = "")
  } else {
    cat("\nNote: The estimated parameters above represent '", metric, "'.\n", sep = "")
  }
  cat("Significance: *** p < 0.001, ** p < 0.01, * p < 0.05\n")
  if (!difficulty) {
    cat("Use difficulty = TRUE to get difficulty parameters, and eirm_interpret() to see odds ratios.\n")
  } else if (intercept_in_persons(x)) {
    cat("The first person variable also contains the overall level of the items. Put an item variable ",
        "first in the formula to keep the two apart.\n", sep = "")
  }
  invisible(x)
}
