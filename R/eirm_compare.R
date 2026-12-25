#' @title Compare explanatory IRT models
#' @description
#' This function compares the fit of two or more models estimated with the \code{\link{eirm}} function from the
#' same responses. It can also show how well item covariates explain the item parameters, for example, by
#' comparing a linear logistic test model (LLTM) with the Rasch model.
#'
#' @param ... Two or more eirm objects. Names, if given, are used as labels.
#' @param item Name of the variable that represents items. If given, the column
#' \code{R2.items} of the result shows the squared correlation between the easiness of the items in each model and in the
#' most complex model.
#'
#' @details
#' Models are sorted by their number of parameters, and each one is tested against the one before it. The
#' likelihood-ratio test is only meaningful if the simpler model is nested within the more complex one. It
#' is conservative when models differ in their random effects.
#'
#' @return A data frame of class \code{eirm_compare} with the number of parameters (npar), AIC, BIC, the
#' log-likelihood, and the likelihood-ratio test of each model.
#'
#' @examples
#' data("VerbAgg")
#' lltm <- eirm("r2 ~ -1 + situ + btype + mode + (1|id)", data = VerbAgg)
#' lltm2 <- eirm("r2 ~ -1 + situ + btype + (1|id)", data = VerbAgg)
#' eirm_compare(lltm, lltm2)
#'
#' \donttest{
#' rasch <- eirm("r2 ~ -1 + item + (1|id)", data = VerbAgg)
#' eirm_compare(rasch, lltm, item = "item")
#' }
#' @export

eirm_compare <- function(..., item = NULL) {
  models <- list(...)
  if (length(models) < 2 || !all(vapply(models, inherits, logical(1), "eirm"))) {
    stop("Please provide at least two eirm objects.", call. = FALSE)
  }
  labels <- if (is.null(names(models))) character(length(models)) else names(models)
  unnamed <- !nzchar(labels)
  labels[unnamed] <- vapply(as.list(substitute(list(...)))[-1][unnamed], deparse1, character(1))
  labels <- make.unique(labels)

  responses <- lapply(models, function(m) unname(observed(m)))
  if (!all(vapply(responses[-1], identical, logical(1), responses[[1]]))) {
    stop("The models were not estimated from the same responses. Missing values in the predictors can be ",
         "a reason.", call. = FALSE)
  }
  if (length(unique(vapply(models, function(m) m$engine, character(1)))) > 1) {
    warning("The models were estimated with different engines, which approximate the likelihood differently. ",
            "Use the same engine for an exact comparison.", call. = FALSE)
  }

  ll <- lapply(models, stats::logLik)
  value <- vapply(ll, as.numeric, numeric(1))
  npar <- vapply(ll, attr, numeric(1), "df")
  chisq <- c(NA, 2 * diff(value[order(npar)]))
  df <- c(NA, diff(sort(npar)))
  out <- data.frame(npar = npar, AIC = vapply(ll, stats::AIC, numeric(1)),
                    BIC = vapply(ll, stats::BIC, numeric(1)), logLik = value,
                    row.names = labels)[order(npar), ]
  out$Chisq <- pmax(chisq, 0)
  out$Df <- df
  out$p.value <- ifelse(df > 0, stats::pchisq(out$Chisq, df, lower.tail = FALSE), NA)

  if (!is.null(item)) {
    easiness <- lapply(models, function(m) item_table(m, item, split = TRUE)$easiness)
    reference <- easiness[[which.max(npar)]]
    out$R2.items <- vapply(easiness, function(e) {
      if (stats::sd(e) < 1e-8) 0 else stats::cor(e, reference)^2
    }, numeric(1))[order(npar)]
  }
  structure(out, class = c("eirm_compare", "data.frame"))
}

#' @export
print.eirm_compare <- function(x, ...) {
  cat("Model comparison\n\n")
  out <- as.data.frame(x)
  class(out) <- "data.frame"
  out[c("AIC", "BIC", "logLik", "Chisq")] <- round(out[c("AIC", "BIC", "logLik", "Chisq")], 2)
  out$p.value <- ifelse(is.na(out$p.value), "", format.pval(out$p.value, digits = 3, eps = 1e-4))
  out[c("Chisq", "Df")] <- lapply(out[c("Chisq", "Df")], function(v) ifelse(is.na(v), "", format(v)))
  if ("R2.items" %in% names(out)) out$R2.items <- round(out$R2.items, 3)
  print(out, ...)
  invisible(x)
}
