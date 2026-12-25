#' @title Differential item functioning with explanatory IRT models
#' @description
#' This function tests whether items are easier or harder for some groups than expected from the groups' overall
#' difference on the latent trait, i.e., uniform differential item functioning (DIF).
#'
#' @param data A data frame in a long format.
#' @param response,item,person,group Names of the variables that contain the responses (two categories), items,
#' persons, and groups. The first level of the group variable is the reference group.
#' @param anchor Names of the items that are assumed to be free of DIF. By default, all items are used, which
#' assumes that DIF cancels out across items.
#' @param covariates Names of further predictors to control for.
#' @param p.adjust Adjustment for multiple tests (see \code{\link[stats]{p.adjust}}).
#' @param engine Estimation engine (see \code{\link{eirm}}).
#' @param ... Other arguments for \code{\link{eirm}}, or not used in the methods.
#' @param x An object returned from \code{eirm_dif}.
#' @param alpha Significance level for highlighting items.
#'
#' @details
#' A single model estimates the easiness of all items in all groups. The DIF of an item is the difference
#' between the groups on this item minus their average difference on the anchor items. If DIF is
#' limited to a few items in the same direction, please name anchor items, because otherwise the DIF of these
#' items spreads to the others.
#'
#' The effect size follows the classification of the Educational Testing Service, based on delta = 2.35 * DIF:
#' "C" (large) if the absolute value of delta is at least 1.5 and significantly greater than 1, "A" (negligible) if it is
#' below 1 or not significantly different from 0, and "B" (moderate) otherwise. The classification uses unadjusted p-values.
#'
#' @return A data frame of class \code{eirm_dif} with one row for each item and focal group. Positive values of
#' \code{DIF} mean that the item is more difficult for the focal group than expected (in logits). The estimated
#' model is stored in the attribute \code{model}.
#'
#' @examples
#' data("VerbAgg")
#' dif <- eirm_dif(VerbAgg, response = "r2", item = "item", person = "id", group = "Gender")
#' dif
#' plot(dif)
#' @export

eirm_dif <- function(data, response, item, person, group, anchor = NULL, covariates = NULL,
                     p.adjust = "BH", engine = "mml", ...) {
  data <- as.data.frame(data)
  vars <- c(response, item, person, group, covariates)
  unknown <- setdiff(vars, names(data))
  if (length(unknown)) stop("Not in the data: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  data <- data[stats::complete.cases(data[vars]), vars]
  data[[item]] <- droplevels(as.factor(data[[item]]))
  data[[group]] <- droplevels(as.factor(data[[group]]))
  # Treatment coding, whatever the contrasts of the user are
  stats::contrasts(data[[group]]) <- stats::contr.treatment(levels(data[[group]]))
  items <- levels(data[[item]])
  groups <- levels(data[[group]])
  if (length(groups) < 2) stop("'", group, "' must have at least two groups.", call. = FALSE)
  if (any(table(data[[item]], data[[group]]) == 0)) {
    stop("Every item needs responses from every group.", call. = FALSE)
  }
  unknown <- setdiff(anchor, items)
  if (length(unknown)) stop("Unknown anchor items: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  anchors <- if (is.null(anchor)) rep(TRUE, length(items)) else items %in% anchor

  quoted <- function(v) paste0("`", v, "`")
  formula <- paste0(quoted(response), " ~ -1 + ", quoted(item), " + ", quoted(item), ":", quoted(group),
                    if (length(covariates)) paste(c("", quoted(covariates)), collapse = " + "),
                    " + (1 | ", quoted(person), ")")
  model <- eirm(formula, data = data, engine = engine, ...)
  beta <- fixef(model)
  V <- vcov(model)

  # Columns are the items for each focal group in turn
  positions <- length(items) + length(covariates_columns(data, covariates))
  center <- diag(length(items)) - rep(1, length(items)) %o% (anchors / sum(anchors))
  tables <- lapply(seq_along(groups)[-1], function(g) {
    columns <- positions + (g - 2) * length(items) + seq_along(items)
    difference <- -beta[columns]
    dif <- drop(center %*% difference)
    se <- sqrt(pmax(diag(center %*% V[columns, columns] %*% t(center)), 0))
    # A single anchor item has no DIF by definition
    z <- ifelse(se > 1e-8, dif / se, 0)
    data.frame(item = items, group = groups[g], reference = groups[1], DIF = dif, S.E. = se, z = z,
               p.value = 2 * stats::pnorm(-abs(z)), row.names = NULL)
  })
  out <- do.call(rbind, tables)
  delta <- 2.35 * abs(out$DIF)
  significantly_above_1 <- (delta - 1) / (2.35 * out$S.E.) > stats::qnorm(0.95)
  out$effect <- ifelse(delta < 1 | out$p.value >= 0.05, "A",
                       ifelse(delta >= 1.5 & significantly_above_1, "C", "B"))
  out$p.adjusted <- stats::p.adjust(out$p.value, method = p.adjust)
  out <- out[c("item", "group", "reference", "DIF", "S.E.", "z", "p.value", "p.adjusted", "effect")]
  structure(out, class = c("eirm_dif", "data.frame"), model = model, p.adjust = p.adjust,
            anchor = items[anchors])
}

# Main effects come before interactions in the design matrix
covariates_columns <- function(data, covariates) {
  if (!length(covariates)) return(character())
  colnames(stats::model.matrix(stats::reformulate(paste0("`", covariates, "`")), data))[-1]
}

#' @rdname eirm_dif
#' @export
print.eirm_dif <- function(x, alpha = 0.05, ...) {
  cat("Differential item functioning (positive = more difficult for the focal group)\n")
  cat("p-values adjusted with method \"", attr(x, "p.adjust"), "\"; effect sizes: A = negligible, B = moderate, C = large\n\n",
      sep = "")
  out <- x
  class(out) <- "data.frame"
  out[c("DIF", "S.E.", "z")] <- round(out[c("DIF", "S.E.", "z")], 3)
  out[c("p.value", "p.adjusted")] <- lapply(out[c("p.value", "p.adjusted")], format.pval, digits = 2, eps = 1e-3)
  print(out, row.names = FALSE, ...)
  n <- sum(x$p.adjusted < alpha)
  cat("\n", n, if (n == 1) " test is" else " tests are", " significant at ", alpha, " after adjustment.\n", sep = "")
  invisible(x)
}

#' @rdname eirm_dif
#' @export
plot.eirm_dif <- function(x, alpha = 0.05, ...) {
  out <- x
  class(out) <- "data.frame"
  z <- stats::qnorm(1 - alpha / 2)
  out$low <- out$DIF - z * out$S.E.
  out$high <- out$DIF + z * out$S.E.
  out$flag <- factor(ifelse(out$p.adjusted < alpha, "DIF", "No DIF"), levels = c("DIF", "No DIF"))
  out$item <- factor(out$item, levels = unique(out$item[order(out$DIF)]))
  out$panel <- paste(out$group, "compared with", out$reference)
  p <- ggplot(out, aes(x = .data$DIF, y = .data$item, colour = .data$flag)) +
    ggplot2::geom_vline(xintercept = 0, colour = eirm_colours[["grey"]], linewidth = 0.4) +
    ggplot2::geom_segment(aes(x = .data$low, xend = .data$high, yend = .data$item), linewidth = 0.8, alpha = 0.6) +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::scale_colour_manual(values = c("DIF" = eirm_colours[["accent"]], "No DIF" = eirm_colours[["navy"]])) +
    ggplot2::labs(x = "DIF in logits (positive = more difficult for the focal group)", y = NULL, colour = NULL,
                  title = "Differential Item Functioning") +
    theme_eirm()
  p + ggplot2::facet_wrap(ggplot2::vars(.data$panel))
}
