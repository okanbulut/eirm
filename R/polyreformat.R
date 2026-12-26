#' @title Reformat polytomous item responses in a long format for explanatory item response modeling
#'
#' @description
#' This function prepares the data with polytomous item responses for explanatory item response modeling.
#' If the data is already in a long format (i.e., items by person), it only recodes the polytomous responses
#' and creates a new variable to be used for the estimation. If the data is not in the long format, then both
#' reshaping the data into the long format and recoding items can be done simultaneously.
#'
#' @param data A data frame -- either in a wide format where the rows represent persons and columns represent items
#' explanatory variables or in a long format where there are multiple rows for each person (i.e., nested data)
#' @param id.var The variable that represents examinee IDs.
#' @param long.format Whether the data follow a wide format and thus need to be transformed into a long format first (default is FALSE).
#' Despite its name, TRUE means that the data are wide. The argument \code{wide} is clearer and does the same.
#' @param var.name The variable that represents item IDs if the data is already in long format; otherwise this is the
#' of the variable that represents item IDs once the data is transformed into long format.
#' @param val.name The variable that represents item responses if the data is already in long format;
#' otherwise this is the
#' of the variable that represents item responses once the data is transformed into long format.
#' @param coding How to turn response categories into dichotomous responses: "adjacent" (default), "sequential",
#' or a matrix. See Details.
#' @param wide Whether the data are in a wide format, with one column for each item.
#'
#' @details
#' Response categories are ordered by their factor levels. Responses that are not factors are ordered
#' numerically (numbers) or alphabetically (text), so text responses should be turned into factors with
#' the levels in the intended order first. Categories that do not occur in the data are dropped. Missing
#' responses are kept as rows with a missing \code{polyresponse} and thus do not affect the estimation.
#'
#' With adjacent-category coding (the default), \code{polyresponse} compares each category with the one
#' below it, as in the partial credit model: for \code{cat_k}, responses in category k are 1, responses in
#' category k-1 are 0, and all others are missing. With sequential coding, \code{polyresponse} shows whether a
#' person who reached category k-1 went on to category k or higher, as in the sequential (continuation-ratio)
#' model: responses below category k-1 are missing.
#'
#' The comparisons of the adjacent-category coding depend on each other: which of them a person takes part in is itself
#' a result of the response. \code{\link{eirm}} takes this into account with \code{engine = "mml"}, which it selects
#' by default for models with one random intercept, and then estimates the partial credit model exactly. For this,
#' keep the rows with a missing \code{polyresponse}. Other engines treat the comparisons as independent responses. This
#' is an approximation that makes persons and steps look more similar than they are. Sequential coding does not have
#' this problem and can be used with every engine.
#'
#' A matrix describes any other response process as a tree (i.e., IRTree models). It has one row for each response
#' category, in order, and one column for each decision (node), with the values 0, 1, or NA if a response does
#' not involve the decision. The column names become the levels of \code{polycategory}.
#'
#' @return Reformatted data for explanatory item response modeling. The new variables are \code{polycategory}
#' (the category or node), \code{polyresponse} (the dichotomous response), \code{polyitem} (the
#' combination of item and category), and \code{polyid} (the original response that a row belongs to).
#'
#' @examples
#' data("VerbAgg")
#' VerbAgg2 <- polyreformat(data=VerbAgg, id.var = "id", var.name = "item", val.name = "resp")
#' head(VerbAgg2)
#'
#' # Sequential coding
#' VerbAgg3 <- polyreformat(data=VerbAgg, id.var = "id", coding = "sequential")
#'
#' # A tree with two decisions: agree at all (perhaps or yes), and if so, agree fully (yes)
#' tree <- cbind(agree = c(0, 1, 1), fully = c(NA, 0, 1))
#' VerbAgg4 <- polyreformat(data=VerbAgg, id.var = "id", coding = tree)
#' @export

polyreformat <- function(data, id.var, long.format = FALSE, var.name = "item", val.name = "resp",
                         coding = "adjacent", wide = long.format) {

  data <- as.data.frame(data)
  if (wide) {
    data <- to_long(data, id.var, setdiff(names(data), id.var), var.name, val.name)
  }
  missing_vars <- setdiff(c(var.name, val.name), names(data))
  if (length(missing_vars)) {
    stop("The data have no variable called ", paste0("'", missing_vars, "'", collapse = " or "), ".", call. = FALSE)
  }
  data <- data[order(data[[var.name]]), ]

  # Keep only the observed response categories. Missing responses are not a category.
  data[[val.name]] <- droplevels(as.factor(data[[val.name]]), exclude = NA)
  categories <- levels(data[[val.name]])
  if (length(categories) < 2) {
    stop("'", val.name, "' must have at least two observed response categories.", call. = FALSE)
  }

  codes <- category_codes(coding, categories)
  nodes <- colnames(codes)

  # One copy of the data for each node. Missing responses select a row of NAs, so they drop out of the estimation.
  n <- nrow(data)
  longdata <- data[rep(seq_len(n), length(nodes)), , drop = FALSE]
  rownames(longdata) <- NULL
  longdata$polycategory <- factor(rep(nodes, each = n), levels = nodes)
  # Names of the steps for plots
  if (is.character(coding)) {
    steps <- categories[-1]
    lower <- steps != categories[length(categories)]
    attr(longdata$polycategory, "steps") <- if (coding == "adjacent") {
      paste(categories[-length(categories)], "to", steps)
    } else {
      ifelse(lower, paste(steps, "or higher"), steps)
    }
  }
  longdata$polyresponse <- as.vector(codes[as.integer(data[[val.name]]), ])
  longdata$polyitem <- interaction(longdata[[var.name]], longdata$polycategory)
  longdata$polyid <- rep(seq_len(n), length(nodes))
  longdata
}

# One row per response category, one column per dichotomous comparison
category_codes <- function(coding, categories) {
  cats <- length(categories)
  if (is.matrix(coding) || is.data.frame(coding)) {
    codes <- as.matrix(coding)
    if (nrow(codes) != cats) {
      stop("The 'coding' matrix needs one row for each response category: ",
           paste(categories, collapse = ", "), ".", call. = FALSE)
    }
    if (!is.null(rownames(codes)) && setequal(rownames(codes), categories)) {
      codes <- codes[categories, , drop = FALSE]
    }
    if (!all(codes %in% c(0, 1, NA))) stop("The 'coding' matrix can only contain 0, 1, and NA.", call. = FALSE)
    if (is.null(colnames(codes))) colnames(codes) <- paste0("node", seq_len(ncol(codes)))
    return(codes)
  }
  if (!is.character(coding) || length(coding) != 1 || !coding %in% c("adjacent", "sequential")) {
    stop("'coding' must be \"adjacent\", \"sequential\", or a matrix.", call. = FALSE)
  }
  row <- matrix(seq_len(cats), cats, cats - 1)
  step <- matrix(seq_len(cats - 1), cats, cats - 1, byrow = TRUE)
  codes <- ifelse(row < step, NA, as.numeric(row > step))
  if (coding == "adjacent") codes[row > step + 1] <- NA
  colnames(codes) <- paste("cat", categories[-1], sep = "_")
  codes
}

# Stack the item columns of wide data
to_long <- function(data, id, items, var.name, val.name) {
  values <- data[items]
  resp_levels <- shared_levels(values)
  is_factor <- vapply(values, is.factor, logical(1))
  values[is_factor] <- lapply(values[is_factor], as.character)
  response <- unlist(values, use.names = FALSE)
  if (!is.null(resp_levels)) response <- factor(response, levels = resp_levels)

  n <- nrow(data)
  out <- data[rep(seq_len(n), length(items)), id, drop = FALSE]
  rownames(out) <- NULL
  out[[var.name]] <- factor(rep(items, each = n), levels = items)
  out[[val.name]] <- response
  out
}

# Find one ordering of the response categories that agrees with every item.
# Returns NULL if the items are not all factors.
shared_levels <- function(items) {
  if(length(items) == 0 || !all(vapply(items, is.factor, logical(1)))) return(NULL)

  item_levels <- unique(lapply(items, levels))
  candidates <- list(item_levels[[which.max(lengths(item_levels))]],
                     sort(unique(unlist(item_levels))))
  for(candidate in candidates) {
    agrees <- vapply(item_levels, function(lev) identical(lev, candidate[candidate %in% lev]),
                     logical(1))
    if(all(agrees)) return(candidate)
  }

  stop("The items must list their factor levels (response categories) in the same order.",
       call. = FALSE)
}
