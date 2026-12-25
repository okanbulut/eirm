#' @title Reformat polytomous item responses in a long format for explanatory item response modeling
#' @import reshape2
#' @import lme4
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
#' @param long.format Whether the data follow a wide format and thus need to be transformed into a long format first (default is FALSE)
#' @param var.name The variable that represents item IDs if the data is already in long format; otherwise this is the
#' of the variable that represents item IDs once the data is transformed into long format.
#' @param val.name The variable that represents item responses if the data is already in long format;
#' otherwise this is the
#' of the variable that represents item responses once the data is transformed into long format.
#'
#' @details
#' Response categories are ordered by their factor levels. Responses that are not factors are ordered
#' numerically (numbers) or alphabetically (text), so text responses should be turned into factors with
#' the levels in the intended order first. Categories that do not occur in the data are dropped. Missing
#' responses are kept as rows with a missing \code{polyresponse} and thus do not affect the estimation.
#'
#' @return Reformatted data for explanatory item response modeling.
#'
#' @examples
#' data("VerbAgg")
#' VerbAgg2 <- polyreformat(data=VerbAgg, id.var = "id", long.format = FALSE,
#' var.name = "item", val.name = "resp")
#' head(VerbAgg2)
#' @export

polyreformat <- function(data, id.var, long.format = FALSE, var.name = "item", val.name = "resp"){

  data <- as.data.frame(data)

  # Transform the data into long format if long.format=TRUE
  if(long.format) {
    resp_levels <- shared_levels(data[setdiff(names(data), id.var)])
    dataMat <- melt(data, id.vars = id.var, variable.name = var.name, value.name = val.name)
    # melt() turns factors into characters, which would sort the categories alphabetically
    if(!is.null(resp_levels)) {
      dataMat[[val.name]] <- factor(dataMat[[val.name]], levels = resp_levels)
    }
  } else {
    dataMat <- data
  }

  dataMat <- dataMat[order(dataMat[[var.name]]), ]

  # Keep only the observed response categories. Missing responses are not a category.
  dataMat[[val.name]] <- droplevels(as.factor(dataMat[[val.name]]), exclude = NA)
  categories <- levels(dataMat[[val.name]])
  cats <- length(categories)
  if(cats < 2) {
    stop("'", val.name, "' must have at least two observed response categories.", call. = FALSE)
  }

  # Adjacent-category coding: one row per response category, one column per threshold
  PCMMat <- matrix(NA_real_, nrow = cats, ncol = cats - 1)
  for(i in seq_len(cats - 1)) {
    PCMMat[i, i] <- 0
    PCMMat[i + 1, i] <- 1
  }
  PCMVars <- paste("cat", categories[-1], sep = "_")
  colnames(PCMMat) <- PCMVars

  # Missing responses select a row of NAs, so they drop out of the estimation
  TempMat <- cbind(dataMat, PCMMat[as.integer(dataMat[[val.name]]), , drop = FALSE])
  longdata <- melt(TempMat, measure.vars = PCMVars, variable.name = "polycategory",
                   value.name = "polyresponse")
  longdata$polyitem <- interaction(longdata[[var.name]], longdata$polycategory)

  return(longdata)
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
