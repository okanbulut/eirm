#' @title Prepare wide response data for explanatory item response modeling
#' @description
#' This function turns wide data, with one row for each person and one column for each item, into the long format
#' that the \code{\link{eirm}} function needs. It can add item covariates from a second data set at the same time.
#'
#' @param data A data frame in a wide format.
#' @param id Name of the variable that identifies persons. If NULL, persons are numbered in a new variable
#' called \code{person}.
#' @param items Names of the columns that contain the item responses. By default, all columns except
#' \code{id} and \code{covariates}.
#' @param covariates Names of the person covariates to keep (e.g., gender). By default, all columns that are
#' neither \code{id} nor \code{items}, if \code{items} is given.
#' @param item.data An optional data frame with one row for each item. One column must identify the items
#' (see \code{item}), and the other columns are item covariates.
#' @param item Name of the variable that identifies items in the new data (and in \code{item.data}).
#' @param response Name of the variable that contains the responses in the new data.
#' @param na.rm Whether to remove missing responses (default: FALSE).
#'
#' @return A data frame with one row for each combination of person and item.
#'
#' @seealso \code{\link{polyreformat}} for responses with more than two categories.
#' @examples
#' items <- names(VerbAggWide)[-(1:3)]
#' item_data <- data.frame(item = items, mode = ifelse(grepl("Do", items), "do", "want"))
#' long <- eirm_long(VerbAggWide, id = "id", items = items, item.data = item_data)
#' head(long)
#' @export

eirm_long <- function(data, id = NULL, items = NULL, covariates = NULL, item.data = NULL,
                      item = "item", response = "response", na.rm = FALSE) {
  data <- as.data.frame(data)
  if (is.null(id)) {
    if ("person" %in% names(data)) {
      stop("The data already have a variable called 'person'. Set 'id' to use it as the person ID.", call. = FALSE)
    }
    data <- cbind(person = seq_len(nrow(data)), data)
    id <- "person"
  }
  unknown <- setdiff(c(id, items, covariates), names(data))
  if (length(unknown)) stop("Not in the data: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  if (is.null(covariates) && !is.null(items)) covariates <- setdiff(names(data), c(id, items))
  if (is.null(items)) items <- setdiff(names(data), c(id, covariates))
  if (!length(items)) stop("There are no item columns in the data.", call. = FALSE)
  if (anyDuplicated(data[[id]])) {
    stop("'", id, "' must have a different value in each row. Are the data already in a long format?", call. = FALSE)
  }
  clash <- intersect(c(item, response), c(id, covariates))
  if (length(clash)) {
    stop("The data already have a variable called '", clash[1], "'. Choose other names with 'item' and 'response'.",
         call. = FALSE)
  }

  out <- to_long(data, c(id, covariates), items, item, response)
  out[[id]] <- as.factor(out[[id]])

  if (!is.null(item.data)) {
    item.data <- as.data.frame(item.data)
    if (!item %in% names(item.data)) {
      stop("'item.data' needs a variable called '", item, "' with the names of the items.", call. = FALSE)
    }
    if (anyDuplicated(item.data[[item]])) stop("'item.data' lists some items more than once.", call. = FALSE)
    row <- match(out[[item]], item.data[[item]])
    if (anyNA(row)) {
      stop("'item.data' has no row for: ", paste(unique(out[[item]][is.na(row)]), collapse = ", "), ".", call. = FALSE)
    }
    added <- setdiff(names(item.data), item)
    clash <- intersect(added, names(out))
    if (length(clash)) {
      stop("Both data sets have a variable called ", paste0("'", clash, "'", collapse = " and "), ".", call. = FALSE)
    }
    out[added] <- item.data[row, added, drop = FALSE]
  }
  if (na.rm) {
    out <- out[!is.na(out[[response]]), ]
    rownames(out) <- NULL
  }
  out
}
