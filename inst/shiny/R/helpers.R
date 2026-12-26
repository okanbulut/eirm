# Functions of the app that do not depend on Shiny inputs ---------------------------------------------

quoted <- function(v) ifelse(grepl("^[A-Za-z.][A-Za-z0-9._]*$", v), v, paste0("`", v, "`"))
as_text <- function(v) paste0("\"", v, "\"")
as_vector <- function(v) if (length(v) == 1) as_text(v) else paste0("c(", paste(as_text(v), collapse = ", "), ")")

n_categories <- function(x) length(unique(x[!is.na(x)]))
is_categorical <- function(x) is.factor(x) || is.character(x) || is.logical(x)

read_upload <- function(path, name, sep = ",", header = TRUE) {
  if (grepl("\\.xlsx?$", name, ignore.case = TRUE)) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Excel files need the readxl package. Install it, or save the file as CSV.")
    }
    data <- readxl::read_excel(path, na = c("", "NA"), col_names = header)
  } else {
    data <- utils::read.table(path, header = header, sep = sep, quote = "\"", na.strings = c("", "NA"),
                              comment.char = "", check.names = TRUE)
  }
  data <- as.data.frame(data)
  if (ncol(data) < 2) stop("Only one column was found. Check which character separates the columns.")
  text <- vapply(data, is.character, logical(1))
  data[text] <- lapply(data[text], factor)
  data
}

# A likely column for each role, so that users rarely have to start from nothing
guess_column <- function(data, patterns, check = function(x) TRUE) {
  for (pattern in patterns) {
    hits <- grep(pattern, names(data), ignore.case = TRUE, value = TRUE)
    hits <- hits[vapply(data[hits], check, logical(1))]
    if (length(hits)) return(hits[1])
  }
  ""
}

# Does a variable describe persons, items, or both?
covariate_choices <- function(data, unit, other) {
  if (!nzchar(unit) || !unit %in% names(data)) return(character())
  candidates <- setdiff(names(data), c(unit, other))
  constant <- vapply(candidates, function(v) {
    value <- as.character(data[[v]])
    first <- value[match(data[[unit]], data[[unit]])]
    n_categories(value) > 1 && identical(value, first)
  }, logical(1))
  candidates[constant]
}

# The analysis as R code. The app runs the same code that it shows, so the two cannot differ.
#
# spec: response, person, item, each_item, item_covariates, person_covariates, discrimination, random_items,
#       coding, quick, custom (a formula written by the user, or "")
model_code <- function(data, spec) {
  problem <- function(...) stop(..., call. = FALSE)
  if (!nzchar(spec$response)) problem("Choose the variable that contains the responses.")
  if (!nzchar(spec$person)) problem("Choose the variable that identifies persons.")
  if (spec$response == spec$person) problem("Responses and persons must be different variables.")
  needs_item <- spec$each_item || spec$discrimination || spec$random_items
  if (needs_item && !nzchar(spec$item)) problem("Choose the variable that identifies items.")

  values <- data[[spec$response]]
  categories <- n_categories(values)
  if (categories < 2) problem("'", spec$response, "' has only one response category.")
  if (categories > 10) problem("'", spec$response, "' has ", categories, " different values. Responses can have up to 10.")
  polytomous <- categories > 2
  if (polytomous && !nzchar(spec$item)) problem("Choose the variable that identifies items.")

  prepare <- character()
  if (!polytomous && !is.factor(values) && !is.logical(values) && !all(values %in% c(0, 1, NA))) {
    prepare <- c(prepare, sprintf("data[[%1$s]] <- factor(data[[%1$s]])", as_text(spec$response)))
  }
  if (nzchar(spec$item) && !is.factor(data[[spec$item]])) {
    prepare <- c(prepare, sprintf("data[[%1$s]] <- factor(data[[%1$s]])", as_text(spec$item)))
  }
  response <- spec$response
  item <- spec$item
  if (polytomous) {
    prepare <- c(prepare, sprintf("data <- polyreformat(data, id.var = %s, var.name = %s, val.name = %s, coding = %s)",
                                  as_text(spec$person), as_text(item), as_text(response), as_text(spec$coding)))
    response <- "polyresponse"
    item <- "polyitem"
  }

  if (nzchar(spec$custom)) {
    formula <- spec$custom
    random <- lengths(regmatches(formula, gregexpr("|", formula, fixed = TRUE)))
  } else {
    if (spec$random_items && spec$each_item) {
      problem("Random item effects need item covariates instead of one parameter for each item.")
    }
    if (spec$random_items && spec$discrimination) {
      problem("Random item effects cannot be combined with discriminations.")
    }
    fixed <- if (spec$each_item) item else c(spec$item_covariates, if (polytomous) "polycategory")
    # Without an intercept, every level of the first factor gets its own estimate
    first_is_factor <- length(fixed) > 0 &&
      (fixed[1] %in% c("polyitem", "polycategory", spec$item) || is_categorical(data[[fixed[1]]]))
    terms <- c(if (first_is_factor) "-1" else "1", quoted(c(fixed, spec$person_covariates)),
               sprintf("(1 | %s)", quoted(spec$person)),
               if (spec$random_items) sprintf("(1 | %s)", quoted(spec$item)))
    formula <- paste(quoted(response), "~", paste(terms, collapse = " + "))
    random <- 1 + spec$random_items
  }

  fit <- c(formula, "data = data",
           if (spec$discrimination) paste("discrimination =", as_text(spec$item)),
           if (random == 1 && !spec$discrimination && !spec$quick) "engine = \"mml\"",
           if (random > 1) paste("person =", as_text(spec$person)),
           if (spec$quick && !spec$discrimination) "quick = TRUE")
  list(prepare = prepare, fit = paste0("model <- eirm(", paste(fit, collapse = ",\n              "), ")"),
       formula = formula, item = item, whole_item = spec$item, polytomous = polytomous)
}

run_model <- function(data, code) {
  env <- new.env(parent = asNamespace("eirm"))
  env$data <- data
  warnings <- character()
  withCallingHandlers(
    for (line in c(code$prepare, code$fit)) eval(parse(text = line), env),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }, message = function(m) invokeRestart("muffleMessage"))
  list(model = env$model, data = env$data, warnings = unique(warnings))
}

# Which response category counts as 1?
scored_category <- function(values) {
  if (is.logical(values)) return("TRUE")
  utils::tail(levels(droplevels(as.factor(values))), 1)
}

# HTML ------------------------------------------------------------------------------------------------

p_text <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))
number <- function(v, digits = 3) ifelse(is.na(v), "", formatC(v, format = "f", digits = digits))

html_table <- function(data, highlight = NULL, class = "") {
  numeric <- vapply(data, function(v) is.numeric(v) || inherits(v, "AsIs"), logical(1))
  align <- ifelse(numeric, "num", "")
  data[] <- lapply(data, function(v) if (is.numeric(v) && any(v %% 1 != 0, na.rm = TRUE)) number(v) else as.character(v))
  data[is.na(data)] <- ""
  shiny::tags$div(class = "table-scroll", shiny::tags$table(
    class = paste("eirm-table", class),
    shiny::tags$thead(shiny::tags$tr(Map(function(n, a) shiny::tags$th(class = a, scope = "col", n), names(data), align))),
    shiny::tags$tbody(lapply(seq_len(nrow(data)), function(i) {
      shiny::tags$tr(class = if (!is.null(highlight) && isTRUE(highlight[i])) "is-significant",
                     Map(function(v, a) shiny::tags$td(class = a, v[i]), unname(data), align))
    }))))
}

parameter_view <- function(model, difficulty) {
  two <- !is.null(model$discrimination)
  if (difficulty && two) {
    items <- eirm_items(model)
    table <- data.frame(Item = as.character(items$item), Difficulty = items$difficulty, `S.E.` = items$difficulty.se,
                        Discrimination = items$discrimination, `S.E. ` = items$discrimination.se, check.names = FALSE)
    effects <- model$type == "person"
    out <- list(html_table(table))
    if (any(effects)) {
      p <- model$parameters[effects, ]
      out <- c(out, list(shiny::tags$h3("Effects on the latent trait"),
                         html_table(data.frame(Parameter = rownames(p), Estimate = p[[1]], `S.E.` = p[[2]],
                                               `p-value` = I(p_text(p[[4]])), check.names = FALSE), p[[4]] < 0.05)))
    }
    return(shiny::tagList(out))
  }
  estimate <- coef(model, difficulty = difficulty)
  interval <- confint(model, difficulty = difficulty)
  p <- model$parameters[["p-value"]]
  table <- data.frame(Parameter = names(estimate), Describes = ifelse(model$type == "item", "Items", "Persons"),
                      Estimate = unname(estimate), `S.E.` = model$parameters[["S.E."]],
                      `95% CI` = I(paste0(number(interval[, 1]), " to ", number(interval[, 2]))),
                      `p-value` = I(p_text(p)), check.names = FALSE)
  names(table)[3] <- if (difficulty) "Difficulty" else "Easiness"
  out <- list(html_table(table, p < 0.05))
  if (two) {
    a <- model$discrimination
    out <- c(out, list(shiny::tags$h3("Discriminations"),
                       html_table(data.frame(Item = rownames(a), Discrimination = a[[1]], `S.E.` = a[[2]], check.names = FALSE))))
  }
  shiny::tagList(out)
}

# One row per parameter: the sentence, a bar that starts at "no effect", and the numbers
interpretation_view <- function(effects) {
  class(effects) <- "data.frame"
  scale <- max(abs(effects$logit), 0.5)
  row <- function(i) {
    e <- effects[i, ]
    status <- if (!e$significant) "none" else if (e$logit > 0) "up" else "down"
    width <- 50 * abs(e$logit) / scale
    left <- if (e$logit > 0) 50 else 50 - width
    main <- if (e$meaning == "latent trait") {
      paste0(if (e$logit > 0) "+" else "", number(e$logit, 2), " SD")
    } else if (e$meaning == "odds") {
      paste0(round(100 * e$probability), "%")
    } else {
      paste0(if (e$change > 0) "+" else "\u2212", format(round(abs(e$change)), big.mark = ","), "%")
    }
    caption <- switch(e$meaning, odds = "probability", `latent trait` = "latent trait", "change in odds")
    details <- c(paste(if (e$meaning == "latent trait") "Estimate" else "Logit", number(e$logit, 2)),
                 if (!is.na(e$odds)) paste0(if (e$meaning == "odds") "Odds " else "Odds ratio ", number(e$odds, 2),
                                            " (", number(e$conf.low, 2), " to ", number(e$conf.high, 2), ")"),
                 paste("p", if (e$p.value < 0.001) "< 0.001" else paste("=", number(e$p.value))))
    shiny::tags$li(class = paste0("effect effect-", if (e$meaning == "odds") "level" else status),
                   shiny::tags$div(class = "effect-text",
                                   shiny::tags$strong(e$parameter), shiny::tags$p(e$interpretation),
                                   shiny::tags$div(class = "effect-details", lapply(details, shiny::tags$span))),
                   shiny::tags$div(class = "effect-bar", `aria-hidden` = "true",
                                   shiny::tags$i(style = sprintf("left:%.1f%%;width:%.1f%%", left, width))),
                   shiny::tags$div(class = "effect-size", shiny::tags$b(main), shiny::tags$span(caption)))
  }
  group <- function(rows, title, text) {
    if (!length(rows)) return(NULL)
    shiny::tags$section(shiny::tags$h3(title), shiny::tags$p(class = "hint", text),
                        shiny::tags$ul(class = "effects", lapply(rows, row)))
  }
  is_level <- effects$meaning == "odds"
  shiny::tagList(
    group(which(!is_level), "Effects",
          "How the odds change. Bars to the right mean higher odds, bars to the left lower odds. Grey bars are not statistically significant."),
    group(which(is_level), "Levels",
          "The odds and probability for a person of average ability, when other predictors are zero or at their reference level."))
}

report_page <- function(model, code, effects, plots) {
  css <- paste(readLines(system.file("shiny", "www", "eirm.css", package = "eirm")), collapse = "\n")
  fit <- summary(model)$fit
  # Shiny moves <head> elements out of the page, so the outer part is written as text
  body <- shiny::tags$body(class = "report",
      shiny::tags$h1("Explanatory item response model"),
      shiny::tags$p(class = "hint", paste0("Created with eirm ", utils::packageVersion("eirm"), " on ", format(Sys.Date(), "%d %B %Y"))),
      shiny::tags$pre(code$formula),
      shiny::tags$h2("Model fit"),
      html_table(data.frame(`Log-likelihood` = fit[["logLik"]], Parameters = fit[["df"]], AIC = fit[["AIC"]], BIC = fit[["BIC"]],
                            Responses = nobs(model), check.names = FALSE)),
      shiny::tags$h2("Parameters"), parameter_view(model, FALSE),
      shiny::tags$h2("Interpretation"), interpretation_view(effects),
      shiny::tags$h2("Plots"),
      lapply(names(plots), function(n) htmltools::plotTag(print(plots[[n]]), alt = n, width = 760, height = 520)),
      shiny::tags$h2("R code"), shiny::tags$pre(code$full),
      shiny::tags$h2("Reference"),
      shiny::tags$p("Bulut, O., Gorgun, G., & Yildirim-Erbasli, S. N. (2021). Estimating explanatory extensions of dichotomous and ",
                    "polytomous Rasch models: The eirm package in R. Psych, 3(3), 308-321. https://doi.org/10.3390/psych3030023"))
  paste0("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n<title>eirm report</title>\n",
         "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n<style>\n", css,
         "\n</style>\n</head>\n", as.character(body), "\n</html>")
}
