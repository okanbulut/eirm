skip_if_not_installed("shiny")
skip_if_not_installed("bslib")

app_dir <- system.file("shiny", package = "eirm")
helpers <- new.env(parent = asNamespace("eirm"))
sys.source(file.path(app_dir, "R", "helpers.R"), helpers)

spec <- function(...) {
  utils::modifyList(list(response = "r2", person = "id", item = "item", each_item = TRUE, item_covariates = NULL,
                         person_covariates = NULL, discrimination = FALSE, random_items = FALSE, coding = "adjacent",
                         quick = FALSE, custom = ""), list(...))
}

test_that("choices are turned into the right model", {
  code <- function(...) helpers$model_code(small_verbagg, spec(...))
  expect_equal(code()$formula, "r2 ~ -1 + item + (1 | id)")
  expect_match(code()$fit, "engine = \"mml\"")
  expect_equal(code(each_item = FALSE, item_covariates = c("btype", "mode"), person_covariates = "Gender")$formula,
               "r2 ~ -1 + btype + mode + Gender + (1 | id)")
  expect_equal(code(each_item = FALSE)$formula, "r2 ~ 1 + (1 | id)")
  expect_match(code(each_item = FALSE, item_covariates = "btype", random_items = TRUE)$fit, "person = \"id\"")
  expect_match(code(discrimination = TRUE)$fit, "discrimination = \"item\"")

  poly <- code(response = "resp", each_item = FALSE, item_covariates = "btype", coding = "sequential")
  expect_equal(poly$formula, "polyresponse ~ -1 + btype + polycategory + (1 | id)")
  expect_match(poly$prepare, "sequential")

  expect_error(code(response = ""), "responses")
  expect_error(code(response = "Anger"), "up to 10")
  expect_error(code(random_items = TRUE), "Random item effects")
})

test_that("variable names with spaces and numeric item codes work", {
  odd <- small_verbagg
  odd[["item no"]] <- as.integer(odd$item)
  odd$score <- as.integer(odd$r2)
  code <- helpers$model_code(odd, spec(response = "score", item = "item no"))
  result <- helpers$run_model(odd, code)
  expect_equal(nrow(result$model$parameters), 24)
  expect_equal(unname(fixef(result$model)), unname(fixef(eirm("r2 ~ -1 + item + (1|id)", small_verbagg, engine = "mml"))))
})

test_that("covariates are offered for the right unit", {
  expect_equal(helpers$covariate_choices(VerbAgg, "id", "item"), c("Anger", "Gender"))
  expect_equal(helpers$covariate_choices(VerbAgg, "item", "id"), c("btype", "situ", "mode"))
})

test_that("files are read and their problems explained", {
  path <- tempfile(fileext = ".csv")
  utils::write.csv(small_verbagg, path, row.names = FALSE)
  data <- helpers$read_upload(path, "a.csv")
  expect_equal(dim(data), dim(small_verbagg))
  expect_true(is.factor(data$r2))
  expect_error(helpers$read_upload(path, "a.csv", sep = ";"), "separates")
})

choose <- function(session, ...) {
  defaults <- list(source = "verbagg", shape = "long", response = "r2", person = "id", item = "item", item_part = "each",
                   discrimination = FALSE, random_items = FALSE, quick = FALSE, write = FALSE, custom = "",
                   metric = "Easiness", outcome = "yes", plot = "map", map_metric = "Difficulty", map_what = "parameters",
                   zone = c(25, 75), zone_full = FALSE)
  do.call(session$setInputs, utils::modifyList(defaults, list(...)))
}

test_that("the app goes from data to results, plots, and a report", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    choose(session, item_part = "covariates", item_covariates = c("btype", "situ"), person_covariates = "Gender")
    session$setInputs(estimate = 1)
    expect_match(output$strip$html, "btype + situ + Gender", fixed = TRUE)
    expect_match(output$parameters$html, "Easiness")
    expect_match(output$interpretation$html, "odds of yes")
    expect_match(output$fit$html, "AIC")

    session$setInputs(metric = "Difficulty")
    expect_match(output$parameters$html, "Difficulty")
    for (type in c("map", "zones", "odds", "icc", "information", "test", "marginal")) {
      session$setInputs(plot = type, focus = "btype", map_what = "items")
      expect_true(nzchar(output$figure$src))
    }
    expect_match(output$items$html, "S1WantCurse")
    expect_match(output$item_fit$html, "Outfit")
    expect_match(output$ability$html, "Reliability")

    session$setInputs(group = "Gender", run_dif = 1)
    expect_match(output$dif_table$html, "M")

    report <- paste(readLines(output$save_report, warn = FALSE), collapse = "\n")
    expect_match(report, "data:image/png")
    expect_match(report, "<style>")

    # The code that the app shows gives the same results
    env <- new.env(parent = globalenv())
    invisible(utils::capture.output(eval(parse(text = output$code), env)))
    expect_equal(env$model$parameters, fitted_model()$model$parameters)

    session$setInputs(discrimination = TRUE, item_part = "each", estimate = 2)
    expect_match(output$parameters$html, "Discrimination")
    expect_match(output$history$html, "Model 2")
  })
})

test_that("the app handles wide data with several response categories", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    choose(session, source = "wide", shape = "wide", wide_id = "id", wide_items = names(VerbAggWide)[-(1:3)],
           response = "response", coding = "adjacent", quick = TRUE)
    session$setInputs(estimate = 1)
    expect_match(output$strip$html, "polyresponse ~ -1 + polyitem", fixed = TRUE)
    env <- new.env(parent = globalenv())
    code <- sub("print\\(model\\).*", "", output$code)
    eval(parse(text = code), env)
    expect_equal(env$model$parameters, fitted_model()$model$parameters)
  })
})

test_that("the app estimates generalized partial credit models", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    choose(session, source = "wide", shape = "wide", wide_id = "id", wide_items = names(VerbAggWide)[4:7],
           response = "response", coding = "adjacent", discrimination = TRUE)
    session$setInputs(estimate = 1)
    mod <- fitted_model()$model
    expect_false(is.null(mod$model$partial))
    expect_equal(nrow(mod$discrimination), 4)
    expect_match(output$item_fit$html, names(VerbAggWide)[4])
  })
})

test_that("the app explains what is missing", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    choose(session, response = "")
    expect_error(output$model_preview, "Choose the variable that contains the responses")
    expect_error(output$parameters, "Estimate a model first")
  })
})
