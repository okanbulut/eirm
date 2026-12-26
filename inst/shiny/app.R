library(shiny)
library(bslib)
library(eirm)

empty <- function(...) tags$div(class = "empty", ...)

ui <- page_navbar(
  title = "eirm",
  id = "page",
  window_title = "eirm: Explanatory item response modeling",
  theme = bs_theme(version = 5, primary = "#234f97", success = "#1f7a69", warning = "#b8621b",
                   "border-radius" = ".45rem"),
  fillable = FALSE,
  header = tagList(tags$head(tags$link(rel = "stylesheet", href = "eirm.css")), uiOutput("strip")),

  nav_panel("Data", layout_sidebar(
    sidebar = sidebar(
      width = 330, open = "always",
      h3("Responses"),
      selectInput("source", "Use", c("Example: verbal aggression" = "verbagg", "Example: verbal aggression, wide" = "wide",
                                     "Example: short quiz" = "quiz", "My own file" = "file")),
      conditionalPanel("input.source == 'file'",
        fileInput("file", "CSV or Excel file", accept = c(".csv", ".txt", ".tsv", ".xlsx", ".xls")),
        selectInput("sep", "Columns are separated by", c("Comma" = ",", "Semicolon" = ";", "Tab" = "\t")),
        checkboxInput("header", "The first row contains the column names", TRUE)),
      radioButtons("shape", "Each row of the data is", c("one response (long)" = "long", "one person (wide)" = "wide")),
      conditionalPanel("input.shape == 'wide'",
        selectInput("wide_id", "Person ID", NULL),
        selectizeInput("wide_items", "Item columns", NULL, multiple = TRUE, options = list(plugins = list("remove_button"))),
        fileInput("item_file", "Item covariates (optional CSV with a column called item)", accept = ".csv"))),
    uiOutput("data_view"))),

  nav_panel("Model", layout_sidebar(
    sidebar = sidebar(
      width = 380, open = "always",
      h3("Variables"),
      selectInput("response", "Responses", NULL),
      selectInput("person", "Persons", NULL),
      selectInput("item", "Items", NULL),
      uiOutput("coding"),
      h3("What explains the responses?"),
      radioButtons("item_part", "Items", c("One parameter for each item (Rasch)" = "each", "Item covariates (LLTM)" = "covariates")),
      conditionalPanel("input.item_part == 'covariates'",
        selectizeInput("item_covariates", "Item covariates", NULL, multiple = TRUE, options = list(plugins = list("remove_button"))),
        checkboxInput("random_items", "Let items differ beyond their covariates (random item effects)")),
      selectizeInput("person_covariates", "Person covariates", NULL, multiple = TRUE, options = list(plugins = list("remove_button"))),
      checkboxInput("discrimination", "Let items discriminate differently (2PL)"),
      tags$details(tags$summary("More options"),
        checkboxInput("quick", "Quick approximation, for exploring large data"),
        checkboxInput("write", "Write the formula myself"),
        conditionalPanel("input.write", textAreaInput("custom", NULL, rows = 3))),
      actionButton("estimate", "Estimate model", class = "btn-primary")),
    h2("Model"),
    uiOutput("model_preview"),
    uiOutput("history"))),

  nav_panel("Results", uiOutput("notes"),
    layout_columns(col_widths = c(8, 4),
      div(h2("Parameters"),
          radioButtons("metric", NULL, c("Easiness", "Difficulty"), inline = TRUE),
          uiOutput("parameters")),
      div(h2("Model fit"), uiOutput("fit")))),

  nav_panel("Interpretation",
    h2("What the parameters mean"),
    textInput("outcome", "A response that counts as 1 means", "a response of 1", width = "24rem"),
    uiOutput("interpretation")),

  nav_panel("Plots", layout_sidebar(
    sidebar = sidebar(
      width = 330, open = "always",
      selectInput("plot", "Plot", c("Person-item map" = "map", "Transition zones" = "zones", "Predicted probabilities" = "marginal", "Odds ratios" = "odds",
                                    "Item characteristic curves" = "icc", "Item information" = "information",
                                    "Test information" = "test")),
      conditionalPanel("input.plot == 'map'",
        radioButtons("map_metric", "Show items by", c("Difficulty", "Easiness")),
        radioButtons("map_what", "Show", c("Model parameters" = "parameters", "Items" = "items"))),
      conditionalPanel("input.plot == 'zones'",
        p(class = "hint", "Shows difficulty, discrimination, and persons on one scale. The shorter the bar, the better the item separates the persons inside it. Most useful for two-parameter models."),
        sliderInput("zone", "The zone covers probabilities between", min = 5, max = 95, value = c(25, 75), step = 5, post = "%"),
        checkboxInput("zone_full", "Shade the whole scale, from 0% to 100%")),
      conditionalPanel("input.plot == 'marginal'",
        selectizeInput("focus", "Predictors (up to three)", NULL, multiple = TRUE, options = list(maxItems = 3))),
      downloadButton("save_plot", "Download plot")),
    plotOutput("figure", height = "620px"))),

  nav_panel("Items and persons", navset_underline(
    nav_panel("Item parameters", uiOutput("items")),
    nav_panel("Item fit", p(class = "hint", "Infit and outfit close to 1 indicate good fit. Values outside of 0.7 to 1.3 are highlighted."),
              uiOutput("item_fit")),
    nav_panel("DIF", p(class = "hint", "Are some items harder for one group than expected from the overall difference between the groups?"),
              layout_columns(col_widths = c(4, 8), selectInput("group", "Groups", NULL),
                             div(style = "padding-top:1.9rem", actionButton("run_dif", "Test for DIF", class = "btn-primary"))),
              uiOutput("dif_note"), plotOutput("dif_plot", height = "520px"), uiOutput("dif_table")),
    nav_panel("Abilities", uiOutput("ability"), downloadButton("save_ability", "Download all abilities")))),

  nav_panel("Report",
    h2("Report"),
    p(class = "hint", "The report contains the parameters, their interpretation, the main plots, and the R code."),
    downloadButton("save_report", "Download report", class = "btn-primary"),
    h3("R code"),
    p(class = "hint", "Run this code in R to get the same results."),
    verbatimTextOutput("code")),

  nav_panel("About", div(class = "about",
    img(src = "logo.svg", alt = "eirm logo", width = 110),
    h2("About eirm"),
    p("Version", as.character(utils::packageVersion("eirm")), "of the package, with an entirely new version of the app."),
    p("The eirm package estimates explanatory item response models: how characteristics of items and persons explain responses."),
    h3("Authors"),
    p("Package: Okan Bulut (", a("bulut@ualberta.ca", href = "mailto:bulut@ualberta.ca", .noWS = "outside"), ")", .noWS = "inside"),
    p("Original Shiny app: Huseyin Yildiz (", a("huseyinyildiz35@gmail.com", href = "mailto:huseyinyildiz35@gmail.com", .noWS = "outside"),
      "). The current app builds on the first version.", .noWS = "inside"),
    h3("How to cite"),
    p("Bulut, O., Gorgun, G., & Yildirim-Erbasli, S. N. (2021). Estimating explanatory extensions of dichotomous and polytomous Rasch models: ",
      "The eirm package in R.", em("Psych, 3"), "(3), 308-321.", a("https://doi.org/10.3390/psych3030023", href = "https://doi.org/10.3390/psych3030023")),
    h3("Learn more"),
    p(a("Tutorials and documentation", href = "https://okanbulut.github.io/eirm/"), " and ",
      a("source code", href = "https://github.com/okanbulut/eirm")),
    p(class = "hint", "eirm is free software under the GNU General Public License, version 3 or later."))),

  nav_spacer(),
  nav_item(input_dark_mode(id = "mode", mode = "light"))
)

server <- function(input, output, session) {

  # Data ----------------------------------------------------------------------------------------------

  raw <- reactive({
    switch(input$source,
      verbagg = list(data = lme4::VerbAgg, code = "data(\"VerbAgg\", package = \"lme4\")\ndata <- VerbAgg"),
      wide = list(data = eirm::VerbAggWide, code = "data <- eirm::VerbAggWide"),
      quiz = {
        quiz <- eirm::testdata
        text <- vapply(quiz, is.character, logical(1))
        quiz[text] <- lapply(quiz[text], factor)
        list(data = quiz, code = "data <- eirm::testdata\ntext <- vapply(data, is.character, logical(1))\ndata[text] <- lapply(data[text], factor)")
      },
      file = {
        validate(need(input$file, "Choose a file to begin."))
        data <- tryCatch(read_upload(input$file$datapath, input$file$name, input$sep, input$header),
                         error = function(e) validate(need(FALSE, paste("The file could not be read.", conditionMessage(e)))))
        excel <- grepl("\\.xlsx?$", input$file$name, ignore.case = TRUE)
        read <- if (excel) {
          sprintf("data <- as.data.frame(readxl::read_excel(%s, na = c(\"\", \"NA\"), col_names = %s))", as_text(input$file$name), input$header)
        } else {
          sprintf("data <- read.table(%s, header = %s, sep = %s, quote = \"\\\"\", na.strings = c(\"\", \"NA\"), comment.char = \"\")",
                  as_text(input$file$name), input$header, if (input$sep == "\t") "\"\\t\"" else as_text(input$sep))
        }
        list(data = data, code = paste0(read, "\ntext <- vapply(data, is.character, logical(1))\ndata[text] <- lapply(data[text], factor)"))
      })
  })

  observeEvent(input$source, {
    if (input$source != "file") updateRadioButtons(session, "shape", selected = if (input$source == "wide") "wide" else "long")
  })

  observeEvent(raw(), {
    data <- raw()$data
    id <- guess_column(data, c("^id$", "^person", "student", "examinee", "id$"), function(x) !anyDuplicated(x))
    # Item responses have the same few values, so take the columns that look alike
    few <- names(data)[vapply(data, function(x) n_categories(x) <= 10, logical(1))]
    key <- vapply(data[few], function(x) paste(sort(unique(as.character(x))), collapse = " "), character(1))
    items <- if (length(key)) few[key == names(which.max(table(key)))] else character()
    updateSelectInput(session, "wide_id", choices = c("Number the rows" = "", names(data)), selected = id)
    updateSelectizeInput(session, "wide_items", choices = names(data), selected = setdiff(items, id))
  })

  item_data <- reactive({
    if (is.null(input$item_file)) return(NULL)
    tryCatch(read_upload(input$item_file$datapath, "items.csv"),
             error = function(e) validate(need(FALSE, paste("The item covariates could not be read.", conditionMessage(e)))))
  })

  # Data in a long format, with the code that leads to it
  long <- reactive({
    source <- raw()
    if (input$shape != "wide") return(source)
    validate(need(input$wide_items, "Choose the columns that contain the item responses."))
    validate(need(all(c(input$wide_items, input$wide_id[nzchar(input$wide_id)]) %in% names(source$data)), ""))
    id <- if (nzchar(input$wide_id)) input$wide_id
    data <- tryCatch(eirm_long(source$data, id = id, items = setdiff(input$wide_items, id), item.data = item_data()),
                     error = function(e) validate(need(FALSE, conditionMessage(e))))
    code <- c(source$code, if (!is.null(item_data())) sprintf("item_data <- read.csv(%s, stringsAsFactors = TRUE)", as_text(input$item_file$name)),
              paste0("data <- eirm_long(data, ", if (!is.null(id)) paste0("id = ", as_text(id), ", "),
                     "items = ", paste(strwrap(as_vector(setdiff(input$wide_items, id)), 90, exdent = 18), collapse = "\n"),
                     if (!is.null(item_data())) ", item.data = item_data", ")"))
    list(data = data, code = paste(code, collapse = "\n"))
  })

  output$data_view <- renderUI({
    data <- long()$data
    missing <- sum(!stats::complete.cases(data))
    tagList(h2("Data"),
            p(class = "hint", paste0(format(nrow(data), big.mark = ","), " rows and ", ncol(data), " columns. ",
                                     if (missing) paste0(format(missing, big.mark = ","), " rows have missing values and are left out when they matter for the model. "),
                                     "The first 12 rows are shown.")),
            html_table(utils::head(data, 12)),
            actionButton("to_model", "Continue to the model", class = "btn-primary"))
  })
  observeEvent(input$to_model, nav_select("page", "Model"))

  # Model ---------------------------------------------------------------------------------------------

  observeEvent(long(), {
    data <- long()$data
    choices <- c("Choose a variable" = "", names(data))
    person <- guess_column(data, c("^id$", "^person", "student", "examinee", "id$"))
    item <- guess_column(data, c("^item$", "^item", "question"))
    response <- guess_column(data, c("^r2$", "^resp", "answer", "score", "correct"), function(x) n_categories(x) %in% 2:10)
    updateSelectInput(session, "person", choices = choices, selected = person)
    updateSelectInput(session, "item", choices = choices, selected = item)
    updateSelectInput(session, "response", choices = choices, selected = response)
    fitted_model(NULL)
    models(list())
  })

  # Offer each variable where it can be used
  observe({
    data <- long()$data
    req(input$person %in% c("", names(data)), input$item %in% c("", names(data)))
    persons <- covariate_choices(data, input$person, c(input$item, input$response))
    items <- covariate_choices(data, input$item, c(input$person, input$response))
    updateSelectizeInput(session, "person_covariates", choices = persons, selected = intersect(isolate(input$person_covariates), persons))
    updateSelectizeInput(session, "item_covariates", choices = items, selected = intersect(isolate(input$item_covariates), items))
    groups <- persons[vapply(data[persons], function(x) n_categories(x) %in% 2:6, logical(1))]
    updateSelectInput(session, "group", choices = groups)
  })

  categories <- reactive({
    data <- long()$data
    if (!isTRUE(input$response %in% names(data))) return(0)
    n_categories(data[[input$response]])
  })

  output$coding <- renderUI({
    req(categories() %in% 3:10)
    radioButtons("coding", paste("There are", categories(), "response categories. Compare each category with"),
                 c("the one below it (partial credit)" = "adjacent", "all lower steps passed (sequential)" = "sequential"))
  })

  code <- reactive({
    data <- long()$data
    validate(need(all(c(input$response, input$person, input$item) %in% c("", names(data))), ""))
    text <- function(v) if (is.null(v)) "" else v
    spec <- list(response = text(input$response), person = text(input$person), item = text(input$item),
                 each_item = input$item_part == "each", item_covariates = input$item_covariates,
                 person_covariates = input$person_covariates, discrimination = isTRUE(input$discrimination),
                 random_items = input$item_part == "covariates" && isTRUE(input$random_items),
                 coding = if (is.null(input$coding)) "adjacent" else input$coding, quick = isTRUE(input$quick),
                 custom = if (isTRUE(input$write)) trimws(text(input$custom)) else "")
    tryCatch(model_code(data, spec), error = function(e) validate(need(FALSE, conditionMessage(e))))
  })

  # Start from the current formula when users want to write their own
  observeEvent(input$write, {
    if (input$write && !nzchar(input$custom)) updateTextAreaInput(session, "custom", value = tryCatch(code()$formula, error = function(e) ""))
  }, ignoreInit = TRUE)

  output$model_preview <- renderUI(tagList(
    p(class = "hint", "This is the model that your choices describe. Estimate it to see the results."),
    tags$pre(code()$formula)))

  fitted_model <- reactiveVal(NULL)
  models <- reactiveVal(list())

  observeEvent(input$estimate, {
    current <- tryCatch(code(), error = function(e) {
      showNotification(conditionMessage(e), type = "warning")
      NULL
    })
    req(current)
    source <- long()
    result <- tryCatch(withProgress(message = "Estimating the model", value = 0.5, run_model(source$data, current)),
                       error = function(e) {
                         showNotification(paste("The model could not be estimated.", conditionMessage(e)), type = "error", duration = NULL)
                         NULL
                       })
    req(result)
    current$full <- paste(c("library(eirm)", "", source$code, current$prepare, current$fit, "",
                            "print(model)", "eirm_interpret(model)", "plot(model, difficulty = TRUE)"), collapse = "\n")
    original <- source$data[[input$response]]
    result$code <- current
    result$original <- original
    result$columns <- list(person = input$person, item = input$item, response = input$response)
    fitted_model(result)

    all <- models()
    all[[paste0("Model ", length(all) + 1)]] <- result
    models(all)
    focus <- intersect(c(input$item_covariates, input$person_covariates), names(result$data))
    choices <- setdiff(all.vars(as.formula(current$formula)[[3]]), c(input$person, if (input$item_part != "each") input$item))
    updateSelectizeInput(session, "focus", choices = choices, selected = utils::head(if (length(focus)) focus else choices, 2))
    updateTextInput(session, "outcome", value = if (current$polytomous) "reaching the higher category" else
      paste0("a response of \"", scored_category(original), "\""))
    nav_select("page", "Results")
  })

  model <- reactive({
    validate(need(fitted_model(), "Estimate a model first. Choose your variables on the Model page."))
    fitted_model()$model
  })

  output$strip <- renderUI({
    result <- fitted_model()
    if (is.null(result)) return(NULL)
    tags$div(class = "model-strip", tags$code(result$code$formula),
             tags$div(class = "facts", tags$span(paste(format(nrow(ranef(result$model)[[result$model$person]]), big.mark = ","), "persons")),
                      tags$span(paste(format(nobs(result$model), big.mark = ","), "responses")),
                      if (!is.null(result$model$discrimination)) tags$span("2PL")))
  })

  output$history <- renderUI({
    all <- models()
    req(length(all) > 1)
    comparison <- tryCatch(suppressWarnings(do.call(eirm_compare, lapply(all, `[[`, "model"))), error = function(e) conditionMessage(e))
    tagList(h2("Models so far"),
            html_table(data.frame(Model = names(all), Formula = vapply(all, function(m) {
              paste0(m$code$formula, if (!is.null(m$model$discrimination)) " (2PL)")
            }, character(1)))),
            if (is.character(comparison)) p(class = "hint", comparison) else tagList(
              html_table(data.frame(Model = rownames(comparison), Parameters = comparison$npar, AIC = comparison$AIC,
                                    BIC = comparison$BIC, `Chi-square` = comparison$Chisq, df = comparison$Df,
                                    `p-value` = I(p_text(comparison$p.value)), check.names = FALSE),
                         comparison$AIC == min(comparison$AIC)),
              p(class = "hint", "The highlighted model has the lowest AIC. The chi-square test compares each model with the one above it and assumes that they are nested.")))
  })

  # Results -------------------------------------------------------------------------------------------

  output$notes <- renderUI({
    warnings <- fitted_model()$warnings
    if (length(warnings)) tags$div(class = "notice", lapply(warnings, tags$p, class = "mb-0"))
  })

  output$parameters <- renderUI(tagList(
    p(class = "hint", if (input$metric == "Easiness") "Item parameters are positive when items are easier." else
      "Item parameters are positive when items are more difficult.", "Significant estimates are highlighted."),
    parameter_view(model(), input$metric == "Difficulty")))

  output$fit <- renderUI({
    s <- summary(model())
    tagList(html_table(data.frame(Statistic = c("Log-likelihood", "Parameters", "AIC", "BIC", "Reliability"),
                                  Value = I(c(number(s$fit[c("logLik")], 2), s$fit[["df"]], number(s$fit[c("AIC", "BIC")], 2),
                                              number(attr(eirm_ability(model()), "reliability"), 2))))),
            h3("Random effects"),
            html_table(data.frame(Group = s$random$Group, Effect = s$random$Effect, SD = s$random$SD)))
  })

  effects <- reactive(eirm_interpret(model(), outcome = if (nzchar(input$outcome)) input$outcome else "a response of 1"))
  output$interpretation <- renderUI(tagList(
    p(class = "hint", "Odds are the probability of a response divided by the probability of no response. An odds ratio of 2 means twice the odds, which is not the same as twice the probability."),
    interpretation_view(effects())))

  # Plots ---------------------------------------------------------------------------------------------

  item_variable <- reactive({
    result <- fitted_model()
    item <- result$code$item
    if (nzchar(item)) item
  })

  figure <- reactive({
    m <- model()
    tryCatch(switch(input$plot,
      map = plot(m, difficulty = input$map_metric == "Difficulty", item = if (input$map_what == "items") item_variable()),
      marginal = {
        validate(need(input$focus, "Choose at least one predictor."))
        marginalplot(m, input$focus)
      },
      zones = {
        validate(need(input$zone[1] < input$zone[2], "The two ends of the zone must differ."))
        eirm_zones(m, item = item_variable(), prob = input$zone / 100, full = input$zone_full)
      },
      odds = plot(effects()),
      test = {
        validate(need(!fitted_model()$code$polytomous, "Test information is not available for more than two response categories."))
        eirm_icc(m, item = item_variable(), type = "test")
      },
      eirm_icc(m, item = item_variable(), type = input$plot)),
      shiny.silent.error = function(e) stop(e),
      error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  output$figure <- renderPlot(figure(), res = 100)
  output$save_plot <- downloadHandler(
    filename = function() paste0("eirm-", input$plot, ".png"),
    content = function(file) ggplot2::ggsave(file, figure(), device = "png", width = 9, height = 6.5, dpi = 300, bg = "white"))

  # Items and persons ---------------------------------------------------------------------------------

  output$items <- renderUI({
    items <- eirm_items(model(), item_variable())
    two <- !is.null(model()$discrimination)
    table <- data.frame(Item = as.character(items$item), Responses = items$n, Easiness = items$easiness, `S.E.` = items$easiness.se,
                        Difficulty = items$difficulty, `S.E. ` = items$difficulty.se, check.names = FALSE)
    if (two) table$Discrimination <- items$discrimination
    html_table(table)
  })

  output$item_fit <- renderUI({
    model()
    validate(need(item_variable(), "Choose the variable that identifies items on the Model page."))
    fit <- eirm_fit(model(), fitted_model()$code$whole_item)
    outside <- fit$infit < 0.7 | fit$infit > 1.3 | fit$outfit < 0.7 | fit$outfit > 1.3
    html_table(data.frame(Item = as.character(fit$item), Responses = fit$n, Observed = fit$observed, Expected = fit$expected,
                          Infit = fit$infit, Outfit = fit$outfit), outside)
  })

  dif <- reactiveVal(NULL)
  observeEvent(fitted_model(), dif(NULL), ignoreNULL = FALSE)
  observeEvent(input$run_dif, {
    result <- fitted_model()
    if (is.null(result) || is.null(item_variable()) || !isTRUE(nzchar(input$group))) {
      showNotification("DIF needs an estimated model, a variable that identifies items, and a person covariate with two to six groups.", type = "warning")
      return()
    }
    data <- result$data
    response <- if (result$code$polytomous) "polyresponse" else result$columns$response
    dif(tryCatch(withProgress(message = "Testing for DIF", value = 0.5,
                              eirm_dif(data, response, item_variable(), result$columns$person, input$group)),
                 error = function(e) {
                   showNotification(conditionMessage(e), type = "error")
                   NULL
                 }))
  })
  output$dif_plot <- renderPlot({
    req(dif())
    plot(dif())
  }, res = 100)
  output$dif_note <- renderUI(if (is.null(dif())) empty("Choose the groups and test for DIF."))
  output$dif_table <- renderUI({
    d <- req(dif())
    html_table(data.frame(Item = d$item, Group = d$group, `Compared with` = d$reference, DIF = d$DIF, `S.E.` = d$S.E.,
                          `Adjusted p-value` = I(p_text(d$p.adjusted)), Size = c(A = "Negligible", B = "Moderate", C = "Large")[d$effect],
                          check.names = FALSE), d$p.adjusted < 0.05)
  })

  output$ability <- renderUI({
    a <- eirm_ability(model())
    tagList(p(class = "hint", paste0("Reliability: ", number(attr(a, "reliability"), 2), ". The first 25 of ",
                                     format(nrow(a), big.mark = ","), " persons are shown.")),
            html_table(data.frame(Person = a$person, Ability = a$ability, `S.E.` = a$se, check.names = FALSE)[seq_len(min(25, nrow(a))), ]))
  })
  output$save_ability <- downloadHandler("eirm-abilities.csv", function(file) {
    a <- eirm_ability(model())
    utils::write.csv(data.frame(person = a$person, ability = a$ability, se = a$se), file, row.names = FALSE)
  })

  # Report --------------------------------------------------------------------------------------------

  output$code <- renderText({
    model()
    fitted_model()$code$full
  })
  output$save_report <- downloadHandler("eirm-report.html", function(file) {
    m <- model()
    e <- effects()
    plots <- list(`Person-item map` = plot(m, difficulty = TRUE))
    if (any(!e$meaning %in% c("odds", "latent trait"))) plots[["Odds ratios"]] <- plot(e)
    page <- report_page(m, fitted_model()$code, e, plots)
    writeLines(enc2utf8(page), file, useBytes = TRUE)
  })
}

shinyApp(ui, server)
