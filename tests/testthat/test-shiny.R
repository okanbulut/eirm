eirm_app <- function() shiny::shinyAppDir(system.file("shiny", package = "eirm"))

write_responses <- function() {
  path <- tempfile(fileext = ".csv")
  d <- small_verbagg
  d$answer <- d$r2
  d$r2 <- NULL
  utils::write.csv(d, path, row.names = FALSE)
  path
}

test_that("the Analyse tab shows results for any response column", {
  path <- write_responses()
  shiny::testServer(eirm_app(), {
    session$setInputs(header = TRUE, sep = ",", quote = "\"", check = TRUE, check2 = FALSE,
                      param = "Easiness", resp = "answer", vars = "btype + situ", personid = "id",
                      dataset2b = list(datapath = path, name = "responses.csv"))
    expect_match(output$dicho, "Easiness")
    expect_match(output$dicho, "btypecurse .*\\*\\*\\*")
    expect_match(output$dicho, "Number of persons: 80")
    expect_false(is.null(output$itemplot))

    session$setInputs(param = "Difficulty", check2 = TRUE)
    expect_match(output$dicho, "Difficulty")
    expect_match(output$dicho, "(Intercept)", fixed = TRUE)
  })
})

test_that("the Analyse tab explains incomplete or wrong input", {
  path <- write_responses()
  shiny::testServer(eirm_app(), {
    session$setInputs(header = TRUE, sep = ",", quote = "\"", check = FALSE, check2 = FALSE,
                      param = "Easiness", resp = "", vars = "", personid = "")
    expect_match(output$dicho, "Upload")

    session$setInputs(dataset2b = list(datapath = path, name = "responses.csv"))
    expect_error(output$dicho, "define")

    session$setInputs(resp = "nope", vars = "btype", personid = "id")
    expect_error(output$dicho, "nope")

    session$setInputs(resp = "resp")
    expect_error(output$dicho, "polyreformat")
  })
})
