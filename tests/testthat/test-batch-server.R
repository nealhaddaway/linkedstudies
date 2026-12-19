test_that("review navigation and table edits work across seeds", {
  app <- linkedstudies_app()
  shiny::testServer(app$serverFuncSource(), {
    b <- new_batch(c("10.1234/a", "10.1234/b"))
    fake <- function(doi, limit, google, key, oak) {
      list(seed = record(doi, title = "Seed"),
        candidates = record("10.1234/c", title = "Candidate"),
        log = data.frame(route = "test", status = "ok", detail = ""))
    }
    b <- batch_step(batch_step(b, fake), fake)
    state$batch <- b
    state$seed_focus <- "10.1234/a"
    state$focus <- 1L
    state$nav <- state$nav + 1L
    session$flushReact()
    session$setInputs(next_unreviewed = 1)
    expect_equal(state$focus, 2L)
    expect_equal(state$seed_focus, "10.1234/b")
    session$setInputs(decision_edit = list(index = 2, value = "Same study"))
    expect_equal(state$batch$rows$decision[2], "Same study")
    session$setInputs(decision_edit = list(index = 2, value = "Unreviewed"))
    expect_equal(state$batch$rows$decision[2], "Unreviewed")
  })
})
