test_that("document type choices and Other validation work", {
  expect_length(same_study_types(), 7L)
  expect_true(valid_same_type("Dataset"))
  expect_false(valid_same_type(""))
  expect_false(valid_same_type("Other (please specify)", "  "))
  expect_true(valid_same_type("Other (please specify)", "Working paper"))
})

test_that("older checkpoints gain document type fields", {
  b <- new_batch("10.1234/a")
  b$rows <- data.frame(decision = "Same study", notes = "Reviewed")
  b <- upgrade_batch(b)
  expect_equal(b$rows$same_study_type, "")
  expect_equal(b$rows$same_study_other, "")
  expect_equal(b$rows$decision, "Same study")
})

test_that("retry retains document type and specification", {
  old <- add_review_fields(record("10.1234/c", title = "Old"))
  old$seed_doi <- "10.1234/a"; old$decision <- "Same study"; old$notes <- ""
  old$same_study_type <- "Other (please specify)"; old$same_study_other <- "Working paper"
  fresh <- old
  fresh$decision <- "Unreviewed"; fresh$same_study_type <- ""; fresh$same_study_other <- ""
  merged <- merge_batch_candidates(old, fresh, "10.1234/a")
  expect_equal(merged$same_study_type, "Other (please specify)")
  expect_equal(merged$same_study_other, "Working paper")
})

test_that("same study review saves the selected document type", {
  app <- linkedstudies_app()
  shiny::testServer(app$serverFuncSource(), {
    fake <- function(doi, limit, google, key, oak) {
      list(seed = record(doi, title = "Seed"),
        candidates = record("10.1234/c", title = "Candidate"),
        log = data.frame(route = "test", status = "ok", detail = ""))
    }
    state$batch <- batch_step(new_batch("10.1234/a"), fake)
    state$focus <- 1L
    state$seed_focus <- "10.1234/a"
    state$nav <- state$nav + 1L
    session$flushReact()
    session$setInputs(decision = "Same study", same_type = "Dataset", notes = "", save = 1)
    expect_equal(state$batch$rows$decision, "Same study")
    expect_equal(state$batch$rows$same_study_type, "Dataset")
    session$setInputs(decision_edit = list(index = 1, value = "Unreviewed"))
    expect_equal(state$batch$rows$same_study_type, "")
  })
})
