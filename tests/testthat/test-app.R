test_that("the Shiny app can be constructed offline", {
  app <- linkedstudies_app()
  expect_s3_class(app, "shiny.appobj")
})

test_that("the example is used only for untouched empty input", {
  expect_true(should_use_example("", FALSE, FALSE))
  expect_true(should_use_example(NULL, FALSE, NULL))
  expect_false(should_use_example("", FALSE, TRUE))
  expect_false(should_use_example("", TRUE, FALSE))
  expect_false(should_use_example("10.1234/example", FALSE, FALSE))
})
