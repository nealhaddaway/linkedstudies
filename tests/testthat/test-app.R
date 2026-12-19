test_that("the Shiny app can be constructed offline", {
  app <- linkedstudies_app()
  expect_s3_class(app, "shiny.appobj")
})
