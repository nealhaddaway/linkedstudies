test_that("the Shiny app can be constructed offline", {
  app <- linkedstudies_app()
  expect_s3_class(app, "shiny.appobj")
})

test_that("empty input uses the example only without an upload", {
  expect_equal(resolve_doi_input("", FALSE), "10.1126/sciadv.adt4063")
  expect_equal(resolve_doi_input(NULL, FALSE), "10.1126/sciadv.adt4063")
  expect_equal(resolve_doi_input("", TRUE), "")
  expect_equal(resolve_doi_input("10.1234/example", FALSE), "10.1234/example")
})
