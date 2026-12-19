test_that("metadata conversion preserves DOI and missing fields", {
  x <- oa_record(list(doi = "https://doi.org/10.1234/ABC", display_name = "Example",
    abstract_inverted_index = list(Hello = list(0), world = list(1)),
    authorships = list(list(author = list(display_name = "A Smith"))),
    publication_year = 2024, id = "https://openalex.org/W1"))
  expect_equal(x$doi, "10.1234/abc")
  expect_equal(x$abstract, "Hello world")
  expect_equal(x$authors, "A Smith")
})
test_that("merging preserves evidence and removes the seed", {
  x <- rbind(record("10.1234/a", "Seed"), record("10.1234/b", "Other", source = "A"),
    record("10.1234/b", source = "B", relation = "is-version-of"))
  y <- merge_records(x, "10.1234/a")
  expect_equal(nrow(y), 1)
  expect_equal(y$title, "Other")
  expect_equal(y$source, "A; B")
  expect_equal(y$relation, "is-version-of")
})
