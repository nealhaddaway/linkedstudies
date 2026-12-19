test_that("DOIs are normalised without accepting malformed inputs", {
  expect_equal(normalise_doi(c("https://doi.org/10.1234/ABC", "doi:10.1234/XYZ", "no")),
    c("10.1234/abc", "10.1234/xyz", NA_character_))
})
test_that("scores are deterministic and missing signals remain visible", {
  seed <- data.frame(title = "Community climate adaptation", abstract = "Climate planning with farmers",
    authors = "A Smith; B Jones")
  candidates <- data.frame(title = c(seed$title, "Fish ecology"), abstract = c(seed$abstract, ""),
    authors = c(seed$authors, ""), relation = c("", "correction"))
  x <- score_links(seed, candidates)
  expect_equal(x$priority[1], "explicit link")
  expect_equal(x$score[x$title == seed$title], 1)
  expect_true(is.na(x$abstract_similarity[x$title == "Fish ecology"]))
  expect_equal(x, score_links(seed, candidates))
})
test_that("empty results can be scored", {
  s <- data.frame(title = "a", abstract = "", authors = "")
  expect_equal(nrow(score_links(s, s[0, ])), 0)
})
test_that("duplicate records are excluded from accepted links", {
  x <- data.frame(decision = c("Duplicate record", "Same study", "Version",
    "Unrelated", "Correction or retraction", "Unreviewed"))
  expect_equal(accepted_links(x)$decision, c("Same study", "Version", "Correction or retraction"))
  expect_equal(nrow(accepted_links(data.frame(title = "Example"))), 0)
})
