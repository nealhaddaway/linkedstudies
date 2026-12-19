
test_that("passages highlight exact consecutive words in both texts safely", {
  h <- highlight_passages("A <b>One, two THREE</b> here", "one two three & more", 3L)
  expect_true(grepl('One, two THREE', h[["seed"]], fixed = TRUE))
  expect_true(grepl("&lt;b&gt;", h[["seed"]], fixed = TRUE))
  expect_true(grepl('<mark class="overlap">one two three</mark>', h[["candidate"]], fixed = TRUE))
  expect_true(grepl("&amp;", h[["candidate"]], fixed = TRUE))
  expect_false(grepl("<mark", highlight_passages("one two", "one two", 3L)[1], fixed = TRUE))
  expect_false(grepl("<mark", highlight_passages("one two three", "three two one", 3L)[1], fixed = TRUE))
})

test_that("abstracts require ten consecutive words", {
  x <- paste(letters[1:10], collapse = " ")
  expect_true(grepl("<mark", highlight_passages(x, x, 10L)[1], fixed = TRUE))
  expect_false(grepl("<mark", highlight_passages(x, x, 11L)[1], fixed = TRUE))
})

test_that("author overlap uses full words and highlights both records", {
  expect_true(has_author_overlap("Hannah De Waele", "De Waele, Hannah"))
  expect_false(has_author_overlap("A Smith", "A Jones"))
  expect_false(has_author_overlap("", "Hannah"))
  h <- highlight_authors("Hannah Smith", "Smith, B")
  expect_true(grepl('<mark class="overlap">Smith</mark>', h[["seed"]], fixed = TRUE))
  expect_true(grepl('<mark class="overlap">Smith</mark>', h[["candidate"]], fixed = TRUE))
})
