test_that("batch processes DOIs incrementally and records failures", {
  fake <- function(doi, limit, google, key, oak) {
    if (doi == "10.1234/b") stop("unavailable")
    list(seed = record(doi, title = "Seed"),
      candidates = record("10.1234/c", title = "Candidate"),
      log = data.frame(route = "test", status = "ok", detail = ""))
  }
  b <- new_batch(c("10.1234/a", "10.1234/b", "10.1234/a"))
  expect_true(valid_batch(b))
  expect_equal(nrow(b$queue), 2L)
  b <- batch_step(b, fake)
  expect_equal(b$queue$status, c("Completed", "Pending"))
  b <- batch_step(b, fake)
  expect_equal(b$queue$status, c("Completed", "Failed"))
  expect_equal(b$queue$attempts, c(1L, 1L))
  expect_true(valid_batch(b))
  b <- queue_retry(b, "10.1234/b")
  expect_equal(b$queue$status, c("Completed", "Pending"))
})

test_that("retry preserves existing decisions and candidate positions", {
  old <- record("10.1234/c", title = "Old")
  old$seed_doi <- "10.1234/a"; old$decision <- "Same study"; old$notes <- "Checked"
  fresh <- old
  fresh$title <- "Updated"; fresh$decision <- "Unreviewed"; fresh$notes <- ""
  fresh <- rbind(fresh, transform(fresh, doi = "10.1234/d", title = "New"))
  merged <- merge_batch_candidates(old, fresh, "10.1234/a")
  expect_equal(merged$doi, c("10.1234/c", "10.1234/d"))
  expect_equal(merged$decision, c("Same study", "Unreviewed"))
  expect_equal(merged$notes[1], "Checked")
  expect_equal(merged$title[1], "Updated")
})

test_that("partial routes are retryable and credentials are not stored", {
  fake <- function(doi, limit, google, key, oak) {
    list(seed = record(doi, title = "Seed"), candidates = empty_records(),
      log = data.frame(route = "test", status = "unavailable", detail = "Timeout"))
  }
  b <- batch_step(new_batch("10.1234/a"), fake, key = "secret-key", oak = "other-key")
  expect_equal(b$queue$status, "Partial")
  expect_false(any(grepl("secret-key|other-key", capture.output(str(b)))))
  expect_equal(queue_retry(b)$queue$status, "Pending")
  expect_false(valid_batch(list(format_version = 99L)))
})
