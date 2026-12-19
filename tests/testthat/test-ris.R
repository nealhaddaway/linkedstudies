test_that("RIS uploads preserve missing DOI counts and resolve DOI URLs", {
  f <- tempfile(fileext = ".ris")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("TY  - JOUR", "TI  - First", "DO  - 10.1234/ABC", "ER  -",
    "TY  - JOUR", "UR  - https://doi.org/10.1234/XYZ", "ER  -",
    "TY  - THES", "TI  - Missing DOI", "ER  -",
    "TY  - JOUR", "DO  - 10.1234/LAST"), f)
  expect_equal(ris_dois(f), c("10.1234/abc", "10.1234/xyz", NA_character_, "10.1234/last"))
})
