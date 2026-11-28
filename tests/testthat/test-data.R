test_that("bundled data has the expected shape (known answer)", {
  d <- load_student_math()
  expect_equal(nrow(d), 395L)
  expect_equal(ncol(d), 7L)
  expect_false(anyNA(d))
  expect_false(any(c("G1", "G2") %in% names(d)))
  expect_s3_class(d$schoolsup, "factor")
  expect_equal(levels(d$higher), c("no", "yes"))
  expect_true(all(d$G3 >= 0 & d$G3 <= 20))
})

test_that("a data frame input gives the same result as the file path", {
  path <- system.file("extdata", "student-mat.csv", package = "GradePredictR")
  raw <- read.csv(path, sep = ";")
  expect_equal(prepare_grade_data(raw), prepare_grade_data(path))
})

test_that("incomplete rows are removed with a message (edge case)", {
  path <- system.file("extdata", "student-mat.csv", package = "GradePredictR")
  raw <- read.csv(path, sep = ";")
  raw$absences[c(3, 10)] <- NA
  expect_message(d <- prepare_grade_data(raw), "Removed 2 incomplete rows")
  expect_equal(nrow(d), 393L)
})

test_that("invalid inputs are rejected with useful messages", {
  expect_error(prepare_grade_data("no_such_file.csv"), "File not found")
  expect_error(prepare_grade_data(42), "data.frame")
  path <- system.file("extdata", "student-mat.csv", package = "GradePredictR")
  raw <- read.csv(path, sep = ";")
  expect_error(prepare_grade_data(raw[, setdiff(names(raw), "age")]),
               "Missing required columns: age")
  bad <- raw
  bad$higher[1] <- "maybe"
  expect_error(prepare_grade_data(bad), "yes/no")
  empty <- raw
  empty$G3 <- NA
  expect_error(suppressMessages(prepare_grade_data(empty)), "No complete observations")
})
