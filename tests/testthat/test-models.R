test_that("fit_grade_model recovers known coefficients (known answer)", {
  d <- make_exact_data()
  fit_a <- fit_grade_model(d[, c("G3", "studytime", "absences", "failures")], "simple")
  expect_s3_class(fit_a, "lm")
  fit_b <- fit_grade_model(d, "extended")
  expect_equal(unname(coef(fit_b)),
               c(10, 1.5, -0.2, -2, 0.3, -1, 2), tolerance = 1e-8)
})

test_that("predict_grade reproduces exact values and preserves order", {
  d <- make_exact_data()
  fit <- fit_grade_model(d, "extended")
  new <- d[c(5, 1, 9), ]
  expect_equal(predict_grade(fit, new), new$G3, tolerance = 1e-8)
  expect_length(predict_grade(fit, d), nrow(d))
})

test_that("clamp caps predictions to the 0-20 scale (edge case)", {
  d <- make_exact_data()
  fit <- fit_grade_model(d, "simple")
  extreme <- data.frame(studytime = 4, absences = 0, failures = 0)
  extreme_low <- data.frame(studytime = 1, absences = 500, failures = 3)
  big <- extreme
  big$studytime <- 100
  expect_gt(predict_grade(fit, big), 20)
  expect_equal(predict_grade(fit, big, clamp = TRUE), 20)
  expect_equal(predict_grade(fit, extreme_low, clamp = TRUE), 0)
})

test_that("fit/predict reject invalid input", {
  d <- make_exact_data()
  expect_error(fit_grade_model(list(1, 2)), "data.frame")
  expect_error(fit_grade_model(d, "bogus"), "simple")
  expect_error(fit_grade_model(d[, c("G3", "age")], "simple"), "missing model variables")
  fit <- fit_grade_model(d, "simple")
  expect_error(predict_grade("not a model", d), "lm object")
  expect_error(predict_grade(fit, 1:3), "data.frame")
  expect_error(predict_grade(fit, d[, "age", drop = FALSE]), "missing predictors")
  expect_error(predict_grade(fit, d, clamp = NA), "TRUE or FALSE")
})
