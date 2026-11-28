test_that("cv_grade equals a hand-written K-fold loop with the same folds (reference)", {
  d <- load_student_math()
  res <- cv_grade(d, "simple", K = 5, seed = 8670)

  set.seed(8670)
  fold <- sample(rep(1:5, length.out = nrow(d)))
  pred <- numeric(nrow(d))
  for (k in 1:5) {
    fit <- lm(G3 ~ studytime + absences + failures, data = d[fold != k, ])
    pred[fold == k] <- predict(fit, newdata = d[fold == k, ])
  }
  mse <- mean((d$G3 - pred)^2)
  expect_equal(res$metrics$MSE, mse, tolerance = 1e-10)
  expect_equal(res$metrics$RMSE, sqrt(mse), tolerance = 1e-10)
  expect_equal(res$metrics$MAE, mean(abs(d$G3 - pred)), tolerance = 1e-10)
  expect_equal(res$predictions$predicted, pred, tolerance = 1e-10)
})

test_that("leave-one-out CV matches the closed-form PRESS statistic (known answer)", {
  d <- load_student_math()
  for (m in c("simple", "extended")) {
    res <- cv_grade(d, m, K = nrow(d), seed = 1)
    fit <- fit_grade_model(d, m)
    press <- mean((residuals(fit) / (1 - hatvalues(fit)))^2)
    expect_equal(res$metrics$MSE, press, tolerance = 1e-8)
  }
})

test_that("cv_grade agrees with boot::cv.glm for leave-one-out (reference)", {
  skip_if_not_installed("boot")
  d <- load_student_math()
  f <- G3 ~ studytime + absences + failures
  ref <- boot::cv.glm(d, glm(f, data = d), K = nrow(d))$delta[1]
  res <- cv_grade(d, f, K = nrow(d), seed = 1)
  expect_equal(res$metrics$MSE, ref, tolerance = 1e-6)
})

test_that("noiseless data gives zero cross-validation error", {
  d <- make_exact_data()
  res <- cv_grade(d, "extended", K = 5, seed = 2)
  expect_lt(res$metrics$RMSE, 1e-8)
})

test_that("results are reproducible and respond to the seed", {
  d <- load_student_math()
  a <- cv_grade(d, "extended", K = 5, repeats = 3, seed = 42)
  b <- cv_grade(d, "extended", K = 5, repeats = 3, seed = 42)
  c2 <- cv_grade(d, "extended", K = 5, repeats = 3, seed = 43)
  expect_equal(a$by_repeat, b$by_repeat)
  expect_false(isTRUE(all.equal(a$by_repeat, c2$by_repeat)))
  expect_equal(nrow(a$by_repeat), 3L)
  expect_false(is.na(a$metrics$RMSE_sd))
  expect_true(is.na(cv_grade(d, "simple", seed = 1)$metrics$RMSE_sd))
})

test_that("folds are balanced and cover every student (edge case)", {
  d <- load_student_math()
  res <- cv_grade(d, "simple", K = 7, seed = 3)
  sizes <- table(res$predictions$fold)
  expect_equal(sum(sizes), nrow(d))
  expect_lte(max(sizes) - min(sizes), 1L)
  expect_equal(nrow(res$predictions), nrow(d))
})

test_that("clamp changes errors only through capped predictions", {
  d <- load_student_math()
  a <- cv_grade(d, "extended", K = 5, seed = 4)
  b <- cv_grade(d, "extended", K = 5, seed = 4, clamp = TRUE)
  expect_true(all(b$predictions$predicted >= 0 & b$predictions$predicted <= 20))
  expect_lte(b$metrics$MSE, a$metrics$MSE + 1e-12)
})

test_that("cv_grade rejects invalid input", {
  d <- load_student_math()
  expect_error(cv_grade(d, K = 1), "K must be")
  expect_error(cv_grade(d, K = 0), "K must be")
  expect_error(cv_grade(d, K = 2.5), "K must be")
  expect_error(cv_grade(d, K = "5"), "K must be")
  expect_error(cv_grade(d, K = nrow(d) + 1), "cannot exceed")
  expect_error(cv_grade(d, repeats = 0), "repeats must be")
  expect_error(cv_grade(d, clamp = NA), "TRUE or FALSE")
  expect_error(cv_grade(d, model = "bogus"), "simple")
  expect_error(cv_grade(as.matrix(d)), "data.frame")
  expect_error(cv_grade(d[, c("G3", "age")], "simple"), "missing model variables")
  with_na <- d
  with_na$absences[1] <- NA
  expect_error(cv_grade(with_na), "missing values")
  expect_error(cv_grade(d[1:6, ], "extended", K = 2), "Too few observations")
})

test_that("repeated_split_grade works and validates input", {
  d <- load_student_math()
  res <- repeated_split_grade(d, "simple", n_sim = 25, train_prop = 0.8, seed = 8670)
  expect_s3_class(res, "grade_splits")
  expect_equal(nrow(res$results), 25L)
  expect_equal(res$summary$RMSE_mean, mean(res$results$RMSE), tolerance = 1e-12)

  set.seed(8670)
  n_train <- floor(0.8 * nrow(d))
  idx <- sample(1:nrow(d), size = n_train, replace = FALSE)
  fit <- lm(G3 ~ studytime + absences + failures, data = d[idx, ])
  err <- d$G3[-idx] - predict(fit, newdata = d[-idx, ])
  expect_equal(res$results$RMSE[1], sqrt(mean(err^2)), tolerance = 1e-10)

  again <- repeated_split_grade(d, "simple", n_sim = 25, seed = 8670)
  expect_equal(res$results, again$results)

  expect_error(repeated_split_grade(d, train_prop = 1), "strictly between")
  expect_error(repeated_split_grade(d, train_prop = 0), "strictly between")
  expect_error(repeated_split_grade(d, n_sim = 0), "n_sim must be")
  expect_error(repeated_split_grade(d[1:6, ], "extended"), "too small")
})

test_that("print methods run and return the object invisibly", {
  d <- load_student_math()
  r1 <- cv_grade(d, "simple", K = 5, seed = 1)
  r2 <- repeated_split_grade(d, "simple", n_sim = 5, seed = 1)
  expect_output(print(r1), "K-fold cross-validation")
  expect_output(print(r2), "Repeated random")
  capture.output(ret <- print(r1))
  expect_identical(ret, r1)
})
