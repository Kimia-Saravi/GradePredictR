# Input helpers --------------------------------------------------------------
.check_whole <- function(x, name, lower) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x != round(x) || x < lower) {
    stop(name, " must be a single whole number >= ", lower)
  }
  as.integer(x)
}

.check_clamp <- function(clamp) {
  if (!is.logical(clamp) || length(clamp) != 1L || is.na(clamp)) {
    stop("clamp must be TRUE or FALSE")
  }
}

.check_eval_data <- function(data, formula) {
  if (!is.data.frame(data)) stop("data must be a data.frame")
  vars <- all.vars(formula)
  missing_vars <- setdiff(vars, names(data))
  if (length(missing_vars)) {
    stop("data is missing model variables: ", paste(missing_vars, collapse = ", "))
  }
  response <- vars[1L]
  if (!is.numeric(data[[response]])) stop("response '", response, "' must be numeric")
  if (anyNA(data[, vars, drop = FALSE])) {
    stop("data contains missing values; use prepare_grade_data() first")
  }
  invisible(TRUE)
}

.error_metrics <- function(actual, predicted) {
  err <- actual - predicted
  c(MSE = mean(err^2), RMSE = sqrt(mean(err^2)), MAE = mean(abs(err)))
}

#' K-fold cross-validation of a grade regression model
#'
#' Randomly assigns every student to one of `K` folds, fits the model on
#' `K - 1` folds, predicts the held-out fold, and pools the out-of-fold
#' prediction errors into MSE, RMSE and MAE. The procedure can be repeated
#' with new random folds.
#'
#' @param data Prepared data frame from [prepare_grade_data()].
#' @param model `"simple"`, `"extended"`, or a formula (see
#'   [fit_grade_model()]).
#' @param K Number of folds, a whole number with `2 <= K <= nrow(data)`.
#'   `K = nrow(data)` is leave-one-out cross-validation.
#' @param repeats Number of times the whole K-fold procedure is repeated
#'   with fresh random folds.
#' @param seed Optional integer passed to [set.seed()] for reproducibility.
#'   Note that this sets the global random seed.
#' @param clamp If `TRUE`, predictions are capped to `[0, 20]` before the
#'   errors are computed.
#' @return An object of class `grade_cv`, a list with
#'   \describe{
#'     \item{`metrics`}{One-row data frame: MSE, RMSE and MAE averaged over
#'       repeats, and `RMSE_sd` (standard deviation of RMSE across repeats,
#'       `NA` if `repeats = 1`).}
#'     \item{`by_repeat`}{Data frame with MSE, RMSE and MAE for each repeat.}
#'     \item{`predictions`}{Data frame of observed values, out-of-fold
#'       predictions and fold labels from the first repeat.}
#'     \item{`settings`}{List with the model formula, `K`, `repeats`, `seed`
#'       and `n`.}
#'     \item{`elapsed`}{Elapsed time in seconds.}
#'   }
#' @details Folds are balanced: fold sizes differ by at most one. The
#'   function stops if the smallest training set would not have more
#'   observations than model coefficients.
#' @examples
#' d <- load_student_math()
#' res <- cv_grade(d, "simple", K = 5, seed = 8670)
#' res
#' @export
cv_grade <- function(data, model = "simple", K = 5L, repeats = 1L,
                     seed = NULL, clamp = FALSE) {
  formula <- .resolve_formula(model)
  .check_eval_data(data, formula)
  n <- nrow(data)
  K <- .check_whole(K, "K", 2L)
  if (K > n) stop("K cannot exceed the number of observations (", n, ")")
  repeats <- .check_whole(repeats, "repeats", 1L)
  .check_clamp(clamp)
  p <- ncol(stats::model.matrix(formula, data = data))
  if (n - ceiling(n / K) <= p) {
    stop("Too few observations (", n, ") for K = ", K,
         " with ", p, " model coefficients")
  }
  if (!is.null(seed)) set.seed(seed)

  response <- all.vars(formula)[1L]
  y <- data[[response]]
  start <- proc.time()[["elapsed"]]
  by_repeat <- matrix(NA_real_, nrow = repeats, ncol = 3L,
                      dimnames = list(NULL, c("MSE", "RMSE", "MAE")))
  for (r in seq_len(repeats)) {
    fold <- sample(rep(seq_len(K), length.out = n))
    pred <- numeric(n)
    for (k in seq_len(K)) {
      held_out <- fold == k
      fit <- stats::lm(formula, data = data[!held_out, , drop = FALSE])
      pred[held_out] <- stats::predict(fit, newdata = data[held_out, , drop = FALSE])
    }
    if (anyNA(pred)) {
      stop("Predictions contain NA; a training fold may lack a factor level")
    }
    if (clamp) pred <- pmax(0, pmin(20, pred))
    by_repeat[r, ] <- .error_metrics(y, pred)
    if (r == 1L) first <- data.frame(observed = y, predicted = pred, fold = fold)
  }
  elapsed <- proc.time()[["elapsed"]] - start

  metrics <- data.frame(
    MSE = mean(by_repeat[, "MSE"]),
    RMSE = mean(by_repeat[, "RMSE"]),
    MAE = mean(by_repeat[, "MAE"]),
    RMSE_sd = if (repeats > 1L) stats::sd(by_repeat[, "RMSE"]) else NA_real_
  )
  structure(
    list(metrics = metrics,
         by_repeat = as.data.frame(by_repeat),
         predictions = first,
         settings = list(model = formula, K = K, repeats = repeats,
                         seed = seed, n = n),
         elapsed = elapsed),
    class = "grade_cv"
  )
}

#' Repeated random train/test splits of a grade regression model
#'
#' Repeatedly draws a random training set (without replacement), fits the
#' model on it, and measures RMSE and MAE on the remaining students.
#'
#' @inheritParams cv_grade
#' @param n_sim Number of random splits.
#' @param train_prop Proportion of students used for training, strictly
#'   between 0 and 1.
#' @return An object of class `grade_splits`, a list with
#'   \describe{
#'     \item{`results`}{Data frame with `sim`, `RMSE` and `MAE` for every
#'       split.}
#'     \item{`summary`}{One-row data frame with the mean and standard
#'       deviation of RMSE and MAE across splits.}
#'     \item{`settings`}{List with the model formula, `n_sim`, `train_prop`,
#'       `seed` and `n`.}
#'     \item{`elapsed`}{Elapsed time in seconds.}
#'   }
#' @examples
#' d <- load_student_math()
#' res <- repeated_split_grade(d, "extended", n_sim = 20, seed = 8670)
#' res
#' @export
repeated_split_grade <- function(data, model = "simple", n_sim = 100L,
                                 train_prop = 0.8, seed = NULL, clamp = FALSE) {
  formula <- .resolve_formula(model)
  .check_eval_data(data, formula)
  n <- nrow(data)
  n_sim <- .check_whole(n_sim, "n_sim", 1L)
  if (!is.numeric(train_prop) || length(train_prop) != 1L ||
      !is.finite(train_prop) || train_prop <= 0 || train_prop >= 1) {
    stop("train_prop must be a single number strictly between 0 and 1")
  }
  .check_clamp(clamp)
  n_train <- floor(train_prop * n)
  p <- ncol(stats::model.matrix(formula, data = data))
  if (n_train <= p) stop("Training set too small for ", p, " model coefficients")
  if (n - n_train < 1L) stop("Test set is empty; lower train_prop")
  if (!is.null(seed)) set.seed(seed)

  response <- all.vars(formula)[1L]
  rmse <- numeric(n_sim)
  mae <- numeric(n_sim)
  start <- proc.time()[["elapsed"]]
  for (s in seq_len(n_sim)) {
    train_idx <- sample(seq_len(n), size = n_train, replace = FALSE)
    train <- data[train_idx, , drop = FALSE]
    test <- data[-train_idx, , drop = FALSE]
    fit <- stats::lm(formula, data = train)
    pred <- stats::predict(fit, newdata = test)
    if (anyNA(pred)) {
      stop("Predictions contain NA; the training set may lack a factor level")
    }
    if (clamp) pred <- pmax(0, pmin(20, pred))
    m <- .error_metrics(test[[response]], pred)
    rmse[s] <- m[["RMSE"]]
    mae[s] <- m[["MAE"]]
  }
  elapsed <- proc.time()[["elapsed"]] - start

  structure(
    list(results = data.frame(sim = seq_len(n_sim), RMSE = rmse, MAE = mae),
         summary = data.frame(
           RMSE_mean = mean(rmse),
           RMSE_sd = if (n_sim > 1L) stats::sd(rmse) else NA_real_,
           MAE_mean = mean(mae),
           MAE_sd = if (n_sim > 1L) stats::sd(mae) else NA_real_),
         settings = list(model = formula, n_sim = n_sim,
                         train_prop = train_prop, seed = seed, n = n),
         elapsed = elapsed),
    class = "grade_splits"
  )
}

#' Print cross-validation results
#'
#' @param x A `grade_cv` or `grade_splits` object.
#' @param digits Number of significant digits to print.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @export
print.grade_cv <- function(x, digits = 4, ...) {
  s <- x$settings
  cat("K-fold cross-validation (GradePredictR)\n")
  cat("Model:   ", deparse(s$model), "\n", sep = "")
  cat("n = ", s$n, ", K = ", s$K, ", repeats = ", s$repeats, "\n", sep = "")
  print(signif(x$metrics, digits), row.names = FALSE)
  cat("Elapsed: ", format(round(x$elapsed, 3)), " s\n", sep = "")
  invisible(x)
}

#' @rdname print.grade_cv
#' @export
print.grade_splits <- function(x, digits = 4, ...) {
  s <- x$settings
  cat("Repeated random train/test splits (GradePredictR)\n")
  cat("Model:   ", deparse(s$model), "\n", sep = "")
  cat("n = ", s$n, ", n_sim = ", s$n_sim, ", train_prop = ", s$train_prop,
      "\n", sep = "")
  print(signif(x$summary, digits), row.names = FALSE)
  cat("Elapsed: ", format(round(x$elapsed, 3)), " s\n", sep = "")
  invisible(x)
}
