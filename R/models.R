# Turn a model specification into a formula --------------------------------
.resolve_formula <- function(model) {
  if (inherits(model, "formula")) {
    if (length(model) != 3L) stop("model formula must have a response on the left side")
    return(model)
  }
  if (!is.character(model) || length(model) != 1L ||
      !model %in% c("simple", "extended")) {
    stop("model must be 'simple', 'extended', or a formula")
  }
  switch(model,
    simple   = G3 ~ studytime + absences + failures,
    extended = G3 ~ studytime + absences + failures + age + schoolsup + higher
  )
}

#' Fit Model A (simple) or Model B (extended) for the final grade G3
#'
#' Fits an ordinary least squares regression with [stats::lm()].
#'
#' @param data Prepared data frame returned by [prepare_grade_data()].
#' @param model `"simple"` (`G3 ~ studytime + absences + failures`),
#'   `"extended"` (adds `age`, `schoolsup` and `higher`), or a custom
#'   formula whose variables are columns of `data`.
#' @return An object of class `lm`.
#' @examples
#' d <- load_student_math()
#' fit <- fit_grade_model(d, "simple")
#' coef(fit)
#' @export
fit_grade_model <- function(data, model = "simple") {
  if (!is.data.frame(data)) stop("data must be a data.frame")
  formula <- .resolve_formula(model)
  required <- all.vars(formula)
  if (!all(required %in% names(data))) {
    stop("data is missing model variables: ",
         paste(setdiff(required, names(data)), collapse = ", "))
  }
  stats::lm(formula, data = data, na.action = stats::na.fail)
}

#' Predict final grades from a fitted grade regression model
#'
#' @param model Fitted object returned by [fit_grade_model()].
#' @param new_data Data frame containing the predictor columns used in
#'   `model`.
#' @param clamp If `TRUE`, predictions are capped to the grade scale
#'   `[0, 20]`. Defaults to `FALSE`.
#' @return A numeric vector of predictions in the same order as the rows of
#'   `new_data`.
#' @examples
#' d <- load_student_math()
#' fit <- fit_grade_model(d, "extended")
#' head(predict_grade(fit, d))
#' @export
predict_grade <- function(model, new_data, clamp = FALSE) {
  if (!inherits(model, "lm")) stop("model must be an lm object")
  if (!is.data.frame(new_data)) stop("new_data must be a data.frame")
  if (!is.logical(clamp) || length(clamp) != 1L || is.na(clamp)) {
    stop("clamp must be TRUE or FALSE")
  }
  required <- all.vars(stats::delete.response(stats::terms(model)))
  if (!all(required %in% names(new_data))) {
    stop("new_data is missing predictors: ",
         paste(setdiff(required, names(new_data)), collapse = ", "))
  }
  result <- as.numeric(stats::predict(model, newdata = new_data))
  if (clamp) result <- pmax(0, pmin(20, result))
  result
}
