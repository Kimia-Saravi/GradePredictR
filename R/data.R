#' GradePredictR: student grade prediction and model evaluation
#'
#' Data preparation, linear regression models for the final grade `G3`, and
#' cross-validation tools (K-fold and repeated random splits).
#'
#' @keywords internal
#' @importFrom stats delete.response lm model.matrix na.fail na.omit predict sd terms
#' @importFrom utils read.csv
"_PACKAGE"

# Variables used by the two regression specifications
.grade_vars <- c("G3", "studytime", "absences", "failures",
                 "age", "schoolsup", "higher")

#' Read and prepare the UCI student math performance data
#'
#' Reads the semicolon-delimited `student-mat.csv` file (or accepts a data
#' frame with the same columns), keeps the response `G3` and the six
#' predictors, encodes the yes/no columns `schoolsup` and `higher` as
#' factors with levels `c("no", "yes")`, and removes incomplete rows.
#'
#' @param data Path to `student-mat.csv`, or a data frame containing the
#'   columns `G3`, `studytime`, `absences`, `failures`, `age`, `schoolsup`
#'   and `higher`.
#' @return A data frame with 7 columns and no missing values. Rows removed
#'   because of missing values are reported with a message.
#' @details `G1` and `G2` (earlier period grades) are intentionally dropped:
#'   the models are meant to predict `G3` without them.
#' @examples
#' path <- system.file("extdata", "student-mat.csv", package = "GradePredictR")
#' d <- prepare_grade_data(path)
#' dim(d)
#' @export
prepare_grade_data <- function(data) {
  if (is.character(data) && length(data) == 1L) {
    if (!file.exists(data)) stop("File not found: ", data)
    data <- utils::read.csv(data, sep = ";", stringsAsFactors = FALSE)
  }
  if (!is.data.frame(data)) stop("data must be a data.frame or a CSV file path")
  missing_vars <- setdiff(.grade_vars, names(data))
  if (length(missing_vars)) {
    stop("Missing required columns: ", paste(missing_vars, collapse = ", "))
  }
  d <- data[, .grade_vars, drop = FALSE]
  for (nm in c("G3", "studytime", "absences", "failures", "age")) {
    if (is.factor(d[[nm]])) d[[nm]] <- as.character(d[[nm]])
    d[[nm]] <- suppressWarnings(as.numeric(d[[nm]]))
  }
  for (nm in c("schoolsup", "higher")) {
    observed <- unique(stats::na.omit(as.character(d[[nm]])))
    if (!all(observed %in% c("yes", "no"))) {
      stop(nm, " must contain only yes/no values")
    }
    d[[nm]] <- factor(as.character(d[[nm]]), levels = c("no", "yes"))
  }
  n_before <- nrow(d)
  d <- stats::na.omit(d)
  if (!nrow(d)) stop("No complete observations remaining after preprocessing")
  rownames(d) <- NULL
  if (nrow(d) < n_before) {
    message("Removed ", n_before - nrow(d), " incomplete rows")
  }
  if (any(d$G3 < 0 | d$G3 > 20)) {
    warning("G3 has values outside the 0-20 grade scale")
  }
  d
}

#' Load the bundled student math data
#'
#' Convenience wrapper that reads the copy of `student-mat.csv` shipped with
#' the package and passes it through [prepare_grade_data()].
#'
#' @return The prepared data frame (395 students, 7 columns).
#' @examples
#' d <- load_student_math()
#' str(d)
#' @export
load_student_math <- function() {
  path <- system.file("extdata", "student-mat.csv", package = "GradePredictR")
  if (!nzchar(path)) stop("Bundled data file not found; is the package installed?")
  prepare_grade_data(path)
}
