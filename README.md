# GradePredictR

An R package that predicts the final mathematics grade (`G3`) of secondary-school students and evaluates the prediction error with cross-validation.

**Course:** STAT 8670, Computational Methods in Statistics (Fall 2026)
**Group:** GradePredictR
**Members:** Zidu Peng, Kimia Daliran Saravi, Qiaoting Gao
**Contact:** zpeng9@student.gsu.edu, kdaliransaravi1@student.gsu.edu, qgao3@student.gsu.edu

## What it does

- `prepare_grade_data()` / `load_student_math()`: read and clean the UCI *Student Performance* data (mathematics course, 395 students).
- `fit_grade_model()` / `predict_grade()`: Model A (`G3 ~ studytime + absences + failures`) and Model B (adds `age`, `schoolsup`, `higher`) by ordinary least squares. `G1` and `G2` are intentionally excluded.
- `cv_grade()`: K-fold cross-validation (including leave-one-out) with repeats; returns MSE, RMSE, MAE, out-of-fold predictions and timing. The fold assignment, the train/predict loop and the error metrics are implemented in this package.
- `repeated_split_grade()`: repeated random train/test splits with mean and standard deviation of RMSE and MAE.

`lm()` and `predict()` from base R are used as the fitting engine. `boot::cv.glm` is used only as the independent reference in the tests and experiments.

## Installation

```r
# from GitHub (replace with the group's repository URL)
# install.packages("remotes")
remotes::install_github("Kimia-Saravi/GradePredictR", ref = "v0.1.0", build_vignettes = TRUE)

# or from a local copy of the source folder
install.packages(".", repos = NULL, type = "source")
```

Requires R >= 4.0.0. Suggested packages (tests and vignette): `testthat`, `boot`, `knitr`, `rmarkdown`.

## Minimal example

```r
library(GradePredictR)
d   <- load_student_math()
res <- cv_grade(d, "extended", K = 5, seed = 8670)
res
```

A longer worked example is in the vignette: `vignette("GradePredictR")`.

## Tests, checks and experiments

```r
# unit tests (from the package root)
devtools::test()
# full package check; save the output as check_log.txt for submission
devtools::check()
# or from a shell
#   R CMD build .
#   R CMD check --as-cran GradePredictR_0.1.0.tar.gz
```

To regenerate the tables and figures used in the report (seed 8670; needs the package installed):

```sh
Rscript inst/experiments/run_experiments.R inst/experiments/output
```

If you edit roxygen comments, regenerate the help files and `NAMESPACE` with `devtools::document()`.

## Data and attribution

- Data: Cortez, P. and Silva, A. (2008). *Using data mining to predict secondary school student performance.* UCI Machine Learning Repository, https://archive.ics.uci.edu/dataset/320/student+performance. A copy of `student-mat.csv` is in `inst/extdata/`.
- Methods: K-fold cross-validation as described in James, Witten, Hastie and Tibshirani, *An Introduction to Statistical Learning*.
- Reference implementation in tests and experiments: `boot::cv.glm` (Canty and Ripley, `boot` package).

## Software versions

Results in the report were produced with R 4.3.2 on Windows 11 (x86_64, 64-bit), with `testthat` 3.2.3, `boot` 1.3-31, `knitr` 1.50, `rmarkdown` 2.29, `devtools` 2.4.5 and `roxygen2` 7.3.2. The full session information is written to `inst/experiments/output/sessionInfo.txt` when the experiments are run.

`R CMD check` (run with `devtools::check()`): 0 errors, 0 warnings, 0 notes. The log is in `check_log.txt`. On a machine that cannot verify the current time, check may report one harmless note ("unable to verify current time"); setting `Sys.setenv("_R_CHECK_SYSTEM_CLOCK_" = "0")` removes it.

## License

MIT (see `LICENSE`).
