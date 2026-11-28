# Noiseless data generated from a known linear model, used for known-answer tests
make_exact_data <- function(n = 80, seed = 1) {
  set.seed(seed)
  d <- data.frame(
    studytime = sample(1:4, n, replace = TRUE),
    absences  = sample(0:20, n, replace = TRUE),
    failures  = sample(0:3, n, replace = TRUE),
    age       = sample(15:19, n, replace = TRUE),
    schoolsup = factor(sample(c("no", "yes"), n, replace = TRUE), levels = c("no", "yes")),
    higher    = factor(sample(c("no", "yes"), n, replace = TRUE), levels = c("no", "yes"))
  )
  d$G3 <- 10 + 1.5 * d$studytime - 0.2 * d$absences - 2 * d$failures +
    0.3 * d$age - 1 * (d$schoolsup == "yes") + 2 * (d$higher == "yes")
  d
}
