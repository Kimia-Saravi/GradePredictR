# Reproducible experiments for the GradePredictR report.
#
# Usage (from the package root, package installed):
#   Rscript inst/experiments/run_experiments.R [output_dir]
#
# Requires: GradePredictR, boot (recommended package, ships with R).
# All results use seed 8670. Output: CSV tables, PNG figures, sessionInfo.

suppressPackageStartupMessages({
  library(GradePredictR)
  library(boot)
})

args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args)) args[1] else "inst/experiments/output"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

SEED <- 8670
REPS <- 50                     # replications of the K-fold procedure
d <- load_student_math()
formulas <- list(
  "Model A" = G3 ~ studytime + absences + failures,
  "Model B" = G3 ~ studytime + absences + failures + age + schoolsup + higher
)

# ---- Part 1: correctness check against boot::cv.glm (leave-one-out) -------
# Leave-one-out CV has no randomness, so the two implementations must agree.
correctness <- do.call(rbind, lapply(names(formulas), function(nm) {
  f <- formulas[[nm]]
  ours <- cv_grade(d, f, K = nrow(d), seed = SEED)$metrics$MSE
  ref  <- boot::cv.glm(d, glm(f, data = d), K = nrow(d))$delta[1]
  data.frame(Model = nm, GradePredictR_MSE = ours, boot_cv.glm_MSE = ref,
             abs_difference = abs(ours - ref))
}))
write.csv(correctness, file.path(out_dir, "correctness_loocv.csv"), row.names = FALSE)

# ---- Part 2: two settings, K = 5 vs K = 10, Model A vs Model B -------------
# Compare our implementation with boot::cv.glm using the same K and the same
# number of replications; record accuracy (mean MSE, RMSE) and timing.
one_setting <- function(nm, K) {
  f <- formulas[[nm]]
  t_ours <- system.time(
    ours <- cv_grade(d, f, K = K, repeats = REPS, seed = SEED)
  )[["elapsed"]]
  set.seed(SEED)
  t_ref <- system.time(
    ref <- vapply(seq_len(REPS), function(i) {
      boot::cv.glm(d, glm(f, data = d), K = K)$delta[1]
    }, numeric(1))
  )[["elapsed"]]
  rbind(
    data.frame(Model = nm, K = K, Method = "GradePredictR",
               MSE_mean = ours$metrics$MSE, RMSE_mean = ours$metrics$RMSE,
               RMSE_sd = ours$metrics$RMSE_sd, MAE_mean = ours$metrics$MAE,
               seconds = t_ours),
    data.frame(Model = nm, K = K, Method = "boot::cv.glm",
               MSE_mean = mean(ref), RMSE_mean = mean(sqrt(ref)),
               RMSE_sd = sd(sqrt(ref)), MAE_mean = NA_real_,
               seconds = t_ref)
  )
}
grid <- expand.grid(Model = names(formulas), K = c(5, 10), stringsAsFactors = FALSE)
comparison <- do.call(rbind, Map(one_setting, grid$Model, grid$K))
rownames(comparison) <- NULL
write.csv(comparison, file.path(out_dir, "comparison_kfold.csv"), row.names = FALSE)

# ---- Part 3: repeated random 80/20 splits ----------------------------------
splits <- do.call(rbind, lapply(names(formulas), function(nm) {
  r <- repeated_split_grade(d, formulas[[nm]], n_sim = 100, seed = SEED)
  cbind(Model = nm, r$summary)
}))
write.csv(splits, file.path(out_dir, "repeated_splits.csv"), row.names = FALSE)

# ---- Figures ---------------------------------------------------------------
png(file.path(out_dir, "fig_oof_predictions.png"), width = 1000, height = 500, res = 120)
par(mfrow = c(1, 2))
for (nm in names(formulas)) {
  p <- cv_grade(d, formulas[[nm]], K = 5, seed = SEED)$predictions
  plot(p$observed, p$predicted, pch = 16, col = "#00000055",
       xlab = "Observed G3", ylab = "Out-of-fold predicted G3", main = nm)
  abline(0, 1, lty = 2)
}
dev.off()

png(file.path(out_dir, "fig_rmse_by_repeat.png"), width = 1000, height = 500, res = 120)
rm_list <- lapply(names(formulas), function(nm)
  repeated_split_grade(d, formulas[[nm]], n_sim = 100, seed = SEED)$results$RMSE)
boxplot(rm_list, names = names(formulas), ylab = "Test-set RMSE",
        main = "100 random 80/20 splits")
dev.off()

# ---- Environment -----------------------------------------------------------
writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
cat("Done. Files written to", normalizePath(out_dir), "\n")
print(correctness)
print(comparison)
print(splits)
