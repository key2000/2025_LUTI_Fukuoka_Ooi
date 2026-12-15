# A_i=1 で、変更前と変更後のメインの fitness が完全に一致するか（解析J＋Newton＋前回の解から）
# 実行（リポジトリルート）：Rscript project_log/employment-centers/04_amenity-term/check_identity.R <model_setup> <メインのパス> <tag> <出力rds> [点の数]
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1], src = .args[2], tag = .args[3])
.n <- if (length(.args) > 4) as.integer(.args[5]) else 4
use_analytic_jac <- TRUE; warm_start_lu <- TRUE
pts <- param_points()[seq_len(.n)]
out <- sapply(names(pts), function(nm) {
  t0 <- Sys.time(); f <- calibration_fitness_housing_survey(c(pts[[nm]]$p, pts[[nm]]$k))
  cat(sprintf("  [%s %s] %s fitness=%.15g %.1f秒\n", .args[1], .args[3], nm, f, as.numeric(Sys.time() - t0, units = "secs")))
  f
})
saveRDS(out, .args[4])
