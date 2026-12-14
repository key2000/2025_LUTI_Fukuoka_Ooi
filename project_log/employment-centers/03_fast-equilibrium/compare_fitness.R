# 較正の fitness を、従来（数値微分・毎回 v_start から）、案A（解析ヤコビ行列）、案A＋B（＋前回の解から）で比べる
# 実行（リポジトリルート）：Rscript project_log/employment-centers/03_fast-equilibrium/compare_fitness.R <model_setup> [従来を回す点の数]
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1])
n_old <- if (length(.args) > 1) as.integer(.args[2]) else 4
modes <- list(old = c(FALSE, FALSE), A = c(TRUE, FALSE), AB = c(TRUE, TRUE))
pts <- param_points()
out <- list()
for (k in seq_along(pts)) for (m in names(modes)) {
  if (m == "old" && k > n_old) next
  use_analytic_jac <- modes[[m]][1]; warm_start_lu <- modes[[m]][2]
  x <- c(pts[[k]]$p, pts[[k]]$k)
  t0 <- Sys.time(); f <- calibration_fitness_housing_survey(x)
  out[[length(out) + 1]] <- data.frame(point = names(pts)[k], mode = m, fitness = f,
                                       sec = round(as.numeric(Sys.time() - t0, units = "secs"), 1))
  cat(sprintf("  %s %s fitness=%.8f %.1f秒\n", names(pts)[k], m, f, tail(out, 1)[[1]]$sec))
}
cat(sprintf("[%s] 中心地 %d\n", .args[1], nz_work))
print(format(do.call(rbind, out), digits = 10))
