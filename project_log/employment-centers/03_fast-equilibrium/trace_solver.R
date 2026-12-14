# fitness 内の nleqslv の各回（LUTIループの各反復）の終了コード・反復数・時間を記録する
# 実行（リポジトリルート）：Rscript project_log/employment-centers/03_fast-equilibrium/trace_solver.R <model_setup> <点の名前> <mode: old|A|AB> [method|default] [maxit]
# method を省くとメインの設定（解析ヤコビ行列なら Newton、従来なら Broyden）
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1])
.mode <- .args[3]
use_analytic_jac <- .mode %in% c("A", "AB"); warm_start_lu <- .mode == "AB"
.method <- if (length(.args) > 3 && .args[4] != "default") .args[4] else NA
.maxit  <- if (length(.args) > 4) as.integer(.args[5]) else NA
nleqslv <- function(...) {
  a <- list(...)
  if (!is.na(.maxit)) a$control$maxit <- .maxit
  if (!is.na(.method)) a$method <- .method
  t <- Sys.time(); r <- do.call(nleqslv::nleqslv, a)
  cat(sprintf("  解 %s: termcd=%d 反復=%d 関数評価=%d ヤコビ=%d 最大|F|/L_hat=%.1e %.1f秒\n", if (is.na(.method)) "既定" else .method, r$termcd, r$iter, r$nfcnt, r$njcnt,
              max(abs(r$fvec) / L_j_hat$L_j_hat), as.numeric(Sys.time() - t, units = "secs"))); r
}
pt <- param_points()[[.args[2]]]
f <- calibration_fitness_housing_survey(c(pt$p, pt$k))
cat(sprintf("[%s %s %s %s maxit=%s] fitness=%.8f\n", .args[1], .args[2], .mode, .method, .maxit, f))
