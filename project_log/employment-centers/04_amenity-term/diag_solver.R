# A_i≠1 で fitness の各 nleqslv 呼び出しの termcd・反復回数・max|F| を記録（従来／A／AB）
# 実行（リポジトリルート）：Rscript project_log/employment-centers/04_amenity-term/diag_solver.R <model_setup> <点> [A_i の sd]
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1])
.sd <- if (length(.args) > 2) as.numeric(.args[3]) else 0.3
set.seed(11); amenity_i <- exp(rnorm(nz_res, 0, .sd))
pt <- param_points()[[.args[2]]]
.log <- list()
nleqslv <- function(...) {
  r <- nleqslv::nleqslv(...)
  .log[[length(.log) + 1]] <<- c(termcd = r$termcd, iter = r$iter, maxF = max(abs(r$fvec)))
  r
}
for (m in list(old = c(FALSE, FALSE), A = c(TRUE, FALSE), AB = c(TRUE, TRUE))) {
  use_analytic_jac <- m[1]; warm_start_lu <- m[2]; .log <- list()
  f <- calibration_fitness_housing_survey(c(pt$p, pt$k))
  cat(sprintf("== %s %s sd=%.2f jac=%s warm=%s fitness=%.10f\n", .args[1], .args[2], .sd, m[1], m[2], f))
  print(do.call(rbind, .log), digits = 3)
}
