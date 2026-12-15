# 共通の k と gamma_0 が区別できないか：k を変え gamma_0 = 0.2*(k/0.1)^gamma_1 にしても罰を除いた fitness が同じか
# 実行（リポジトリルート）：Rscript project_log/employment-centers/04_amenity-term/check_k_gamma0.R base2021_orig17_time
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1])
use_analytic_jac <- TRUE; warm_start_lu <- TRUE
g1 <- 0.6
for (k in c(0.1, 0.2, 0.05)) {
  g0 <- 0.2 * (k / 0.1)^g1
  f <- calibration_fitness_housing_survey(c(0.3, g0, g1, 0.1, 2.0, rep(k, nz_res)))
  pen <- 0.05 * ((g0 - 0.2) / 0.2)^2 + 0.05 * ((k - 0.1) / 0.1)^2
  cat(sprintf("k=%.3f gamma_0=%.5f fitness=%.10f fitness+penalty=%.10f\n", k, g0, f, f + pen))
}
