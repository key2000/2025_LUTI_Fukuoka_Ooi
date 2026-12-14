# 確認用の関数：可処分所得、パラメータ点
disp_inc_from <- function(dists_road) {
  V.car_l <- para[1] * dists_road + para[2] + para[4] * parkPrice / 2
  den <- exp(V.bike) + exp(V.car_l) + exp(V.rail)
  agcc <- (exp(V.bike) * V.bike + exp(V.car_l) * V.car_l + exp(V.rail) * V.rail) / den / para[1]
  pmax(-agcc * 1.600 + omega_j_matrix, 0)
}
# パラメータ点：基準点 x0 と、GA の探索範囲から乱数で3点（k_i も乱数）
param_points <- function(seed = 1) {
  set.seed(seed)
  lo <- c(0.1, 0.05, 0.3, 0.02, 0.5); hi <- c(0.5, 0.8, 0.9, 0.5, 5.0)
  pts <- list(x0 = list(p = c(0.3, 0.2, 0.6, 0.1, 2.0), k = rep(0.1, nz_res)))
  for (s in 1:3) pts[[paste0("rand", s)]] <- list(p = runif(5, lo, hi), k = runif(nz_res, 0.01, 0.4))
  pts
}
funs_at <- function(pt, disp_inc) {
  make_equilibrium_funs(pt$p[1], pt$p[2], pt$p[3], pt$p[4], pt$p[5], pt$k,
                        disp_inc, G0_i, phi, phi_pub, rr_a, L_j_hat$L_j_hat)
}
