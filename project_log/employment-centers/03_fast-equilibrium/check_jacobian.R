# 解析ヤコビ行列を中心差分の数値ヤコビ行列と比べる
# 実行（リポジトリルート）：Rscript project_log/employment-centers/03_fast-equilibrium/check_jacobian.R <model_setup> [列数の上限]
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1])
max_cols <- if (length(.args) > 1) as.integer(.args[2]) else Inf
disp_inc <- disp_inc_from(dists0.road)

# 0. 式の関数がメインの計算と同じ L を返すか
st_main <- caluculate_model_state(exp(v_start))
f0 <- make_equilibrium_funs(alpha_a, gamma_0, gamma_1, theta_H, theta_L, k_i,
                            disposable_income_ij, G0_i, phi, phi_pub, rr_a, L_j_hat$L_j_hat)
cat(sprintf("[%s] メインの L との差（相対）：%.2e\n", .args[1],
            max(abs(f0$state(v_start)$L - st_main$L_j_tilde)) / max(abs(st_main$L_j_tilde))))

set.seed(2)
cols <- if (nz_work <= max_cols) seq_len(nz_work) else sort(sample(nz_work, max_cols))
res <- list()
for (nm in names(pts <- param_points())) {
  ef <- funs_at(pts[[nm]], disp_inc)
  sol <- nleqslv(v_start, ef$fn, global = "dbldog", control = list(ftol = 1e-6, xtol = 1e-6, maxit = 200))
  us <- list(start = v_start, equil = sol$x, perturbed = v_start + rnorm(nz_work, 0, 0.3))
  for (un in names(us)) {
    u  <- us[[un]]
    Ja <- ef$jac(u)[, cols, drop = FALSE]
    Jn <- numeric_jac(ef$fn, u, cols = cols)
    colerr <- sqrt(colSums((Ja - Jn) ^ 2)) / pmax(sqrt(colSums(Jn ^ 2)), 1e-12)
    res[[length(res) + 1]] <- data.frame(
      point = nm, u = un, conv = sol$termcd,
      max_rel = max(abs(Ja - Jn)) / max(abs(Jn)),
      col_rel_max = max(colerr), col_rel_med = median(colerr),
      diag_sign_ok = all(diag(Ja[cols, , drop = FALSE]) < 0))
  }
}
out <- do.call(rbind, res)
cat(sprintf("[%s] 中心地 %d、比べた列 %d\n", .args[1], nz_work, length(cols)))
print(format(out, digits = 3))
