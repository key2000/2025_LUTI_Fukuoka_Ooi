# A_i≠1 での確認（メイン本体の関数を使う）
# (1) 解析ヤコビ行列 jac_vj と、gapf_vj の中心差分の一致（v_start と均衡解）
# (2) A_i を一律 c 倍すると、log v が log c だけずれて世帯数・家賃は同じ（A_i と v の水準は区別できない）
# (3) いろいろな初期値から解いて同じ解か
# (4) 較正の fitness：従来（数値微分＋Broyden＋毎回 v_start）と新（解析J＋Newton＋前回の解から）
# 実行（リポジトリルート）：Rscript project_log/employment-centers/04_amenity-term/check_amenity.R <model_setup> [比べる列の数] [各初期値の数] [fitnessの点の数] [log A_i の sd]
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1])
.ncol   <- if (length(.args) > 1) as.integer(.args[2]) else nz_work
.nstart <- if (length(.args) > 2) as.integer(.args[3]) else 10
.nfit   <- if (length(.args) > 3) as.integer(.args[4]) else 4
.sd     <- if (length(.args) > 4) as.numeric(.args[5]) else 0.3
set.seed(11)
amen_rand <- exp(rnorm(nz_res, 0, .sd))
disposable_income_ij <- disp_inc_from(dists0.road)
ctrl <- list(ftol = 1e-6, xtol = 1e-6, maxit = 200)  # 03 と同じ
set_params <- function(pt) {
  alpha_a <<- pt$p[1]; alpha_z <<- 1 - alpha_a; alpha_0 <<- alpha_z ^ alpha_z * alpha_a ^ alpha_a
  gamma_0 <<- pt$p[2]; gamma_1 <<- pt$p[3]; theta_H <<- pt$p[4]; theta_L <<- pt$p[5]; k_i <<- pt$k
}
solve_eq <- function(u0) tryCatch(nleqslv(u0, gapf_vj, jac_vj, method = "Newton", global = "dbldog", control = ctrl),
                                  error = function(e) list(termcd = -1, x = rep(NA, nz_work)))
pts <- param_points()
rows <- list()
for (nm in names(pts)) {
  set_params(pts[[nm]]); amenity_i <- amen_rand
  cols <- if (.ncol >= nz_work) seq_len(nz_work) else sort(sample(nz_work, .ncol))
  ref <- solve_eq(v_start)
  rel <- function(u) {
    Ja <- jac_vj(u)[, cols, drop = FALSE]; Jn <- numeric_jac(gapf_vj, u, cols = cols)
    if (any(!is.finite(Ja))) return(NA)
    max(abs(Ja - Jn)) / max(abs(Jn))
  }
  r_start <- rel(v_start)
  r_eq <- if (ref$termcd %in% c(1, 2)) rel(ref$x) else NA
  # (2) 一律 1.2 倍
  shift <- NA; dL <- NA
  if (ref$termcd %in% c(1, 2)) {
    s1 <- caluculate_model_state(exp(ref$x))
    amenity_i <- amen_rand * 1.2
    sol2 <- solve_eq(ref$x)
    s2 <- caluculate_model_state(exp(sol2$x))
    shift <- max(abs(sol2$x - ref$x - log(1.2)))
    dL <- max(abs(s2$l_i_j - s1$l_i_j)) / max(s1$l_i_j)
    amenity_i <- amen_rand
  }
  # (3) 多点スタート
  ok <- 0; diff_max <- 0; fail <- 0; err <- 0
  if (ref$termcd %in% c(1, 2)) for (typ in c("wide", "v0", "eq")) for (k in seq_len(.nstart)) {
    u0 <- switch(typ, wide = runif(nz_work, log(50), log(2000)), v0 = v_start + rnorm(nz_work, 0, 0.5),
                 eq = ref$x + rnorm(nz_work, 0, 1.0))
    s <- solve_eq(u0)
    if (s$termcd %in% c(1, 2)) { ok <- ok + 1; diff_max <- max(diff_max, max(abs(s$x - ref$x))) } else if (s$termcd == -1) err <- err + 1 else fail <- fail + 1
  }
  rows[[nm]] <- data.frame(point = nm, termcd = ref$termcd, jac_rel_vstart = r_start, jac_rel_equil = r_eq,
                           uniform1.2_shift_err = shift, uniform1.2_rel_dl = dL,
                           multistart_ok = ok, multistart_err = err, multistart_fail = fail, multistart_maxdiff = diff_max)
  print(rows[[nm]])
}
cat(sprintf("[%s] 中心地 %d、A_i=exp(N(0,%.2f)) 範囲 %.3f〜%.3f、比べた列 %d\n", .args[1], nz_work, .sd,
            min(amen_rand), max(amen_rand), min(.ncol, nz_work)))
print(do.call(rbind, rows), digits = 3)
# (4)
amenity_i <- amen_rand
for (nm in names(pts)[seq_len(.nfit)]) for (m in list(c(FALSE, FALSE), c(TRUE, TRUE))) {
  use_analytic_jac <- m[1]; warm_start_lu <- m[2]
  t0 <- Sys.time(); f <- calibration_fitness_housing_survey(c(pts[[nm]]$p, pts[[nm]]$k))
  cat(sprintf("  fitness %s %s = %.10f %.1f秒\n", nm, if (m[1]) "新" else "従来", f, as.numeric(Sys.time() - t0, units = "secs")))
}
