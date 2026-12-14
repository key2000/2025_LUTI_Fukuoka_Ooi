# 均衡解が1つか確かめる（前回の解から解き始める案Bの前提）
# (1) いろいろな初期値から解いて、収束したものが同じ解か（解析ヤコビ行列を使用）
#     wide：v を 50〜2000 で一様、vstart±σ：v_start のまわり、equil±σ：解のまわり（log v に正規乱数）
# (2) 解と初期値で -J の性質：P行列（全ての主小行列式が正。中心地20以下のみ）、
#     対称部分 -(DJ+(DJ)')/2 の最小固有値（D は正の対角行列。I・1/L_hat・1/|J_jj|。どれかが領域全体で正なら解は1つ）
# 実行（リポジトリルート）：Rscript project_log/employment-centers/03_fast-equilibrium/check_uniqueness.R <model_setup> [各初期値の数]
.args <- commandArgs(trailingOnly = TRUE)
source("project_log/employment-centers/03_fast-equilibrium/common.R")
setup_check(.args[1])
n_start <- if (length(.args) > 1) as.integer(.args[2]) else 20
disp_inc <- disp_inc_from(dists0.road)
ctrl <- list(ftol = 1e-6, xtol = 1e-6, maxit = 200)

min_principal_minor <- function(M) {
  n <- nrow(M); if (n > 20) return(NA)
  m <- Inf
  for (b in 1:(2 ^ n - 1)) { idx <- which(bitwAnd(b, 2 ^ (0:(n - 1))) > 0); m <- min(m, det(M[idx, idx, drop = FALSE])) }
  m
}
props <- function(J) {
  M <- -J
  me <- function(d) { S <- -(d * J + t(d * J)) / 2; if (any(!is.finite(S))) return(NA); ev <- eigen(S, symmetric = TRUE, only.values = TRUE)$values; min(ev) / max(abs(ev)) }
  c(diag_neg = all(diag(J) < 0), offdiag_neg_share = mean(J[row(J) != col(J)] < 0),
    eig_I = me(1), eig_Lhat = me(1 / L_j_hat$L_j_hat), eig_Jdiag = me(1 / abs(diag(J))),
    min_pminor = min_principal_minor(M))
}

set.seed(3)
res <- list(); pr <- list()
for (nm in names(pts <- param_points())) {
  ef <- funs_at(pts[[nm]], disp_inc)
  solve1 <- function(u0) tryCatch(nleqslv(u0, ef$fn, ef$jac, global = "dbldog", control = ctrl),
                                  error = function(e) list(termcd = -1, x = rep(NA, nz_work), fvec = NA))
  ref <- solve1(v_start)
  if (!ref$termcd %in% c(1, 2)) { cat(nm, ": v_start から収束せず termcd=", ref$termcd, "\n"); next }
  types <- list(
    wide = function() runif(nz_work, log(50), log(2000)),
    "vstart±0.2" = function() v_start + rnorm(nz_work, 0, 0.2),
    "vstart±0.5" = function() v_start + rnorm(nz_work, 0, 0.5),
    "equil±0.2"  = function() ref$x + rnorm(nz_work, 0, 0.2),
    "equil±0.5"  = function() ref$x + rnorm(nz_work, 0, 0.5),
    "equil±1.0"  = function() ref$x + rnorm(nz_work, 0, 1.0))
  for (tn in names(types)) {
    sols <- lapply(seq_len(n_start), function(s) solve1(types[[tn]]()))
    tc <- sapply(sols, `[[`, "termcd"); ok <- tc %in% c(1, 2)
    res[[length(res) + 1]] <- data.frame(point = nm, start = tn, n = n_start, converged = sum(ok), error = sum(tc == -1),
      other = paste(names(table(tc[!ok & tc != -1])), table(tc[!ok & tc != -1]), sep = ":", collapse = " "),
      max_du_from_ref = if (any(ok)) max(sapply(sols[ok], function(s) max(abs(s$x - ref$x)))) else NA)
  }
  probe <- c(list(equil = ref$x, start = v_start),
             setNames(lapply(1:3, function(s) ref$x + rnorm(nz_work, 0, 0.2)), paste0("near0.2_", 1:3)),
             setNames(lapply(1:3, function(s) ref$x + rnorm(nz_work, 0, 0.5)), paste0("near0.5_", 1:3)))
  for (pn in names(probe)) {
    J <- ef$jac(probe[[pn]])
    if (all(is.finite(J))) pr[[length(pr) + 1]] <- data.frame(point = nm, at = pn, t(props(J)))
  }
}
cat(sprintf("[%s] 中心地 %d\n", .args[1], nz_work))
cat("(1) 初期値を変えて解いた結果（max_du_from_ref：v_start から解いた解との log v の最大の差）\n")
print(format(do.call(rbind, res), digits = 3))
cat("(2) -J の性質（eig_*>0 ならその尺度で単調、min_pminor>0 なら P行列）\n")
print(format(do.call(rbind, pr), digits = 3))
