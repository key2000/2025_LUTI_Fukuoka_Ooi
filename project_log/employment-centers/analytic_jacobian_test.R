# 均衡条件（式19）の解析的ヤコビ行列の検証と所要時間の測定（2026-12-23）
# 未知数 u_j = log v_j、gap_m(u) = sum_i l_im(u) - L_hat_m。数値微分のかわりに jac= で nleqslv に渡す。
# 導出（r_ij=(alpha0*y_ij/v_j)^(1/aa), P=softmax(thH*r), rbar=sum_j P r, l_im=T_i*P_im*r_im/(aa*y_im)）：
#   dr_im/du_j = -delta_mj r_im/aa,  d_ij = -thH*r_ij/aa
#   R_ij = d rbar_i/du_j = -(P_ij r_ij/aa)*(1+thH*(r_ij-rbar_i))
#   q_i = dlogT_i/drbar_i = (pg + (1-sig_i)*thL*rg_i/(1-g1))/rbar_i,  pg=g1/(1-g1)
#   J = crossprod(W, (T*q)*R) + diag(colSums(T*W*(-1/aa+d))) - crossprod(l, P*d),  W=P*r/(aa*y)
options(device = function(...) grDevices::png(tempfile(fileext = ".png")))
.c <- new.env(); .c$src <- "scripts/Fukuoka_LUTI_model_260617.R"
.c$ex <- parse(.c$src, keep.source = TRUE)
.c$end <- grep("^# GA較正（住宅・土地統計調査ベース", readLines(.c$src))[1]
for (.i in seq_along(.c$ex)) {
  if (attr(.c$ex, "srcref")[[.i]][1] >= .c$end) break
  try(eval(.c$ex[[.i]], envir = globalenv()), silent = TRUE)
}
cat("nz_res", nz_res, " nz_work", nz_work, "\n")

state_full <- function(u, disp, p) {
  n <- nrow(disp); K <- ncol(disp)
  aa <- p$aa; alpha_0 <- ((1 - aa)^(1 - aa)) * (aa^aa)
  vmat <- matrix(exp(u), n, K, byrow = TRUE)
  r <- (alpha_0 * disp / vmat)^(1 / aa); r[is.nan(r)] <- 0
  e <- exp(p$thH * r); e[r == 0] <- 0
  P <- e / pmax(rowSums(e), 1e-9)
  rbar <- rowSums(r * P)
  pg <- p$g1 / (1 - p$g1)
  rg <- phi * (1 - p$g1) * (rbar * p$g0)^(1 / (1 - p$g1)) * (p$g1 / p$k)^pg
  sg <- exp(p$thL * (rg - rr_a)) / (1 + exp(p$thL * (rg - rr_a)))
  G <- G0_i * sg * phi_pub * phi
  Tt <- p$g0 * ((rbar * p$g0 * p$g1) / p$k)^pg * G; Tt[is.nan(Tt)] <- 0
  a <- aa * disp / pmax(r, 1e-9)
  l <- (Tt * P) / pmax(a, 1e-9); l[is.nan(l)] <- 0; l[a == 0] <- 0
  list(l = l, r = r, P = P, rbar = rbar, rg = rg, sg = sg, Tt = Tt)
}
gap_fn <- function(u, disp, p, Lhat) colSums(state_full(u, disp, p)$l) - Lhat
jac_fn <- function(u, disp, p, Lhat) {
  s <- state_full(u, disp, p); aa <- p$aa; pg <- p$g1 / (1 - p$g1)
  cc <- ifelse(disp > 0, 1 / (aa * disp), 0)
  W <- cc * s$P * s$r
  d <- -p$thH * s$r / aa
  R <- -(s$P * s$r / aa) * (1 + p$thH * (s$r - s$rbar))
  q <- (pg + (1 - s$sg) * p$thL * s$rg / (1 - p$g1)) / s$rbar; q[!is.finite(q)] <- 0
  crossprod(W, (s$Tt * q) * R) + diag(colSums(s$Tt * W * (-1 / aa + d)), ncol(disp)) - crossprod(s$l, s$P * d)
}
mk_disp <- function() {
  V.car <- para[1] * dists0.road + para[2] + para[4] * parkPrice / 2
  den <- exp(V.bike) + exp(V.car) + exp(V.rail)
  agcc <- ((exp(V.bike) * V.bike + exp(V.car) * V.car + exp(V.rail) * V.rail) / den) / para[1]
  pmax(-agcc * 1.600 + omega_j_matrix, 0)
}
p0 <- list(aa = 0.3, g0 = 0.2, g1 = 0.6, thH = 0.1, thL = 2.0, k = rep(0.1, nz_res))
run <- function(label, nsolve_numeric = TRUE) {
  disp <- mk_disp(); K <- ncol(disp); Lhat <- L_j_hat$L_j_hat; u0 <- v_start
  cat("\n==", label, " K =", K, "\n")
  # ヤコビ行列の検証（先頭の最大8列を中心差分と比較）
  set.seed(2); u <- u0 + rnorm(K, 0, 0.05); Ja <- jac_fn(u, disp, p0, Lhat)
  cols <- head(seq_len(K), 8); h <- 1e-5
  Jn <- sapply(cols, function(j) { up <- u; um <- u; up[j] <- up[j] + h; um[j] <- um[j] - h
    (gap_fn(up, disp, p0, Lhat) - gap_fn(um, disp, p0, Lhat)) / (2 * h) })
  cat("ヤコビ行列 最大相対誤差（解析 vs 中心差分）:", signif(max(abs(Ja[, cols] - Jn)) / max(abs(Jn)), 3), "\n")
  t0 <- Sys.time(); invisible(jac_fn(u, disp, p0, Lhat)); cat("ヤコビ行列1回:", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2), "秒\n")
  ctl <- list(ftol = 1e-6, xtol = 1e-6, maxit = 100)
  t0 <- Sys.time()
  ra <- nleqslv(u0, function(x) gap_fn(x, disp, p0, Lhat), jac = function(x) jac_fn(x, disp, p0, Lhat), global = "dbldog", control = ctl)
  ta <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  cat("解析ヤコビ: termcd", ra$termcd, " iter", ra$iter, " fn評価", ra$nfcnt, " jac評価", ra$njcnt, " ", round(ta, 1), "秒 |gap|max", signif(max(abs(ra$fvec)), 3), "\n")
  if (nsolve_numeric) {
    t0 <- Sys.time()
    rn <- nleqslv(u0, function(x) gap_fn(x, disp, p0, Lhat), global = "dbldog", control = ctl)
    tn <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    cat("数値ヤコビ: termcd", rn$termcd, " iter", rn$iter, " ", round(tn, 1), "秒  解の最大差", signif(max(abs(ra$x - rn$x)), 3), "\n")
  }
  invisible(ra)
}
run("K=17（現行、実入力）")

zn <- zones; Kc_list <- list(200, 847)
swap_centers <- function(cn) {
  Kc <- length(cn)
  dr <- get_distance_matrix(sgr, from = zones, to = cn, algorithm = "mch")
  lk <- link10 %>% sf::st_drop_geometry() %>% dplyr::mutate(F15 = linklen / 15 * 60 / 1e3)
  db <- get_distance_matrix(makegraph(lk[, c("ID1", "ID2", "F15")], directed = TRUE), from = zones, to = cn, algorithm = "mch")
  dr[is.na(dr)] <- mean(dr, na.rm = TRUE); db[is.na(db)] <- mean(db, na.rm = TRUE); dl <- dr + 10
  assign("dists0.road", dr, globalenv()); assign("dists0.bike", db, globalenv()); assign("dists0.rail", dl, globalenv())
  assign("V.bike", para[1] * db, globalenv()); assign("V.rail", para[1] * dl + para[3], globalenv())
  assign("parkPrice", matrix(mean(parkPrice), nz_res, Kc), globalenv())
  assign("omega_j_matrix", matrix(mean(omega_j$omega_j), nz_res, Kc), globalenv())
  ee <- emp$T000841002[match(sub("^mc_", "", cn), emp$KEY_CODE)]; ee[is.na(ee)] <- 1
  assign("L_j_hat", data.frame(L_j_hat = ee / sum(ee) * sum(L_j_hat$L_j_hat), row.names = cn), globalenv())
  assign("v_start", rep(log(270), Kc), globalenv())
}
set.seed(1); swap_centers(zn[sample(length(zn), 200)]); p0$k <- rep(0.1, nz_res); run("K=200（近似入力）", nsolve_numeric = FALSE)
swap_centers(zn); run("K=全メッシュ（近似入力）", nsolve_numeric = FALSE)
