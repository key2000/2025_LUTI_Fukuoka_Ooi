# 土地利用の均衡 F(u)=L(u)-L_hat=0（u=log v）の関数とヤコビ行列（解析式）
# 式はメインの caluculate_model_state / calibration_fitness_housing_survey 内の calc_state_local と同じ
# 導出は notes.md
make_equilibrium_funs <- function(alpha_a, gamma_0, gamma_1, theta_H, theta_L, k_i,
                                  disp_inc, G0_i, phi, phi_pub, rr_a, L_hat) {
  nz_res  <- nrow(disp_inc)
  nz_work <- ncol(disp_inc)
  alpha_0 <- ((1 - alpha_a) ^ (1 - alpha_a)) * (alpha_a ^ alpha_a)
  pg      <- gamma_1 / (1 - gamma_1)

  state <- function(u) {
    v_mat <- matrix(exp(u), nrow = nz_res, ncol = nz_work, byrow = TRUE)
    r <- (alpha_0 * disp_inc / v_mat) ^ (1 / alpha_a)
    r[is.nan(r)] <- 0
    e <- exp(theta_H * r)
    e[r == 0] <- 0
    P <- e / pmax(rowSums(e, na.rm = TRUE), 1e-9)
    rbar <- rowSums(r * P, na.rm = TRUE)
    rg <- phi * (1 - gamma_1) * (rbar * gamma_0) ^ (1 / (1 - gamma_1)) * (gamma_1 / k_i) ^ pg
    s  <- exp(theta_L * (rg - rr_a)) / (1 + exp(theta_L * (rg - rr_a)))
    G  <- G0_i * s * phi_pub * phi
    A  <- gamma_0 * ((rbar * gamma_0 * gamma_1) / k_i) ^ pg * G
    A[is.nan(A)] <- 0
    a <- alpha_a * disp_inc / pmax(r, 1e-9)
    l <- (A * P) / pmax(a, 1e-9)
    l[is.nan(l)] <- 0
    l[a == 0] <- 0
    list(r = r, P = P, rbar = rbar, rg = rg, s = s, A = A, l = l, L = colSums(l, na.rm = TRUE))
  }

  fn <- function(u) state(u)$L - L_hat

  jac <- function(u) {
    st <- state(u)
    r <- st$r; P <- st$P; l <- st$l; rbar <- st$rbar
    cc <- (pg + theta_L * (1 - st$s) * st$rg / (1 - gamma_1)) / rbar  # d ln A_i / d rbar_i
    cc[!is.finite(cc) | st$A == 0] <- 0
    g <- -(1 / alpha_a) * P * r * (1 + theta_H * (r - rbar))          # d rbar_i / d u_m
    M <- cc * g + (theta_H / alpha_a) * P * r
    J <- crossprod(l, M)
    diag(J) <- diag(J) - colSums(l * (1 + theta_H * r)) / alpha_a
    J
  }

  list(state = state, fn = fn, jac = jac)
}

# 中心差分による数値ヤコビ行列（確認用）。cols で列を絞れる
numeric_jac <- function(fn, u, h = 1e-5, cols = seq_along(u)) {
  matrix(sapply(cols, function(m) {
    up <- u; dn <- u
    up[m] <- up[m] + h; dn[m] <- dn[m] - h
    (fn(up) - fn(dn)) / (2 * h)
  }), ncol = length(cols))
}
