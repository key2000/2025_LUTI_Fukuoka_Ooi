# S3（全メッシュ）の1評価の所要時間の測定（orig17_2014 の入力で、中心地だけ全メッシュに差し替えた近似）
options(device = function(...) grDevices::png(tempfile(fileext = ".png")))
.c <- new.env(); .c$src <- "scripts/Fukuoka_LUTI_model_260617.R"
.c$ex <- parse(.c$src, keep.source = TRUE)
.c$end <- grep("^x0_test <- ", readLines(.c$src))[1]
.c$errs <- character()
for (.i in seq_along(.c$ex)) {
  ln <- attr(.c$ex, "srcref")[[.i]][1]
  if (ln >= .c$end) break
  r <- try(eval(.c$ex[[.i]], envir = globalenv()), silent = TRUE)
  if (inherits(r, "try-error")) .c$errs <- c(.c$errs, paste0("L.", ln, ": ", substr(as.character(r), 1, 150)))
}
cat("=== 読込中のエラー ===\n"); print(.c$errs)
cat("nz_res", nz_res, " nz_work", nz_work, "\n")
tm <- function(lab) { t0 <- Sys.time(); v <- calibration_fitness_housing_survey(x0_test); cat(lab, " fitness", v, " 秒", round(as.numeric(difftime(Sys.time(), t0, units="secs")),1), "\n"); flush.console() }
x0_test <- c(0.3, 0.2, 0.6, 0.1, 2.0, rep(0.1, nz_res))
tm("K=17 (現行)")

# ---- 中心地を差し替えて測る ----
swap_centers <- function(cn, label) {
  cn <- unique(cn)
  Kc <- length(cn)
  dr <- get_distance_matrix(sgr, from = zones, to = cn, algorithm = "mch")
  lk <- link10 %>% sf::st_drop_geometry() %>% dplyr::mutate(F15 = linklen/15*60/1e3)
  gb <- makegraph(lk[, c("ID1","ID2","F15")], directed = TRUE)
  db <- get_distance_matrix(gb, from = zones, to = cn, algorithm = "mch")
  dr[is.na(dr)] <- mean(dr, na.rm = TRUE); db[is.na(db)] <- mean(db, na.rm = TRUE)
  # 鉄道は近似（道路の1.0倍＋乗換10分。時間測定用）
  dl <- dr + 10
  assign("dists0.road", dr, envir = globalenv()); assign("dists0", dr, envir = globalenv())
  assign("dists0.bike", db, envir = globalenv()); assign("dists0.rail", dl, envir = globalenv())
  assign("V.bike", para[1]*db, envir = globalenv()); assign("V.rail", para[1]*dl + para[3], envir = globalenv())
  assign("centers", cn, envir = globalenv())
  assign("nz_work", Kc, envir = globalenv())
  assign("parkPrice", parkPrice[, rep(1, Kc), drop = FALSE] * 0 + mean(parkPrice), envir = globalenv())
  assign("omega_j_matrix", matrix(mean(omega_j$omega_j), nz_res, Kc), envir = globalenv())
  ee <- emp$T000841002[match(sub("^mc_", "", cn), emp$KEY_CODE)]; ee[is.na(ee)] <- 1
  Lh <- data.frame(L_j_hat = ee / sum(ee) * sum(L_j_hat$L_j_hat)); rownames(Lh) <- cn
  assign("L_j_hat", Lh, envir = globalenv())
  assign("v_start", rep(log(270), Kc), envir = globalenv())
  cat("--", label, "K =", Kc, "\n"); tm(label)
}
set.seed(1)
zn <- zones
swap_centers(zn[sample(length(zn), 38)], "K=38 (近似)")
swap_centers(zn[sample(length(zn), 200)], "K=200 (近似)")
swap_centers(zn, "K=全メッシュ (近似)")
