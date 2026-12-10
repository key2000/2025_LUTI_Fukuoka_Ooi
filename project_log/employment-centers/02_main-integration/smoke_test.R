# 4設定（K=1・18・47・842）がメインスクリプトで動くかを確かめ、LUTIループ（較正の fitness 1回分）の時間を測る
# メインを fitness の試し打ち10回（set.seed の行）の手前まで流し、基準の点 x0（k_i 一律0.1）で fitness を1回呼ぶ
# 実行（リポジトリルート）：Rscript project_log/employment-centers/02_main-integration/smoke_test.R <model_setup> [prof]
# prof を付けると fitness 1回を Rprof で計測し、関数別の時間を表示する
.ctl <- new.env()
.ctl$setup <- commandArgs(trailingOnly = TRUE)[1]
options(device = function(...) grDevices::png(tempfile(fileext = ".png"), width = 800, height = 600, type = "quartz"))
options(luti_model_setup = .ctl$setup, luti_calib_trial = "none")
.ctl$src <- "scripts/Fukuoka_LUTI_model_260617.R"
.ctl$ex  <- parse(.ctl$src, keep.source = TRUE)
.ctl$end <- grep("^set\\.seed\\(getOption\\(\"luti_seed\"", readLines(.ctl$src))[1]
.ctl$t0 <- Sys.time()
for (.i_ctl in seq_along(.ctl$ex)) {
  if (attr(.ctl$ex, "srcref")[[.i_ctl]][1] == .ctl$end) break
  eval(.ctl$ex[[.i_ctl]], envir = globalenv())
}
.ctl$t1 <- Sys.time()
cat(sprintf("\n[%s] 準備 %.1f秒、居住ゾーン %d、中心地 %d\n", .ctl$setup, as.numeric(.ctl$t1 - .ctl$t0, units = "secs"), nz_res, nz_work))
.ctl$x0 <- c(0.3, 0.2, 0.6, 0.1, 2.0, rep(0.1, nz_res))
.ctl$prof <- isTRUE(commandArgs(trailingOnly = TRUE)[2] == "prof")
if (.ctl$prof) {
  nleqslv <- function(...) { t <- Sys.time(); r <- nleqslv::nleqslv(...)
    cat(sprintf("  nleqslv: 関数評価 %d回、ヤコビ行列 %d回、%.1f秒\n", r$nfcnt, r$njcnt, as.numeric(Sys.time() - t, units = "secs"))); r }
  assign_traffic <- function(...) { t <- Sys.time(); r <- cppRouting::assign_traffic(...)
    cat(sprintf("  assign_traffic: %.1f秒\n", as.numeric(Sys.time() - t, units = "secs"))); r }
}
if (.ctl$prof) Rprof(.ctl$pf <- tempfile(), interval = 0.05)
.ctl$fit <- calibration_fitness_housing_survey(.ctl$x0)
if (.ctl$prof) { Rprof(NULL); print(head(summaryRprof(.ctl$pf)$by.total, 25)) }
cat(sprintf("[%s] fitness(x0) = %.4f、1回 %.1f秒\n", .ctl$setup, .ctl$fit, as.numeric(Sys.time() - .ctl$t1, units = "secs")))
