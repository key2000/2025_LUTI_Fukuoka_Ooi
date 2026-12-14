# メインを fitness の試し打ちの手前まで流した環境を読み込む（初回は作って一時フォルダにキャッシュ。パッケージも付け直す）
load_luti_env <- function(setup, cache_dir = Sys.getenv("LUTI_ENV_CACHE", tempdir())) {
  f <- file.path(cache_dir, paste0("env_", setup, ".RData"))
  if (file.exists(f)) {
    load(f, envir = globalenv())
    for (p in rev(get(".luti_pkgs", globalenv()))) suppressPackageStartupMessages(library(p, character.only = TRUE))
    return(invisible(f))
  }
  options(device = function(...) grDevices::png(tempfile(fileext = ".png"), type = "quartz"))
  options(luti_model_setup = setup, luti_calib_trial = "none")
  src <- "scripts/Fukuoka_LUTI_model_260617.R"
  ex  <- parse(src, keep.source = TRUE)
  end <- grep("^x0_test <- c\\(", readLines(src))[1]
  for (i in seq_along(ex)) {
    if (attr(ex, "srcref")[[i]][1] == end) break
    eval(ex[[i]], envir = globalenv())
  }
  assign(".luti_pkgs", .packages(), envir = globalenv())
  save(list = ls(globalenv(), all.names = TRUE), file = f, envir = globalenv())
  invisible(f)
}
