# メインを fitness の試し打ちの手前まで流した環境を読み込む（初回は作って一時フォルダにキャッシュ。パッケージも付け直す）
# src・tag：メインの別の版（例：変更前のコピー）を読むとき（04_amenity-term）
load_luti_env <- function(setup, cache_dir = Sys.getenv("LUTI_ENV_CACHE", tempdir()),
                          src = "scripts/Fukuoka_LUTI_model_260617.R", tag = "") {
  f <- file.path(cache_dir, paste0("env_", setup, tag, ".RData"))
  if (file.exists(f)) {
    a <- get0(".args", globalenv())  # キャッシュ内の .args で上書きされないように
    load(f, envir = globalenv())
    assign(".args", a, envir = globalenv())
    for (p in rev(get(".luti_pkgs", globalenv()))) suppressPackageStartupMessages(library(p, character.only = TRUE))
    return(invisible(f))
  }
  options(device = function(...) grDevices::png(tempfile(fileext = ".png"), type = "quartz"))
  options(luti_model_setup = setup, luti_calib_trial = "none")
  ex  <- parse(src, keep.source = TRUE)
  end <- grep("^x0_test <- c\\(", readLines(src))[1]
  for (i in seq_along(ex)) {
    if (attr(ex, "srcref")[[i]][1] == end) break
    eval(ex[[i]], envir = globalenv())
  }
  assign(".luti_pkgs", .packages(), envir = globalenv())
  save(list = setdiff(ls(globalenv(), all.names = TRUE), ".args"), file = f, envir = globalenv())
  invisible(f)
}
