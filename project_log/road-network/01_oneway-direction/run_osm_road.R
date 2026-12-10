# Fukuoka_OSM_03_copied.R の道路網部分（Fukuoka.osm2 の読込 〜 link10/node10 の保存）だけを実行する
# メッシュ境界を作る節（# Fukuoka mesh data）は使わないので飛ばす。実行（リポジトリルート）：
#   Rscript project_log/road-network/01_oneway-direction/run_osm_road.R
src <- readLines("scripts/Fukuoka_OSM_03_copied.R", encoding = "UTF-8")
s  <- grep('load("data/osm/Fukuoka.osm2.xdr")', src, fixed = TRUE)[1]
m1 <- grep("# Fukuoka mesh data", src, fixed = TRUE)[1] - 1
m2 <- grep("# connect centroid of mesh", src, fixed = TRUE)[1]
e  <- grep("st_write(node10", src, fixed = TRUE)[1]
code <- c("suppressMessages({library(sf);library(dplyr);library(lwgeom);library(purrr);library(zoo);library(units)})",
          src[s:m1], src[m2:e])
code <- code[!grepl("^\\s*plot\\(", code)]  # 途中の rm(list=ls()) があるので plot 行は除いて実行
code <- code[!grepl("library(tidygraph)", code, fixed = TRUE)]  # 読み込むだけで使っていない（未インストール）
eval(parse(text = code, encoding = "UTF-8"), envir = globalenv())
