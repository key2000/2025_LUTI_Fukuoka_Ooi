# 確認スクリプト共通：環境の読込（メインの rm(list=ls()) のあとに関数を読み込む）
source("project_log/employment-centers/03_fast-equilibrium/load_env.R")
setup_check <- function(setup, ...) {
  load_luti_env(setup, ...)
  source("project_log/employment-centers/03_fast-equilibrium/equilibrium_funs.R")
  source("project_log/employment-centers/03_fast-equilibrium/helpers.R")
  library(nleqslv)
}
