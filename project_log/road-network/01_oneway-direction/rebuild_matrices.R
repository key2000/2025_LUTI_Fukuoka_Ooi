# 修正後の道路網（link10）で、道路・自転車の所要時間行列を作り直す（鉄道は別の網なので変わらない）
# 1) data/dists0.xdr・data/dists0.bike.xdr（884メッシュ×18拠点、行と列は修正前と同じ）と centers_orig17 の同じ行列
# 2) centers_E*（build_matrices.R）、inputs（build_base2021_inputs.R）、centers_K1/all（build_center_schemes.R）
# 修正前は data/before_oneway_fix_20261210/ に退避。実行（リポジトリルート）：
#   Rscript project_log/road-network/01_oneway-direction/rebuild_matrices.R
suppressMessages({library(sf); library(dplyr); library(cppRouting)})
load("data/osm/link10.xdr"); load("data/osm/node10.xdr")
load("data/before_oneway_fix_20261210/dists0.xdr"); z <- rownames(dists0); ce <- colnames(dists0)
nodes <- data.frame(node10$ID, st_coordinates(node10)); names(nodes) <- c("Node", "X", "Y")
mk <- function(sp) makegraph(df = (link10 %>% mutate(FFtime = linklen / sp * 60 / 1e3))[, c("ID1", "ID2", "FFtime")] %>%
                               st_drop_geometry(), directed = TRUE, coords = nodes)
g_road <- makegraph(df = (link10 %>% mutate(FFtime = linklen / maxspeed * 60 / 1e3))[, c("ID1", "ID2", "FFtime")] %>%
                      st_drop_geometry(), directed = TRUE, coords = nodes)
dists0 <- get_distance_matrix(g_road, from = z, to = ce, algorithm = "mch")[z, ce]
dists0.bike <- get_distance_matrix(mk(15), from = z, to = ce, algorithm = "mch")[z, ce]
for (d in c("data", "data/processed/centers_orig17")) {
  save(dists0, file = file.path(d, "dists0.xdr")); save(dists0.bike, file = file.path(d, "dists0.bike.xdr")) }
cat(sprintf("基本の行列：道路NA %d、自転車NA %d、2拠点以上に届くゾーン %d、どこからも届かない拠点 %d\n",
            sum(is.na(dists0)), sum(is.na(dists0.bike)), sum(rowSums(!is.na(dists0)) > 1), sum(colSums(!is.na(dists0)) <= 1)))
for (s in c("project_log/base-year-revision/08_matrices-32/build_matrices.R", "scripts/build_base2021_inputs.R",
            "scripts/build_center_schemes.R")) {
  cat("\n==", s, "\n"); st <- system2("Rscript", s); if (st != 0) stop(s, " が失敗") }
