# 修正後の link10 を確かめる：一方通行の向き（元のOSMと一致するか）、連結、修正前との所要時間の差
# 修正前は data/osm/before_oneway_fix_20261210/ に退避してある。実行（リポジトリルート）：
#   Rscript project_log/road-network/01_oneway-direction/verify_fixed_network.R
suppressMessages({library(sf); library(dplyr); library(igraph); library(cppRouting)})
load("data/osm/Fukuoka.osm2.xdr"); load("data/work_zone.xdr")
bk <- "data/osm/before_oneway_fix_20261210"
nw <- new.env(); load("data/osm/link10.xdr", nw); load("data/osm/node10.xdr", nw)
od <- new.env(); load(file.path(bk, "link10.xdr"), od); load(file.path(bk, "node10.xdr"), od)
o <- Fukuoka.osm2 %>% filter(oneway == "yes")
chk_dir <- function(link10, node10) {
  ow <- link10 %>% filter(oneway == "yes", !grepl("^acl_", linkID)) %>% mutate(osm = sub("_.*$", "", linkID)) %>% filter(osm %in% o$osm_id)
  nxy <- st_coordinates(node10)[, 1:2]; rownames(nxy) <- node10$ID
  oo <- o[match(ow$osm, o$osm_id), ]
  pos <- function(i, p) st_line_project(st_geometry(oo[i, ]), st_sfc(st_point(p), crs = st_crs(oo)), normalized = TRUE)
  rev <- sapply(seq_len(nrow(ow)), function(i) pos(i, nxy[ow$ID1[i], ]) > pos(i, nxy[ow$ID2[i], ]))
  c(n = nrow(ow), rev = sum(rev), w2e = sum(nxy[ow$ID1, 1] < nxy[ow$ID2, 1]))
}
scc <- function(l) { s <- components(graph_from_data_frame(l[, c("ID1", "ID2")]), "strong")
  m <- s$membership; mc <- grep("^mc_", names(m), value = TRUE)
  c(main = max(s$csize), mc_out = sum(m[mc] != which.max(s$csize))) }
tt <- function(e, z) { l <- st_drop_geometry(e$link10)
  nodes <- data.frame(e$node10$ID, st_coordinates(e$node10)); names(nodes) <- c("Node", "X", "Y")
  g <- makegraph(df = (l %>% mutate(FFtime = linklen / maxspeed * 60 / 1e3))[, c("ID1", "ID2", "FFtime")], directed = TRUE, coords = nodes)
  ce <- paste0("mc_", work_zone); get_distance_matrix(g, z, ce, algorithm = "mch")[, ce] }
for (nm in c("修正前", "修正後")) { e <- if (nm == "修正前") od else nw
  d <- chk_dir(e$link10, e$node10); s <- scc(st_drop_geometry(e$link10))
  cat(sprintf("%s：リンク %d、一方通行 %d本のうち元データと逆 %d・西→東 %d（%.0f%%）、強連結の最大成分 %d ノード、そこから外れるメッシュ %d\n",
              nm, nrow(e$link10), d["n"], d["rev"], d["w2e"], 100 * d["w2e"] / d["n"], s["main"], s["mc_out"])) }
z <- intersect(grep("^mc_", od$node10$ID, value = TRUE), grep("^mc_", nw$node10$ID, value = TRUE))
a <- tt(od, z); b <- tt(nw, z); ok <- !is.na(a) & !is.na(b); dd <- b[ok] - a[ok]
cat(sprintf("18拠点への所要時間（混雑なし）修正後−修正前：中央値 %.1f分、平均 %.1f分、5分以上短く %.0f%%、長くなる %.0f%%、居住ゾーン（2拠点以上に届く）%d → %d\n",
            median(dd), mean(dd), 100 * mean(dd < -5), 100 * mean(dd > 0.5), sum(rowSums(!is.na(a)) > 1), sum(rowSums(!is.na(b)) > 1)))
