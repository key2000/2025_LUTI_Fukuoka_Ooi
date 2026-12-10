# link10 の一方通行リンクの向きを、元のOSM（Fukuoka.osm2）の線の向きと比べる。向きを直した場合の影響も測る
# 実行（リポジトリルート）：Rscript project_log/road-network/01_oneway-direction/check_oneway_direction.R
suppressMessages({library(sf); library(dplyr); library(igraph); library(cppRouting)})
load("data/osm/Fukuoka.osm2.xdr"); load("data/osm/link10.xdr"); load("data/osm/node10.xdr")
load("data/dists0.xdr"); load("data/work_zone.xdr")
o <- Fukuoka.osm2 %>% filter(oneway == "yes")
ow <- link10 %>% filter(oneway == "yes", highway != "access") %>% mutate(osm = sub("_.*$", "", linkID)) %>% filter(osm %in% o$osm_id)
nxy <- st_coordinates(node10)[, 1:2]; rownames(nxy) <- node10$ID
oo <- o[match(ow$osm, o$osm_id), ]
pos <- function(i, p) st_line_project(st_geometry(oo[i, ]), st_sfc(st_point(p), crs = st_crs(oo)), normalized = TRUE)
ow$rev <- sapply(seq_len(nrow(ow)), function(i) pos(i, nxy[ow$ID1[i], ]) > pos(i, nxy[ow$ID2[i], ]))
ow$w2e <- nxy[ow$ID1, 1] < nxy[ow$ID2, 1]
cat(sprintf("一方通行リンク %d：元データと逆 %d（%.0f%%）、西→東向き %d（%.0f%%）\n",
            nrow(ow), sum(ow$rev), 100 * mean(ow$rev), sum(ow$w2e), 100 * mean(ow$w2e)))

l <- st_drop_geometry(link10); fix <- l
i <- match(ow$linkID[ow$rev], fix$linkID); tmp <- fix$ID1[i]; fix$ID1[i] <- fix$ID2[i]; fix$ID2[i] <- tmp
scc <- function(d) { g <- graph_from_data_frame(d[, c("ID1", "ID2")]); s <- components(g, "strong")
  m <- s$membership; names(m) <- V(g)$name; mc <- grep("^mc_", names(m), value = TRUE)
  c(main = max(s$csize), mc_out = sum(m[mc] != which.max(s$csize))) }
cat("強連結の最大成分・主成分外のメッシュ：今", scc(l), "／向き修正後", scc(fix), "\n")
nodes <- data.frame(node10$ID, st_coordinates(node10)); names(nodes) <- c("Node", "X", "Y")
mkg <- function(d) makegraph(df = (d %>% mutate(FFtime = linklen / maxspeed * 60 / 1e3))[, c("ID1", "ID2", "FFtime")], directed = TRUE, coords = nodes)
ce <- paste0("mc_", work_zone); z <- rownames(dists0)
a <- get_distance_matrix(mkg(l), z, ce, algorithm = "mch")[, ce]; b <- get_distance_matrix(mkg(fix), z, ce, algorithm = "mch")[, ce]
ok <- !is.na(a) & !is.na(b); d <- b[ok] - a[ok]
cat(sprintf("18拠点への所要時間（混雑なし）修正後−今：中央値 %.1f分、平均 %.1f分、5分以上短く %.0f%%、居住ゾーン（2拠点以上に届く）%d → %d\n",
            median(d), mean(d), 100 * mean(d < -5), sum(rowSums(!is.na(a)) > 1), sum(rowSums(!is.na(b)) > 1)))
