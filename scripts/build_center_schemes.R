# 従業地の設定（中心地の集合）を作る：K1（天神・博多1つ）、all（従業者1人以上の全メッシュ）
# 所要時間行列・L_j_hat・omega_j の作り方は build_matrices.R（base-year-revision/08）・build_base2021_inputs.R と同じ
# 記録：project_log/employment-centers/01_center-schemes/notes.md
# 実行（リポジトリルート）：Rscript scripts/build_center_schemes.R
# 出力：data/processed/centers_<K1|all>/（dists0.xdr, railway_dist.xdr, dists0.bike.xdr, work_zone.xdr, inputs_<time|voronoi>.xdr）
suppressMessages({library(sf); library(dplyr); library(tidyr); library(cppRouting)})

load("data/osm/link10.xdr"); load("data/osm/node10.xdr"); load("data/key_code_sf.xdr")
load("data/osm/rail_network.xdr"); load("data/osm/rail_network.nodes.xdr")
load("data/dists0.xdr"); zones_all <- rownames(dists0)
# 居住ゾーンは全設定で固定：今のメインと同じ847（今の中心地に2つ以上届く行、mc_50300426 を除く）
res_fixed <- setdiff(zones_all[rowSums(!is.na(dists0)) > 1], "mc_50300426")

rd <- function(p, cols) {
  x <- read.csv(p, fileEncoding = "CP932", stringsAsFactors = FALSE, na.strings = c("", "NA"))
  x <- x[-1, ] %>% filter(!is.na(KEY_CODE))
  x %>% transmute(KEY_CODE = as.character(KEY_CODE),
                  across(all_of(unname(cols)), ~replace_na(suppressWarnings(as.numeric(.)), 0)))
}
emp_y <- list(
  `2009` = rd("data/raw/経済センサス2009/tblT000616S5030.csv", "T000616002") %>% rename(emp = T000616002),
  `2014` = rd("data/raw/経済センサス従業員数1kmメッシュ/tblT000841S5030.csv", "T000841002") %>% rename(emp = T000841002),
  `2021` = rd("data/raw/経済センサス2021/tblT001146S5030.csv", "T001146022") %>% rename(emp = T001146022))

ind_cols <- c(C = "T001157025", D = "T001157026", E = "T001157027", F = "T001157029", G = "T001157030",
              H = "T001157031", I = "T001157032", J = "T001157033", K = "T001157034", L = "T001157035",
              M = "T001157036", N = "T001157037", O = "T001157038", P = "T001157039", Q = "T001157040",
              R = "T001157041")
ind21 <- rd("data/raw/経済センサス　1kmメッシュ　産業別従業者数/tblT001157S5030.csv",
            c("T001157022", "T001157023", ind_cols, "T001157042"))
ind21 <- ind21 %>% transmute(KEY_CODE, AS = T001157022,
                             AB = pmax(T001157023 - rowSums(across(all_of(unname(ind_cols)))), 0),
                             across(all_of(unname(ind_cols))), S = T001157042)
names(ind21)[match(ind_cols, names(ind21))] <- names(ind_cols)
wage <- read.csv("data/raw/賃金構造基本統計調査　福岡　産業別/Fukuoka_avg_wage_by_year.csv", stringsAsFactors = FALSE)
wage_vec <- function(y) {
  w <- wage %>% filter(year == y); v <- setNames(w$avg_wage, w$Industry_id)
  c(AB = v[["ALL"]], v[names(ind_cols)], S = v[["ALL"]])
}

nodes <- data.frame(node10$ID, st_coordinates(node10)); names(nodes) <- c("Node", "X", "Y")
mk <- function(sp) makegraph(df = (link10 %>% mutate(FFtime = linklen / sp * 60 / 1e3))[, c("ID1", "ID2", "FFtime")] %>%
                               st_drop_geometry(), directed = TRUE, coords = nodes)
g_road <- makegraph(df = (link10 %>% mutate(FFtime = linklen / maxspeed * 60 / 1e3))[, c("ID1", "ID2", "FFtime")] %>%
                      st_drop_geometry(), directed = TRUE, coords = nodes)
g_bike <- mk(15)
lk <- data.frame(type = c("rail", "subway", "access"), speed = c(60, 40, 5))
lr <- rbind(rail_network, rail_network %>% rename(ID1 = ID2, ID2 = ID1)) %>% left_join(lk, by = "type") %>%
  mutate(FFtime = length / speed * 60 / 1e3)
nr <- data.frame(rail_network.nodes$nodeID, st_coordinates(rail_network.nodes)); names(nr) <- c("Node", "X", "Y")
g_rail <- makegraph(df = lr[, c("ID1", "ID2", "FFtime")] %>% st_drop_geometry(), directed = TRUE, coords = nr)

ks <- key_code_sf %>% mutate(KEY_CODE = as.character(KEY_CODE))
mp <- st_centroid(ks); meshes <- ks$KEY_CODE
assign_voronoi <- function(cen) {
  if (length(cen) == 1) return(data.frame(KEY_CODE = meshes, center = cen))
  cp <- st_centroid(ks %>% filter(KEY_CODE %in% cen))
  vor <- cp %>% st_geometry() %>% st_union() %>% st_voronoi() %>% st_collection_extract("POLYGON") %>% st_sf()
  vor <- st_join(vor, cp %>% dplyr::select(center = KEY_CODE), join = st_intersects)
  st_join(mp %>% dplyr::select(KEY_CODE), vor, join = st_within) %>% st_drop_geometry()
}
assign_time <- function(cen) {
  tm <- get_distance_matrix(g_road, from = paste0("mc_", meshes), to = paste0("mc_", cen), algorithm = "mch")
  tm <- tm[, paste0("mc_", cen), drop = FALSE]
  best <- apply(tm, 1, function(x) if (all(is.na(x))) NA_integer_ else which.min(x))
  a <- data.frame(KEY_CODE = sub("mc_", "", rownames(tm)), center = cen[best])
  a <- a[match(meshes, a$KEY_CODE), ]
  miss <- is.na(a$center)
  if (any(miss)) { av <- assign_voronoi(cen); a$center[miss] <- av$center[match(a$KEY_CODE[miss], av$KEY_CODE)] }
  attr(a, "n_fallback") <- sum(miss)
  a
}

# 候補：K1＝天神・博多（50303302、モデルでは1つの広域拠点）。all＝対象範囲内で2021年の従業者1人以上
e21 <- emp_y$`2021`
cand <- list(
  K1  = "50303302",
  all = sort(setdiff(e21$KEY_CODE[e21$emp >= 1 & paste0("mc_", e21$KEY_CODE) %in% zones_all], "50300426")))
cat("固定の居住ゾーン", length(res_fixed), "\n")

for (nm in names(cand)) {
  cen0 <- cand[[nm]]; ce0 <- paste0("mc_", cen0)
  stopifnot(all(ce0 %in% nodes$Node))
  road0 <- get_distance_matrix(g_road, from = zones_all, to = ce0, algorithm = "mch")[, ce0, drop = FALSE]
  # 道路網で孤立した候補は除く。メインの valid_work_cols と同じ基準（2ゾーン以上から届く）を、固定の居住ゾーンで数える
  # （島など別の道路網にある候補は、居住ゾーンに入らない孤立メッシュからしか届かないので除かれる）
  # さらに、居住ゾーンの半数以上から届かない候補も除く（50303278 など約10メッシュのまとまりは、外へは出られるが
  # 外から入れない。OSM の一方通行の向きの問題とみられる。notes.md 参照）
  reach <- colSums(!is.na(road0[res_fixed, , drop = FALSE]))
  cen <- cen0[reach > length(res_fixed) / 2]; ce <- paste0("mc_", cen)
  dropped <- setdiff(cen0, cen)
  road <- road0[, ce, drop = FALSE]
  bike <- get_distance_matrix(g_bike, from = zones_all, to = ce, algorithm = "mch")[, ce, drop = FALSE]
  zr <- zones_all[zones_all %in% nr$Node]
  no_rail <- setdiff(ce, nr$Node)
  rail <- get_distance_matrix(g_rail, from = zr, to = intersect(ce, nr$Node), algorithm = "mch")
  rail <- rail[, intersect(ce, nr$Node), drop = FALSE]

  out <- file.path("data/processed", paste0("centers_", nm)); dir.create(out, recursive = TRUE, showWarnings = FALSE)
  work_zone_new <- cen
  dists0 <- road; save(dists0, file = file.path(out, "dists0.xdr"))
  dists0.bike <- bike; save(dists0.bike, file = file.path(out, "dists0.bike.xdr"))
  dists0 <- rail; save(dists0, file = file.path(out, "railway_dist.xdr"))
  save(work_zone_new, file = file.path(out, "work_zone.xdr"))
  cat(sprintf("[%s] 候補 %d → 中心地 %d（孤立で除外 %d：%s）、鉄道網に無い中心地 %d、道路NA %d、自転車NA %d、鉄道NA %d\n",
              nm, length(cen0), length(cen), length(dropped), paste(head(dropped, 10), collapse = ","),
              length(no_rail), sum(is.na(road)), sum(is.na(bike)), sum(is.na(rail))))

  for (am in c("time", "voronoi")) {
    a <- if (am == "time") assign_time(cen) else assign_voronoi(cen)
    L_by_year <- lapply(emp_y, function(e) {
      x <- a %>% left_join(e, by = "KEY_CODE") %>% mutate(emp = replace_na(emp, 0)) %>%
        group_by(center) %>% summarise(L_j_hat = sum(emp), .groups = "drop")
      x <- data.frame(L_j_hat = x$L_j_hat[match(cen, x$center)], row.names = cen); x$L_j_hat[is.na(x$L_j_hat)] <- 0; x
    })
    mix <- a %>% left_join(ind21, by = "KEY_CODE") %>% mutate(across(-c(KEY_CODE, center), ~replace_na(., 0))) %>%
      group_by(center) %>% summarise(across(-KEY_CODE, sum), .groups = "drop")
    mix <- mix[match(cen, mix$center), ]
    share <- as.matrix(mix[, c("AB", names(ind_cols), "S")])
    rs <- rowSums(share); rs[is.na(rs)] <- 0
    tot <- colSums(share, na.rm = TRUE)
    if (any(rs == 0)) share[rs == 0, ] <- matrix(tot / sum(tot), nrow = sum(rs == 0), ncol = ncol(share), byrow = TRUE)  # 産業構成が無い領域は全域の構成
    share <- share / rowSums(share)
    omega_by_year <- lapply(c(`2009` = 2009, `2014` = 2014, `2021` = 2021), function(y)
      data.frame(KEY_CODE = cen, omega_j = as.vector(share %*% wage_vec(y))))
    L_j_hat <- L_by_year$`2021`; omega_j <- omega_by_year$`2021`; assignment <- a
    save(work_zone_new, L_j_hat, omega_j, L_by_year, omega_by_year, assignment, share,
         file = file.path(out, paste0("inputs_", am, ".xdr")))
    cat(sprintf("  %s: 2021総従業者 %.0f、L_j_hat 0の中心地 %d、産業構成なしで全域の構成を使った中心地 %d、ω_j(2021) %.1f〜%.1f、直線で補ったメッシュ %s\n",
                am, sum(L_j_hat$L_j_hat), sum(L_j_hat$L_j_hat == 0), sum(rs == 0),
                min(omega_j$omega_j), max(omega_j$omega_j),
                ifelse(is.null(attr(a, "n_fallback")), "-", attr(a, "n_fallback"))))
  }
}
