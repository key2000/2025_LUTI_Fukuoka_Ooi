# 手段選択（自転車・自動車・鉄道のロジット、駐車場代あり）を、修正前と修正後の道路網で推定し直して比べる
# 手順は scripts/Fukuoka_modeChoide_260309_copied.R と同じ。違いは駐車場代だけ（下の PKP の注）
# 前提：PT（H29北部九州圏）の目的・代表交通手段別OD（元は先生の E: ドライブの t1208_1000003_all_...csv。同じ表を取り直した）
# 実行（リポジトリルート）：Rscript project_log/road-network/01_oneway-direction/reestimate_mode_choice.R
suppressMessages({library(sf); library(dplyr); library(tidyr); library(stringr); library(cppRouting)})
pt_csv <- "data/raw/pt/t1266_1000003_all.csv"  # プラットフォームの集計ツール：Bゾーン×目的7区分×代表交通手段8区分（2026-12-10 取得）
if (!file.exists(pt_csv)) stop("PT の目的・代表交通手段別OD を ", pt_csv, " に置いてから実行する")
out_dir <- "project_log/road-network/01_oneway-direction"

mesh <- st_read("data/bnd_mesh_wL10_filterd/bnd_mesh_wL10_filterd.shp", quiet = TRUE)
hh <- st_read("data/processed/実データ：メッシュごと世帯数/household.shp", quiet = TRUE) %>% st_drop_geometry() %>%
  mutate(KEY_CODE = as.character(KEY_CODE))
mesh <- mesh %>% mutate(KEY_CODE = as.character(KEY_CODE)) %>% left_join(hh, by = "KEY_CODE") %>%
  mutate(household = ifelse(is.na(household), 0, household))  # 世帯数の無いメッシュは0（無いとゾーン内が全部NAで代表点を選べない）
bz <- st_read("data/raw/H29_Hokubukyusyu_Bzone/H29_hokubukyusyu5PT_Bzone.shp", quiet = TRUE) %>% st_transform(st_crs(mesh))
bz <- bz[lengths(st_intersects(bz, mesh)) > 0, ]

# 代表点：Bゾーン内で世帯数が最大のメッシュ（発・着とも。元のスクリプトと同じ）
ix <- st_intersects(bz, mesh)
rep_mesh <- data.frame(ptz = as.numeric(bz$B5NO),
                       grd = mesh$KEY_CODE[sapply(ix, function(x) x[which.max(mesh$household[x])])])

ptd <- read.csv(pt_csv, stringsAsFactors = FALSE, fileEncoding = "CP932")
ptd <- ptd %>% select(O = "発ゾーン", D = "着ゾーン", mode = "代表交通手段", purpose = "目的", trips = "トリップ数") %>%
  filter(purpose == "1_通勤") %>% mutate(trips = suppressWarnings(as.numeric(trips))) %>% na.omit() %>%
  mutate(O = as.integer(str_extract(O, "\\d+$")), D = as.integer(str_extract(D, "\\d+$")))
mc <- data.frame(mode = c("1_徒歩", "2_自転車", "3_自動二輪車", "4_鉄道", "5_バス", "6_自動車"), code = c(1, 1, 2, 3, 3, 2))
ptd3 <- ptd %>% left_join(mc, by = "mode") %>% filter(O != 9999, D != 9999, O %in% rep_mesh$ptz, D %in% rep_mesh$ptz) %>%
  group_by(O, D, code) %>% summarise(trips = sum(trips), .groups = "drop") %>%
  left_join(rep_mesh, by = c("O" = "ptz")) %>% left_join(rep_mesh, by = c("D" = "ptz")) %>% na.omit()
zo <- paste0("mc_", sort(unique(ptd3$grd.x))); zd <- paste0("mc_", sort(unique(ptd3$grd.y)))

# 鉄道（道路網と無関係）
load("data/sgr.rail.xdr"); rn <- sgr$dict$ref  # 鉄道網に無いメッシュ（50300426）を代表点とするODは推定から外れる（元も同じ）
T.rail <- get_distance_matrix(sgr, from = intersect(zo, rn), to = intersect(zd, rn), algorithm = "mch")

# 駐車場代：元は Bゾーン内の地価（公示地価＋地価調査、PT_bnd3.6668）の平均。その中間ファイルが無いので、
# メインが使うメッシュ地価（LP_mean_2025）の Bゾーン内平均で代える。×0.03/365×12.5（円/日）は元と同じ
load("data/LP_mean_2025.xdr")
lp <- mesh %>% left_join(mean_by_poly %>% mutate(ID = as.character(ID)), by = c("KEY_CODE" = "ID"))
PKP <- data.frame(ptz = as.numeric(bz$B5NO),
                  parking = sapply(ix, function(x) mean(lp$mean_value[x], na.rm = TRUE)) * 0.03 / 365 * 12.5)

# 自動車：PT の自動車ODを道路網に配分した後の所要時間。自転車：15km/h（元と同じ）
road_times <- function(dir) {
  e <- new.env(); load(file.path(dir, "link10.xdr"), e); load(file.path(dir, "node10.xdr"), e)
  l <- e$link10; nodes <- data.frame(e$node10$ID, st_coordinates(e$node10)); names(nodes) <- c("Node", "X", "Y")
  hw <- sort(unique(l$highway)); stopifnot(length(hw) == 11)
  cap <- data.frame(hwy = hw, cap = c(10^4, 2500, 1700, 2500, 1700, 1500, 1500, 1250, 1250, 2500, 1700))
  l <- l %>% mutate(FFtime = linklen / maxspeed * 60 / 1e3) %>% merge(cap, by.x = "highway", by.y = "hwy", all.x = TRUE)
  g <- makegraph(df = st_drop_geometry(l)[, c("ID1", "ID2", "FFtime")], directed = TRUE, capacity = l$cap / 0.1,
                 alpha = 0.48, beta = 2.89, coords = nodes)
  car <- ptd3 %>% filter(code == 2)
  tr <- assign_traffic(Graph = g, from = paste0("mc_", car$grd.x), to = paste0("mc_", car$grd.y), demand = car$trips,
                       max_gap = 1e-4, algorithm = "bfw", verbose = FALSE)
  g2 <- makegraph(df = tr$data[, c("from", "to", "cost")], directed = TRUE, coords = nodes)
  gb <- makegraph(df = (st_drop_geometry(e$link10) %>% mutate(t = linklen / 15 * 60 / 1e3))[, c("ID1", "ID2", "t")],
                  directed = TRUE, coords = nodes)
  list(car = get_distance_matrix(g2, from = zo, to = zd, algorithm = "mch"),
       bike = get_distance_matrix(gb, from = zo, to = zd, algorithm = "mch"))
}

estimate <- function(tt) {
  long <- function(m, nm) { d <- as.data.frame(as.table(m)); names(d) <- c("o", "d", nm)
    d %>% mutate(O = str_extract(o, "\\d+$"), D = str_extract(d, "\\d+$")) %>% select(O, D, all_of(nm)) }
  tdf <- long(tt$bike, "T.bike") %>% left_join(long(tt$car, "T.car"), by = c("O", "D")) %>%
    left_join(long(T.rail, "T.rail"), by = c("O", "D"))
  md <- ptd3 %>% pivot_wider(names_from = code, values_from = trips) %>%
    select(O.pt = O, D.pt = D, O = grd.x, D = grd.y, Q.bike = "1", Q.car = "2", Q.rail = "3") %>%
    left_join(tdf, by = c("O", "D")) %>% filter(!is.na(T.bike), !is.na(T.car), !is.na(T.rail)) %>%
    mutate(across(c(Q.bike, Q.car, Q.rail), ~replace_na(., 0))) %>%
    left_join(PKP, by = c("O.pt" = "ptz")) %>% left_join(PKP, by = c("D.pt" = "ptz"))
  nll <- function(p) {
    Vb <- p[1] * md$T.bike; Vc <- p[1] * md$T.car + p[2] + p[4] * (md$parking.x + md$parking.y) / 2
    Vr <- p[1] * md$T.rail + p[3]
    -sum(md$Q.bike * Vb + md$Q.car * Vc + md$Q.rail * Vr - (md$Q.bike + md$Q.car + md$Q.rail) * log(exp(Vb) + exp(Vc) + exp(Vr)))
  }
  zz <- optim(c(-0.001, 0.001, 0.001, -0.0001), nll, method = "BFGS", hessian = TRUE)
  se <- sqrt(diag(solve(zz$hessian)))
  nll0 <- function(p) nll(c(0, p[1], p[2], 0))
  ll0 <- -optim(c(0, 0), nll0, method = "BFGS")$value
  list(result = data.frame(param = c("beta_time", "const_car", "const_rail", "beta_parking"), estimate = zz$par,
                           std_error = se, z = zz$par / se, p_value = 2 * pnorm(abs(zz$par / se), lower.tail = FALSE)),
       n_od = nrow(md), trips = sum(md$Q.bike + md$Q.car + md$Q.rail), rho2 = 1 - (-zz$value) / ll0,
       median_T.car = median(md$T.car))
}

res <- list(before = estimate(road_times("data/osm/before_oneway_fix_20261210")),
            after  = estimate(road_times("data/osm")))
load("data/before_oneway_fix_20261210/result.mc02.xdr"); res$used_until_now <- result
saveRDS(res, file.path(out_dir, "mode_choice_reestimate.rds"))
cmp <- data.frame(param = res$after$result$param, 今まで使っていた値 = res$used_until_now$estimate,
                  修正前の網で再推定 = res$before$result$estimate, 修正後の網で再推定 = res$after$result$estimate)
print(cmp, digits = 4)
for (k in c("before", "after")) cat(sprintf("%s: OD %d、トリップ %.0f、ρ² %.3f、自動車所要時間の中央値 %.1f分\n",
                                           k, res[[k]]$n_od, res[[k]]$trips, res[[k]]$rho2, res[[k]]$median_T.car))
# 採用するときは data/result.mc02.xdr を修正後の網の result で上書きする（修正前は data/before_oneway_fix_20261210/ にある）
# result <- res$after$result; save(result, file = "data/result.mc02.xdr")
