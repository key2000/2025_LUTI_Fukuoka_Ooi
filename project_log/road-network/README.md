# road-network/

道路網（OSM 由来の `data/osm/link10.xdr`・`node10.xdr`）の不具合の調査と修正のテーマ（2026-12-10〜）。
道路網は `scripts/Fukuoka_OSM_03_copied.R` で作られている（link3〜link10 は処理段階の通し番号）。

## 試行

| # | フォルダ | 内容 | 状態 |
|---|---|---|---|
| 01 | `01_oneway-direction/` | 一方通行リンクの向きの誤り（全て西→東）と、メッシュの接続先の問題 | 調査済み。修正は判断待ち（`decision_2026-12-10.html`） |
