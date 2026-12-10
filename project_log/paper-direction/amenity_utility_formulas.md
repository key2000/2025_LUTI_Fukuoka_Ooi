# 居住地アメニティ項 A_i を加えた効用関数の展開（2026-12-02）

**まだ論文に採用すると決めていない下書き**（採用が決まったら `promote-to-paper`）。
先生との相談で、効用関数の前に居住地ごとのアメニティ項 A_i を置き、GA などで A_i をフィッティングする方針になった。
これまでは A_i = 1 の条件だった（A_i = 1 とすると以下の式は現行モデルに戻る）。
式は数式表示に対応したビューア（GitHub、Positron/VS Code のプレビューなど）で読める。

## 1. 記号（コードとの対応）

| 記号 | 意味 | コード上の名前 |
|---|---|---|
| i, j | 居住ゾーン、従業ゾーン | 行 `nz_res`、列 `nz_work` |
| $y_{ij}$ | 可処分所得 $=\max(\omega_j-c_{ij},0)$ | `disposable_income_ij` |
| $z_{ij}$ | 合成財の消費（価格 $p=1$） | — |
| $a_{f,ij}$ | 床面積 | `a_fij_H` |
| $r_{ij}$ | 家賃（円/m²/月） | `r_ij_H` |
| $v_j$ | 従業地 j の労働者の効用水準（均衡で決まる） | `v_j_vec` |
| $\alpha_z,\alpha_a$ | 効用の弾力性（$\alpha_z+\alpha_a=1$） | `alpha_z`, `alpha_a` |
| $\alpha_0$ | $\alpha_z^{\alpha_z}\alpha_a^{\alpha_a}$ | `alpha_0` |
| $A_i$ | **居住地 i のアメニティ（新規）**。1 を中心に分布 | 未実装 |
| $\theta_H$ | 立地確率の感度 | `theta_H` |
| $F_i^S$ | 床面積の供給 | `A_Fi_S`（名前の A は area で、アメニティとは別物） |

## 2. 展開

**(1) 効用最大化**

$$
\max_{z_{ij},\,a_{f,ij}}\; u_{ij}=A_i\,z_{ij}^{\alpha_z}\,a_{f,ij}^{\alpha_a}
\quad\text{s.t.}\quad z_{ij}+r_{ij}\,a_{f,ij}=y_{ij}
$$

**(2) 需要関数。** A_i は定数倍なので一階条件に現れず、需要関数は現行と同じ。

$$
z_{ij}=\alpha_z\,y_{ij},\qquad a_{f,ij}=\frac{\alpha_a\,y_{ij}}{r_{ij}}
$$

**(3) 間接効用関数。** 需要関数を効用に代入する。ここで A_i が現れる。

$$
V_{ij}=A_i\,\alpha_z^{\alpha_z}\alpha_a^{\alpha_a}\,\frac{y_{ij}}{r_{ij}^{\alpha_a}}
=\frac{A_i\,\alpha_0\,y_{ij}}{r_{ij}^{\alpha_a}}
$$

**(4) 付け値家賃（コードの eq.11）。** $V_{ij}=v_j$ とおいて $r_{ij}$ について解く。

$$
r_{ij}^{H}=\left(\frac{A_i\,\alpha_0\,y_{ij}}{v_j}\right)^{1/\alpha_a}
$$

A_i = 1 なら現行の `(alpha_0*disposable_income_ij/v_j_matrix)^(1/alpha_a)` と一致する。

**(5) 床面積需要（eq.9）。** 式の形は現行と同じで、$r_{ij}^H$ を通じて A_i が入る。

$$
a_{f,ij}^{H}=\frac{\alpha_a\,y_{ij}}{r_{ij}^{H}}
=\alpha_a\,y_{ij}\left(\frac{v_j}{A_i\,\alpha_0\,y_{ij}}\right)^{1/\alpha_a}
$$

**(6) 立地確率（eq.12）と平均家賃（eq.13）。** 式の形は現行のまま、$r_{ij}^H$ に A_i が入る。

$$
P_{j\mid i}=\frac{\exp(\theta_H\,r_{ij}^{H})}{\sum_{j'}\exp(\theta_H\,r_{ij'}^{H})},
\qquad
\bar r_i=\sum_j P_{j\mid i}\,r_{ij}^{H}
$$

**(7) 供給側（eq.14, 15）。** 式は現行のまま。A_i は $\bar r_i$ を通じてのみ効く。

$$
F_i^{S}=\gamma_0\left(\frac{\gamma_0\gamma_1\,\bar r_i}{k_i}\right)^{\frac{\gamma_1}{1-\gamma_1}}G_i
$$

**(8) 世帯数（eq.17, 18）。**

$$
l_{ij}=\frac{F_i^{S}\,P_{j\mid i}}{a_{f,ij}^{H}}
=\frac{F_i^{S}\,P_{j\mid i}}{\alpha_a}
\left(\frac{A_i\,\alpha_0}{v_j}\right)^{1/\alpha_a}y_{ij}^{\frac{1}{\alpha_a}-1}
$$

**(9) 均衡条件（eq.19）。** これを満たす $v_j$ を `nleqslv` で求める。

$$
\tilde L_j(v)=\sum_i l_{ij}=\hat L_j
$$

**(10) 等価的偏差（EV）。** 現行の `EV = (1/α_0) r^{α_a} Δv`（メイン L.2747–2748）が、A_i を含む形に変わる。

$$
EV_{ij}=\frac{r_{ij}^{\alpha_a}}{A_i\,\alpha_0}\,\Delta v_j
$$

## 3. 現行モデルとの違い

| 項目 | 現行（$A_i=1$） | アメニティ付き |
|---|---|---|
| 付け値家賃 | $(\alpha_0 y_{ij}/v_j)^{1/\alpha_a}$ | $(A_i\alpha_0 y_{ij}/v_j)^{1/\alpha_a}$ |
| 家賃の A_i 依存 | なし | $r_{ij}\propto A_i^{1/\alpha_a}$ |
| 床面積・消費の需要関数の形 | 同じ | 同じ（$r_{ij}$ を通じてのみ変わる） |
| 供給側 | 同じ | 同じ（$\bar r_i$ を通じてのみ変わる） |
| EV | $r^{\alpha_a}\Delta v/\alpha_0$ | $r^{\alpha_a}\Delta v/(A_i\alpha_0)$ |

## 4. 注意点（未解決）

1. **A_i の水準は $v_j$ と区別できない。** $r_{ij}^H$ は $A_i/v_j$ の形でしか入らないため、全ゾーンの A_i を λ 倍して $v_j$ も λ 倍にしても結果は変わらない。
   基準化が必要（例：$\overline{\log A_i}=0$、または基準ゾーンで $A_i=1$）。
2. **家賃への影響が大きい。** $r\propto A_i^{1/\alpha_a}$ で、$\alpha_a=0.3$ なら約 $A_i^{3.3}$。
   $A_i=1.1$ で約 1.4 倍、$0.9$ で約 0.7 倍、$[0.8,1.2]$ でも約 0.5〜1.8 倍。探索範囲は狭めにする。
3. **k_i との分離が難しい。** 観測は、メッシュ別の世帯数と、市区町村別の家賃・床面積。
   メッシュごとに $k_i$ と $A_i$ の2つを自由にすると、メッシュ単位では区別がつかない。
   対策の案：$\log A_i$ に罰則（1 の周りに分布する事前分布）、または $A_i$ を駅距離などの共変量で表す。
4. 記号の衝突：コードの `A_Fi_S`（床面積供給）と、アメニティ A_i は別物。実装では変数名を `amenity_i` などにする。

## 5. 実装時に触る箇所（未実装、`scripts/Fukuoka_LUTI_model_260617.R`）

- L.478：`r_ij_H` に A_i を入れる。
- L.864：GA 側の `r_ij_H` にも A_i を入れる。
- L.2747–2748：EV の式に A_i を入れる。
- 較正結果の形式：`calib_result` に `A_i`（長さ `nz_res`）を追加する。ローダー側は、未定義のとき `rep(1, nz_res)` を使うようにして、既存の較正結果と互換にする。
- 先に `A_i = 1` で現行の結果が再現されることを確認する。
