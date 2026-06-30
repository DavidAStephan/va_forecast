# Mapping Expenditure Forecasts to Industry GVA

**Purpose.** Turn expenditure-side (E-side) forecasts — household consumption, government,
investment, inventories and exports — into **gross value added (GVA) by industry/division**,
in a form that ports directly into a forecasting model (e.g. EViews) as a set of **constant
linear coefficients**:

```
GVA_industry = a·C + b·I + c·G + ... 
```

The model is a constant-price Leontief input-output model built on the **ABS 2023-24**
Input-Output tables. Because all of its coefficients are fixed at the base year, the mapping
from expenditure aggregates to GVA is **exactly linear** — which is what makes it portable.

---

## 1. Key result (TL;DR)

For every industry *j* and expenditure driver *k* there is a constant coefficient
**β[j,k]** such that

$$
\text{GVA}_j \;=\; \sum_k \beta_{j,k}\, E_k ,
\qquad
\beta_{j,k} \;=\; v_j \cdot s_k \cdot \big(\mathbf{L}_d\,\boldsymbol{\varphi}_k\big)_j .
$$

- The same coefficients apply to **real** and **nominal** E (the model uses identical
  coefficients for both); run real drivers → real GVA, nominal drivers → nominal GVA.
- Aggregating industries to ANZSIC divisions just sums the coefficients:
  $B_{D,k} = \sum_{j\in D}\beta_{j,k}$.
- The full coefficient tables are written to
  [`outputs/gva_mapping_division.csv`](outputs/gva_mapping_division.csv) (20 divisions × 12 drivers)
  and [`outputs/gva_mapping_industry.csv`](outputs/gva_mapping_industry.csv) (115 industries × 12 drivers).

A numerical check in the build confirms `β·E` reproduces the full model to ~1e-10 $m.

---

## 2. Data sources

| Source | Catalogue | Role |
|:-------|:----------|:-----|
| Input-Output tables 2023-24 | 5209.0.55.001 | domestic flows $\mathbf{Z}_d$, domestic final demand, primary inputs |
| Expenditure on GDP | 5204.0 Table 2 | real (chain-volume) & nominal expenditure aggregates |
| GVA by industry | 5204.0 Table 5 | actual real GVA by division (validation/backtest) |
| Balance of Payments | 5302.0 Table 6 | non-monetary gold exports (export-split concordance) |
| Labour Account | 6150.0.55.003 | base-year employment & hours by industry (employment mapping) |

Base year = **2023-24**, which is also the chain-volume reference year, so real levels need no
rebasing and base-year modelled GVA matches ABS exactly.

---

## 3. Method (how the coefficients are built)

1. **Domestic final demand from Table 5.** The ABS *domestic* use table (Table 5) gives final
   demand by product **net of imports**, by category. Using it directly (instead of
   approximating the total use table by a single import ratio) makes the base year reproduce
   published GVA exactly — 115/115 industries within 1%.

2. **Composition and domestic share.** For each driver *k*, the base-year product mix
   $\boldsymbol{\varphi}_k$ (sums to 1) and domestic share $s_k$ (domestic ÷ total) are fixed.
   A driver level $E_k$ becomes product-level domestic final demand $E_k\, s_k\, \varphi_{k}$.

3. **Leontief inverse.** $\hat{\mathbf{x}} = \mathbf{L}_d\,\mathbf{f}$ converts final demand into
   gross output through the supply chain, where $\mathbf{L}_d=(\mathbf{I}-\mathbf{A}_d)^{-1}$ and
   $a_{ij}=Z_{d,ij}/x_j$.

4. **Value added.** $\text{GVA}_j = v_j\,\hat{x}_j$ with $v_j=(w_j+\pi_j+\tau_j)/x_j$ the
   base-year value-added share (single deflation — see caveats).

Substituting 2→4 and collecting terms in $E_k$ gives the linear coefficient
$\beta_{j,k} = v_j\, s_k\, (\mathbf{L}_d\varphi_k)_j$ above.

---

## 4. The drivers

The coefficient tables carry **12** driver columns. Use the aggregate **or** its split — never
both (they double-count):

| Driver | Meaning | Alternative |
|:-------|:--------|:------------|
| `C` | household consumption (total) | or `rent` + `non_rent` |
| `rent` | dwelling rent (imputed + actual) | — |
| `non_rent` | non-rent consumption | — |
| `G` | government consumption | — |
| `I` | gross fixed capital formation | — |
| `dI` | change in inventories | — |
| `X` | exports (total) | or the five BoP buckets below |
| `rural_goods` | rural goods exports | — |
| `nonrural_commodities` | non-rural commodity exports (ores, coal, gas, base metals, refined fuels) | — |
| `manufactured` | manufactured exports | — |
| `services` | service exports (education, tourism, transport, professional) | — |
| `all_other` | other exports incl. non-monetary gold ($34.2bn, from BoP) | — |

Splits matter where the sub-components route to different industries **and** are forecast to
move differently — strongly true for exports (commodities → Mining; services → education/
tourism), and for rent vs non-rent (rent is ~100% domestic → Ownership of dwellings).

---

## 5. The mapping equations

Each row of [`outputs/gva_mapping_division.csv`](outputs/gva_mapping_division.csv) is one
equation. Coefficients are **$ of GVA per $ of the driver** (pure numbers; both sides in $m).
Showing only terms ≥ 0.005 for readability:

```
GVA_Agriculture  = 0.3282·rural_goods − 0.0794·dI + 0.0236·non_rent + 0.0159·manufactured
                   + 0.0106·I + 0.0078·services
GVA_Mining       = 0.6995·nonrural_commodities + 0.2457·all_other + 0.0234·I
                   + 0.0183·manufactured + 0.0123·non_rent + 0.0112·rural_goods + ...
GVA_Construction = 0.2364·I + 0.0615·all_other + 0.0277·rent + 0.0209·nonrural_commodities
                   + 0.0197·G + 0.0190·rural_goods + 0.0174·services + ...
GVA_Education    = 0.1252·G + 0.0877·services + 0.0337·non_rent
GVA_Health       = 0.2505·G + 0.0610·non_rent
GVA_OwnDwellings = 0.8115·rent + 0.0389·services
```

These read sensibly: Mining GVA is ~0.70 per \$ of commodity exports; Ownership of dwellings is
~0.81 per \$ of rent; Health/Education track government spending; Construction tracks investment.
(Each industry's GVA growth equals its output growth under single deflation — see caveats.)

---

## 6. Price basis — basic vs market (read this for an E-side model)

Industry GVA is measured at **basic prices**; expenditure (your E-side) is at **market
(purchasers') prices**, higher by *taxes less subsidies on products* (GST, excise, duties) plus
trade/transport margins. At the 2023-24 base the IO final-demand totals sit below the 5204.0
market-price aggregates by:

| Driver | basic/market ratio ρ | note |
|:-------|---------------------:|:-----|
| C | 0.932 | consumption carries GST |
| rent (imputed + actual) | 1.000 | no product tax on dwelling services |
| non_rent | 0.915 | |
| G | 1.000 | government consumption — no product tax/margin |
| I | 0.939 | |
| X (and the five export buckets) | 0.977 | exports near-FOB |

**Two coefficient sets are produced:**

- [`outputs/gva_mapping_division.csv`](outputs/gva_mapping_division.csv) — coefficients for
  **basic-price** final-demand inputs (the pure model).
- [`outputs/gva_mapping_division_market.csv`](outputs/gva_mapping_division_market.csv) —
  coefficients **rescaled by ρ** so they accept your **market-price** series directly
  (`β_market = β · ρ`). **Use these.** (Industry-level equivalents: `*_industry_market.csv`.)

**Reconciliation to your model.** The economy-wide identity holds at the base year:

```
GDP(market) 2,680,024 = Σ GVA(basic) 2,511,352 + taxes on products 168,672  (6.3% of GDP)
```

So industry GVA sums to GDP at **basic** prices; the **+6.3% product-tax wedge** is the bridge to
the market-price GDP your E-side identity (`C+I+G+ΔI+X−M`) already produces. Carry it as a single
`taxes on products` line — it is not allocated to industries.

## 7. Porting to EViews

A ready-to-paste program is generated at
[`outputs/gva_mapping_eviews.prg`](outputs/gva_mapping_eviews.prg) — one `genr` per division,
using the **market-price** coefficients and the split drivers. Rename the right-hand-side series
to match your model. Example lines:

```eviews
genr GVA_MINING = 0.00289*RENT + 0.01128*NONRENT + 0.00617*GOV + 0.02197*INV + 0.00563*DINV
                + 0.01093*X_RURAL + 0.68308*X_COMM + 0.01785*X_MANUF + 0.00637*X_SERV
                + 0.23995*X_OTHER
genr GVA_OWNERSHIP_OF_DWEL = 0.81153*RENT + 0.03800*X_SERV
```

Notes:

- **Market-price in, basic-price GVA out.** Feed your market-price driver series; the ρ rescaling
  is already baked in.
- **Pick one consumption basis** (`C` *or* `rent`+`non_rent`) and **one export basis**
  (`X` *or* the five buckets) — the `.prg` uses the splits; swap to `C`/`X` columns from the CSV
  if that is what your model carries.
- **Real vs nominal:** the *same* coefficients apply to real or nominal driver series (real → real
  GVA, nominal → nominal GVA); the ratio is the implied deflator.
- **No intercept** — the base year reproduces exactly, so these are pure ratio equations.
- **Units:** drivers in \$m → GVA in \$m (scale-free).

---

## 8. Industry employment & hours (from GVA + your aggregates)

Given your **aggregate** employment and total-hours forecasts, the industry GVA forecasts
distribute them across industries via base-year labour productivity. Two reconciled steps —
GVA sets the mix, your aggregates are the control totals:

$$
\text{hours}_i = \text{HOURS}_{\text{agg}}\cdot\frac{\text{GVA}_i/p_i}{\sum_j \text{GVA}_j/p_j},
\qquad
\text{persons}_i = \text{EMP}_{\text{agg}}\cdot\frac{\text{hours}_i/h_i}{\sum_j \text{hours}_j/h_j}
$$

with base-year **productivity** $p_i=\text{GVA}_i/\text{hours}_i$ and **hours per worker**
$h_i=\text{hours}_i/\text{persons}_i$. Both aggregates are hit exactly, and the base year
reproduces itself.

- Base-year labour by division (ABS **Labour Account 6150.0.55.003**, FY2023-24) and the derived
  productivity / hours-per-worker / intensities are in
  [`outputs/employment_mapping.csv`](outputs/employment_mapping.csv). Productivity spans
  ~\$48/hr (accommodation & food) to ~\$634/hr (mining); hours/worker from ~1,115 (accommodation,
  heavy part-time) to ~2,100 (mining). **Ownership of dwellings is excluded** (no labour).
- A ready-to-run [`outputs/employment_eviews.prg`](outputs/employment_eviews.prg) implements both
  steps — run it *after* `gva_mapping_eviews.prg`, with `HOURS_AGG` and `EMP_AGG` set to your
  aggregate forecasts. It outputs `HOURS_<div>` and `EMP_<div>` for all 19 divisions.

The `hours_intensity` / `emp_intensity` columns are the **constant-coefficient** alternative
(`hours_i = intensity_i · GVA_i`) if you don't want the aggregate reconciliation — simpler, but
it won't hit your control totals.

**Caveat:** base-year productivity and hours-per-worker are held fixed by industry, so each
industry's hours move 1:1 with its GVA and economy-wide productivity enters only through the
aggregate scaling. Industry-specific productivity *trends* (mining vs services diverge a lot)
would need an extra assumption per industry.

## 9. Optional: import-intensity adjustment (imports move with the data)

By default the domestic shares $s_k$ are frozen at the base year, so **imports are netted out
at base-year intensity** — there is no separate `M` term because imports generate no domestic
GVA (imported final goods are stripped by $s_k<1$; imported intermediates never enter the
domestic Leontief inverse). To let import penetration **track the data or your `M` forecast**
instead of staying frozen, each category's import share is scaled by an index
$\Phi = (M/\text{FD})_t / (M/\text{FD})_{\text{base}}$:

$$s_k(\Phi) = 1 - \min\!\big(1,\; \Phi\,(1-s_k)\big), \qquad \Phi>1 \Rightarrow \text{imports rising} \Rightarrow \text{less domestic GVA}.$$

- **In R:** `forecast_gva(E, intensity = Φ)` (e.g. `Φ = 1.10` lowers total GVA ~1%).
- **In EViews:** run [`outputs/import_adjust.prg`](outputs/import_adjust.prg) **before**
  `gva_mapping_eviews.prg`. It computes `PHI` from your `M_AGG` and rescales the import-heavy
  drivers in place (non-rent, investment, inventories; rent/government/exports barely move —
  they're ~100% domestic). Base penetration $M/\text{FD}=0.184$;
  [`outputs/import_intensity.csv`](outputs/import_intensity.csv) has the historical index.
- **Effect:** the backtest is barely changed for recent years (penetration has been flat,
  ~0.184) but the COVID era improves (2021-22 division gap 4.1 → 3.6 pp). The real value is
  letting your forward `M` forecast feed through, rather than fixing the recent gap (which is
  mostly single-deflation, not import intensity).

## 10. Optional bias correction

The fixed-coefficient model **over-predicts real GVA growth by ~1 pp/year** in aggregate
(it holds base-year import content fixed, and single deflation forces GVA growth = output
growth). The backtest against ABS actuals estimates a per-division annualised growth bias in
[`outputs/bias_factors.csv`](outputs/bias_factors.csv). Apply it in EViews as an add-factor on
the *growth* of each division (subtract `bias_annual_pp × horizon`), or ignore it for level work.
With only a few post-base years these are indicative and will firm up with new vintages.

---

## 11. Validation

- **In-sample (base year): exact** — 115/115 industries within 1% of published GVA
  (aggregate error +0.000%); base-year division GVA matches ABS 2023-24 to +0.0%.
- **Backtest (out-of-sample real GVA growth by division):** nearest forward year (2024-25)
  median gap **1.65 pp**, 14/20 divisions within 2 pp.
- **Linearity:** `β·E` reproduces the full model to ~1e-10 $m.

---

## 12. Caveats

- **Fixed coefficients** ($\mathbf{A}_d$, $\varphi_k$, $s_k$, $v_j$) — a short-run, fixed-
  structure projection; accuracy degrades for years far from 2023-24.
- **Fixed import content** — the main source of the growth over-prediction.
- **Single deflation** — real GVA growth = real output growth per industry; terms-of-trade and
  margin effects (mining, ownership of dwellings) are not captured. Full double deflation is not
  feasible forward (it needs per-industry price paths the E-side deflators can't pin down).
- **Splits help only** where sub-components route differently *and* move differently.

---

## 13. Reproducing

```
Rscript build_io_model.R
```

Downloads the four ABS files, builds the model, runs validation + backtest, and writes the
coefficient tables and `outputs/io_model.rds` (self-contained: `readRDS` then
`forecast_industry_gva(real_E, nominal_E)`). The derivation lives in Section 5b of
`build_io_model.R`.
