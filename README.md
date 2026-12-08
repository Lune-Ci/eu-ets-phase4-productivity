# From Compliance to Competitiveness? Empirical Study on EU ETS Phase IV Transition Costs (2005–2023)

[![Python](https://img.shields.io/badge/Python-3.10%2B-blue.svg)](https://www.python.org/)
[![R](https://img.shields.io/badge/R-4.2%2B-276DC3.svg)](https://www.r-project.org/)
[![License: MIT](https://img.shields.io/badge/License-MIT-green.svg)](LICENSE)

**Author:** Qian LUO (Lead Researcher — Data Pipeline, Econometrics & Visualization)  
**Affiliation:** M.Sc. in Public Policy and Environmental Economics, Faculté d'Économie, Université de Montpellier  
**Academic Advisor:** Prof. Francesco Ricci (Center for Environmental Economics – Montpellier, CEE-M)  
**JEL Classification:** Q58; Q43; D24  

---

## 1. Overview & Motivation

In 2021, the European Union Emissions Trading System (**EU ETS**) entered **Phase IV** with tighter linear cap reductions and rising carbon allowance prices, coinciding almost immediately with the **2022 European energy price crisis**. This repository provides the cleaned balanced panel dataset, dual **Python & R** econometric replication scripts, spatial visualization pipeline, and empirical outputs evaluating a central climate-economics question:

> **Was the post-2021 industrial labor productivity decline in Europe driven by stricter EU ETS carbon pricing, or by the confounding exogenous energy price shock?**

Using a balanced multi-dimensional panel of **3,132 observations across 27 EU member states and 13 NACE Rev. 2 industrial sectors (2005–2023)**, we apply a **Multi-way Fixed Effects Difference-in-Differences (DiD)** framework to disentangle regulatory compliance costs from energy-price inflation, examine sectoral heterogeneity between protected and fully auctioned industries, and unpack underlying labor-hoarding and R&D mechanisms.

---

## 2. Empirical Strategy

Our baseline multi-way fixed effects specification isolates the post-2021 regulatory break from country-sector energy cost shocks:

$$\ln(LP_{ict}) = \alpha + \gamma (\text{Treated}_i \times \text{Post2021}_t) + \beta_1 (\text{Energy\_Price}_{ct} \times \text{Energy\_Intensity}_{ict}) + \beta_2 \text{Carbon\_Intensity}_{ict} + \mu_i + \eta_c + \lambda_t + \varepsilon_{ict}$$

- **$LP_{ict}$**: Sectoral Labor Productivity (Gross Value Added / Total Employment, Eurostat SBS)
- **$\text{Treated}_i$**: EU ETS regulatory exposure mapped via European Commission Delegated Decision (EU) 2019/708 (Carbon Leakage List)
- **$\text{Energy\_Shock}_{ict}$**: Country-year industrial electricity/gas prices (Eurostat `nrg_pc_205`/`nrg_pc_203`) interacted with sectoral energy intensity
- **Fixed Effects**: Sector ($\mu_i$), Country ($\eta_c$), and Year ($\lambda_t$), with standard errors clustered at the sector level (or country level in single-sector heterogeneity regressions).

---

## 3. Key Findings & Visual Highlights

| Specification | Treated × Post-2021 | Energy Shock (Price × Intensity) | Carbon Intensity | Obs. | $R^2$ |
| :--- | :---: | :---: | :---: | :---: | :---: |
| **(1) Baseline (Full FE)** | `-0.0738` (0.0677) | `-0.2884***` (0.0675) | `-0.0111***` (0.0002) | 3,132 | 0.7372 |
| **(2) Steel — Protected (`C24`)** | `0.1927` (0.1251) | `-0.3251***` (0.1033) | `-0.0909***` (0.0347) | 208 | 0.8451 |
| **(3) Electricity — Exposed (`D35`)** | `-0.1772***` (0.0571) | *(Absorbed)* | *(Missing)* | 494 | 0.9417 |
| **(4) Transport Placebo (`C30`)** | `+0.2783***` *(Post-2021)* | *(Absorbed)* | *(Missing)* | 467 | 0.9188 |

*Notes: Standard errors in parentheses. `*** p < 0.01`, `** p < 0.05`, `* p < 0.10`. Full tables and Kronmal (1993) employment-denominator robustness checks are in `results/`.*

### Core Empirical Takeaways
1. **Energy Shock vs. Carbon Penalty**: Controlling for asymmetric sectoral energy shocks eliminates the average negative aggregate carbon-policy coefficient, showing that record natural gas/electricity prices drove the headline productivity slump.
2. **Shield vs. Sword Heterogeneity**: Free carbon allowances shielded steel (`C24`), whereas fully auctioned electricity generators (`D35`) suffered a highly significant `-0.1772***` productivity drop.
3. **Labor Hoarding ("Output–Employment Scissors")**: Industrial value added fell sharply after 2021 while skilled employment stayed rigid, mechanically depressing measured labor productivity.
4. **R&D "Green Innovation Illusion"**: Auxiliary regressions reveal that seemingly stable R&D intensity is driven by a **denominator paradox** (value added collapsed faster than R&D expenditure) and **survivor bias** among missing smaller reporting units.

### Selected Figures

<p align="center">
  <img src="figures/01_eu27_ets_exposure_map.png" width="48%" alt="EU-27 Spatial ETS Exposure Map" />
  <img src="figures/04_labor_hoarding_scissors.png" width="48%" alt="Labor Hoarding Dynamics" />
</p>
<p align="center">
  <img src="figures/05_shield_vs_sword_forest.png" width="48%" alt="Protected vs Fully Exposed Industries" />
  <img src="figures/06_decoupling_tradeoff.png" width="48%" alt="Short-run Decoupling Trade-off" />
</p>

---

## 4. Methodological Extensions: Shift-Share, Dynamic Event Study, Causal ML (DML) & Unsupervised Typology

To address mechanical ratio endogeneity (Kronmal, 1993) in contemporaneous intensity controls and move beyond standard linear TWFE, `src/r/09_shift_share_event_study_dml.R` and `src/r/10_industrial_typology_ml.R` implement four publication-grade extensions on the dense 2016–2023 panel:

1. **Ratio-Bias-Free Pre-Period Shift-Share Identification**: Replaces contemporaneous `Energy_Intensity_VA` with strictly predetermined 2016–2020 baseline intensity interacted with country energy prices, plus **Entity FE + Country × Year FE** ($R^2 = 0.900$). Across all four bias-free specifications, `Treated × Post-2021` remains robustly negative (`-0.233*` to `-0.271*`).
2. **Dynamic Event Study (`ref = 2020`)**: Confirms **flat pre-Phase IV parallel trends across 2016–2020** (all estimates within `[-0.035, +0.002]`, insignificant), followed by a sharp, persistent structural drop in Phase IV (`-0.167*` in 2021, `-0.299***` in 2022, `-0.295***` in 2023).
3. **5-Fold Cross-Fitted Double/Debiased Machine Learning (DML)**: Implements Chernozhukov et al. (2018) orthogonalization using a country-stratified **GAM + Bagged CART Trees ensemble** (`ATE = -0.396*`, `p = 0.030`), revealing pronounced CATE heterogeneity across pre-2021 energy-intensity quartiles (`Q3 = -0.529**`).
4. **Outlier-Robust Unsupervised Industrial Typology & Longitudinal Transition Dynamics**: Resolves K-Means outlier hijacking via `log1p` + 1%/99% winsorization, validating optimal **$K = 4$** via peak Average Silhouette Width (`0.439`, $R^2 = 0.610$, min cluster size = `300`). Tracks **365 matched EU country-sector entities** from Pre-2021 to Phase IV: **90.3%** of *Green R&D Pioneers* stayed resilient, **90.3%** of the *Transitioning Majority* remained locked in place (only **3.1%** upgraded), and **70.0%** of *High-Carbon Process Emitters* shifted into *Energy-Intensive Heavy Industry* under the 2021–2023 shock.

<p align="center">
  <img src="figures/08_event_study_shift_share.png" width="48%" alt="Dynamic Event Study (Shift-Share + Country x Year FE)" />
  <img src="figures/09_dml_heterogeneous_cate.png" width="48%" alt="5-Fold Cross-Fitted Double/Debiased ML CATE" />
</p>
<p align="center">
  <img src="figures/10_industrial_typology_pca_silhouette.png" width="48%" alt="Outlier-Robust Industrial Archetypes & Silhouette Validation" />
  <img src="figures/11_transition_dynamics_heatmap.png" width="48%" alt="Longitudinal Industrial Transition Matrix (Pre-2021 vs Phase IV)" />
</p>

---

## 5. Repository Structure

```text
eu-ets-phase4-productivity/
├── data/
│   ├── clean_panel_data_v2.csv        # Cleaned EU-27 × 13 NACE-2 balanced panel (2005–2023)
│   └── countries.geo.json             # GeoJSON boundaries for EU-27 choropleth mapping
├── src/
│   ├── python/
│   │   ├── 01_descriptive_stats.py    # Table 1 summary statistics & Welch's t-tests
│   │   ├── 02_main_regressions.py     # Multi-way FE DiD, heterogeneity, placebo & robustness
│   │   ├── 03_rd_mechanism_and_bias.py# R&D crowding-out, denominator & survivor-bias tests
│   │   ├── 04_spatial_exposure_map.py # GeoPandas EU-27 spatial carbon-exposure mapping
│   │   └── 05_generate_figures.py     # Publication-grade empirical figures
│   └── r/
│       ├── 00_load_data.R             # R data loader
│       ├── 01_descriptive_stats.R     # Descriptive statistics in R
│       ├── 02_main_regression.R       # Multi-way FE estimation via fixest
│       ├── 06_placebo_test.R          # Non-ETS placebo specification
│       ├── 08_j_curve_story.R         # Productivity J-curve visualizations
│       ├── 09_shift_share_event_study_dml.R # Shift-Share, Event Study & 5-Fold DML (Causal ML)
│       ├── 10_industrial_typology_ml.R      # Outlier-Robust Clustering, Silhouette & Transition Matrix
│       └── replicate_analysis.R       # Full R replication script
├── figures/                           # High-resolution (300 DPI) empirical, ML & spatial plots
├── results/                           # Verified econometric & ML output logs
├── requirements.txt
└── LICENSE
```

---

## 6. Quick Start (Replication)

```bash
# 1. Core Python pipeline
pip install -r requirements.txt
python src/python/01_descriptive_stats.py
python src/python/02_main_regressions.py
python src/python/03_rd_mechanism_and_bias.py
python src/python/04_spatial_exposure_map.py
python src/python/05_generate_figures.py

# 2. Advanced R econometric, Causal ML & Unsupervised Typology extensions
Rscript src/r/09_shift_share_event_study_dml.R
Rscript src/r/10_industrial_typology_ml.R
```

---

## 7. Next Research Extension
- **CBAM Phase-In Analysis (2024–2026)**: Extending the panel to evaluate the progressive phase-out of free allowances under the EU Carbon Border Adjustment Mechanism (Regulation (EU) 2023/956).

---

## Data Sources
- **Eurostat**: Structural Business Statistics (`sbs_na_ind_r2`), Energy Balances (`nrg_bal_c`), Industrial Electricity & Gas Prices (`nrg_pc_205`, `nrg_pc_203`), Air Emissions Accounts (`env_ac_ainah_r2`), Business Enterprise R&D (`rd_e_berdindr2`).
- **EMBER**: Daily EU Allowance (EUA) Carbon Price Series.
- **European Commission**: Delegated Decision (EU) 2019/708 (Phase IV Carbon Leakage List).
