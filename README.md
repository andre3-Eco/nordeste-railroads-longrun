# Steam Engines in the Backlands: Transport Infrastructure and Long-Run Technology Adoption in Northeast Brazil (1870–2010)

**Authors:** André Elias Lopes (PIMES–UFPE) & Diego Firmino Costa da Silva (UFRPE / PIMES–UFPE)  
**Conference Milestones:** Accepted at the **54th Brazilian Economic Association Meeting (ANPEC 2026)** · Presented at **XXIV ENABER (2026)** and the **XXXI Regional Economics Meeting (ANPEC/BNB, 2026)**

---

## Overview

This repository contains the replication scripts and main analytical figures for our Master's research at **PIMES/UFPE** investigating whether historical railway expansion (1858–2003) generated persistent long-run effects on municipal economic development, sectoral transformation, urbanization, human development, and technology adoption across **1,232 Minimum Comparable Areas (MCAs)** in Northeast Brazil.

| Historical & Synthetic Network Evolution | Long-Run Persistence on GDP & Population |
| :---: | :---: |
| ![Railway Network Evolution](figures/railway_network_evolution_en.png) | ![Long-Run Persistence Effects](figures/long_run_persistence_effects.png) |

---

## Empirical Strategy & Causal Identification

Because railway routes were not assigned randomly, naive regressions confound infrastructure effects with prior economic or political selection. Our identification strategy addresses endogenous placement through:

1. **Continuous Spatial Treatment:** Georeferenced historical railway exposure across **75 annual inauguration cuts (1858–2003)** harmonized to 1970 MCAs, measured via 5 km corridor buffer density (with 10 km and 20 km robustness checks).
2. **Least Cost Path (LCP) Instrumental Variable (2SLS):** A counterfactual synthetic network connecting predetermined historical endpoints using **Dijkstra's algorithm** over an engineering friction surface calibrated from **SRTM topography (elevation/slope)** and **hydrographic barriers**, excluding terminal nodes from estimation.
3. **Mechanisms & Historical Digitization:** Integration with newly digitized municipal records from the **1920 Brazilian General Census** (industrial/agricultural machinery, power capacity, and occupations) to test embodied technology adoption and spatial spillovers.
4. **Robustness Suite:** Heteroskedastic, state-clustered, and **Conley spatial standard errors** (50 km, 100 km, 200 km), randomized LCP spatial placebos, and future-network temporal placebos.

---

## Repository Structure

```text
nordeste-railroads-longrun/
├── README.md
├── LICENSE
├── .gitignore
├── figures/                      # Publication-grade figures & spatial maps
└── scripts/
    ├── 01-preparacao/            # MCA harmonization, buffers, LCP & 1920 Census integration
    ├── 02-analise/               # 2SLS estimations, mechanisms, spillovers, placebos & plots
    ├── 03-testes_diagnosticos/   # Diagnostics, balance & stepwise sensitivity scripts
    ├── 04-revisao_pareceres/     # Spatial inference (Conley), permutation & robustness modules
    └── exploratoria/             # Topographic friction surface & OpenTopography setup
```

> **Data Availability Note:** Heavy raw geospatial rasters/geopackages and restricted intermediate `.RData` images are excluded via `.gitignore` to keep this repository lightweight and reproducible. Scripts document all official public data sources (IBGE, IpeaData, SRTM/OpenTopography, WorldClim, and DGE/IBGE 1920 Census).

---

## Key Figures
- [`figures/Evolucao_Rede_Carrossel.png`](figures/Evolucao_Rede_Carrossel.png) — Construction of the cost surface, synthetic LCP route, and 5 km buffer exposure.
- [`figures/multidimensional_effects_1950.png`](figures/multidimensional_effects_1950.png) — Sectoral GDP, urbanization, and MHDI impacts.
- [`figures/spillover_effects_1950.png`](figures/spillover_effects_1950.png) — Direct vs. neighboring-MCA spatial spillovers.
- [`figures/direct_effects_maquinario_geral_1920.png`](figures/direct_effects_maquinario_geral_1920.png) — 1920 Census machinery & technology adoption channel.

---

## License
Code and documentation in this repository are released under the [MIT License](LICENSE).
