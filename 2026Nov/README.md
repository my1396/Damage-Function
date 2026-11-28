# Interactive Climate Effects on Economic Growth: replication code

Menghan Yuan, Thomas Leirvik and Hande Karabiyik

This folder reproduces analyses conducted in the paper and its Supplementary Information.
Country-level panel estimates (170 countries, 1961–2019) of how temperature, precipitation and their interactions affect growth of GDP per capita, with additive (AFE) and interactive (IFE, Bai 2009) fixed effects and distributed lags of climate.
The estimates are then used to project the impact of climate change on GDP to 2100 under four SSP scenarios.


## Requirements

- **R** 4.3 or later, with the packages
  `tidyverse`, `fixest`, `haven`, `knitr`, `sf`, `rnaturalearth`,
  `rnaturalearthdata`, `ggrepel` and `scales`.

- **Stata** 18 with `reghdfe`, `ftools`, `xtabond2` and `estout`.


## Layout

```
code/       scripts, run in numeric order; _*.R are helpers sourced by them
../data/    inputs, shared by every version of the analysis (see Data)
../src/     setup and ggplot theme, shared by every version
output/     intermediate results: csv, txt, rds      (created by the scripts)
figures/    figures of the paper, png                (created by the scripts)
```

## Scripts

Run in numeric order; each script's header lists its inputs and outputs.

| Script | Purpose |
|---|---|
| `01_climate_ar6_scale.R` | Scale factor that rescales the CMIP6 warming trends of each SSP to the IPCC AR6 assessed global warming |
| `02_sample_selection.R` | Near-balanced panel for IFE: the countries observed in at least 75% of the 58 years 1962–2019, against the unrestricted panel |
| `03_lag_stabilization.R` | Distributed-lag models with L = 0..10 on a common sample: cumulative marginal effect of temperature by lag length |
| `04_fig_lag_marginal_effect.R` | Fig 1 |
| `05_lag_selection.R` | AIC/BIC over separate temperature and precipitation lag lengths (Table S2) |
| `06_persistence_ratio.R` | Persistence ratio, cumulative over contemporaneous effect, with delta-method standard errors (Tables 1, S3) |
| `07_main_fits.R` | Main fits: AFE and IFE, Complete (Interactive) and Direct specifications, L = 0 and L = 5, with covariance matrices |
| `08_factor_number.R` | Number of IFE factors: Bai–Ng and Ahn–Horenstein criteria, sensitivity of the results |
| `09_sample_robustness.R` | Main models on the full sample and on 50%, 67%, 75% and 90% coverage thresholds; run with `0` and `5` (Tables S5, S6) |
| `10_dynamic_lagged_y.do` | Stata: lagged dependent variable, Arellano–Bond difference GMM (Table S4) |
| `11_joint_covariance.R` | Joint covariance of the Complete and Direct coefficients, so their projections can be drawn as a pair |
| `12_global_damage.R` | Global damage pathways to 2100 with bootstrap intervals (Fig 2) |
| `13_IE_global.R` | Global IE-effects (Complete minus Direct) with bootstrap intervals (Fig 3) |
| `14_IE_country.R` | Country IE-effects: scatter against baseline temperature and maps (Figs 4, 5, S1–S3) |

Helpers:

| File | Purpose |
|---|---|
| `_estimators.R` | Panel data with lagged climate terms; the AFE and IFE estimators |
| `_main_sample.R` | Main sample (near-balanced panel) and the evaluation points of the marginal effects |
| `_projection_common.R` | Projection inputs, the climate-impact path and the global aggregation |
| `../src/_setup.R` | Paths; sourced first by every script |
| `../src/_fig_theme.R` | ggplot theme and map colours |

## Data

The inputs are in `data/` at the root of the repository, one level above this folder, which every version of the analysis shares; `../src/_setup.R` points the scripts to it (`data_dir`).

| File | Content | Source |
|---|---|---|
| `GDP_reg_panelData_full_sample.dta` | Country-year panel, 170 countries, 1961–2019: growth of GDP per capita (`logd_gdp`, log difference of GDP per capita in constant 2010 US$), annual mean temperature (`tmp`, °C) and total precipitation (`pre`, m) | GDP: World Bank, World Development Indicators. Climate: CRU TS v4 (Harris et al. 2020), 0.5° grid cells aggregated to countries with population weights from the Gridded Population of the World (CIESIN), year 2000 |
| `cntry_ann_climate_gdpKD_1961to2019.csv` | GDP (`NY.GDP.MKTP.KD`), GDP per capita (`NY.GDP.PCAP.KD`) and population by country and year; GDP weights and the 2015–2019 baseline GDP per capita | World Bank, World Development Indicators |
| `SSP{126,245,370,585}/climate_trend/climate_trend_{tas,pr}.csv` | Projected temperature and precipitation by country: starting level and linear annual trend of the CMIP6 multi-model mean | CMIP6, Earth System Grid Federation |
| `baseline_growth/SSP{1,2,3,5}_GrowthProjections.csv` | Growth of GDP per capita by country without climate change, mean of the IIASA and OECD projections | SSP database (Riahi et al. 2017) |
| `SSP_Population_weight.csv` | Projected population by country and SSP (IIASA-WiC POP), millions | SSP database (Riahi et al. 2017) |


