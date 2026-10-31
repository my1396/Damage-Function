## ========================================================================== ##
## Rescale projected warming to the IPCC AR6 assessed global warming -----------
##
## The country trends in data/<SSP>/climate_trend/ are raw multi-model means of
## 8 (SSP126) to 14 (SSP585) CMIP6 models, a different set per scenario. Raw
## CMIP6 means run warmer than the IPCC assessment, which is constrained by
## observations. Burke et al. (2026) avoid this by taking global warming from
## FaIR (calibrated to the assessment) and pattern-scaling it to countries.
##
## Here we keep each scenario's country pattern and rescale its warming so the
## implied global-mean warming equals the AR6 best estimate:
##   1. implied global warming per country = 75 * trend_i / r_i, where r_i is
##      the ratio of country i's population-weighted warming to global-mean
##      warming (BHM 2015, CMIP5 RCP8.5, getTemperatureChange.R), and 75 years
##      spans 2015.5 -> 2090.5 (2011-2020 -> 2081-2100);
##   2. implied global warming of the scenario = median over countries;
##   3. AR6 best estimate (SPM Table SPM.1, 2081-2100 relative to 1850-1900)
##      minus 1.09 C (2011-2020 relative to 1850-1900);
##   4. scale = AR6 / implied. Applied to the temperature and precipitation
##      trends in _projection_common.R (PROJ_CLIMATE = "obs_ar6"); scaling
##      precipitation with the same factor is the pattern-scaling convention.
##
## Out: output/climate_ar6_scale.csv
## ========================================================================== ##

suppressMessages(library(tidyverse))

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
out_dir  <- file.path(root_dir, "Revision_2026Aug", "output")
BHM_FILE <- "/Users/menghan/Documents/GDP/BurkeHsiangMiguel2015_Replication/data/input/CCprojections/CountryTempChange_RCP85.csv"
AR6_2081_2100 <- c(SSP126 = 1.8, SSP245 = 2.7, SSP370 = 3.6, SSP585 = 4.4)
AR6_2011_2020 <- 1.09
SPAN          <- 2090.5 - 2015.5

## ========================================================================== ##
## 1. Country-to-global warming ratios -----------------------------------------
## ========================================================================== ##
ratio <- read_csv(BHM_FILE, show_col_types = FALSE) %>%
    group_by(iso = GMI_CNTRY) %>%
    summarise(r = mean(Tconv), .groups = "drop")

## ========================================================================== ##
## 2. Implied global warming and scale factor ----------------------------------
## ========================================================================== ##
scale <- map_dfr(names(AR6_2081_2100), function(ssp) {
    read_csv(file.path(root_dir, sprintf("data/%s/climate_trend/climate_trend_tas.csv", ssp)),
             show_col_types = FALSE) %>%
        inner_join(ratio, by = c("ISO_C3" = "iso")) %>%
        summarise(ssp = ssp, countries = n(),
                  implied = median(SPAN * trend_annual / r),
                  implied_p25 = quantile(SPAN * trend_annual / r, .25),
                  implied_p75 = quantile(SPAN * trend_annual / r, .75))
}) %>%
    mutate(ar6 = AR6_2081_2100[ssp] - AR6_2011_2020, scale = ar6 / implied)

write_csv(scale, file.path(out_dir, "climate_ar6_scale.csv"))
print(as.data.frame(scale %>% mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
