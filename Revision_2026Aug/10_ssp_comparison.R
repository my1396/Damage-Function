## ========================================================================== ##
## Scenario comparison: SSP126, SSP245, SSP370, SSP585 -------------------------
##
## Collects the per-scenario outputs of
##   7_bootstrap_lagged_projection.R   global 2100 damage, coefficient bootstrap
##   9-2_IE_effects_uncertainty.R      interactive contribution (IE), bootstrap
##   9-1_IE_country_decomposition.R    country-level IE at L = 0
## (run each with the scenario as argument; SSP585 files carry no suffix) and
## puts them side by side. All four scenarios use the same fits
## (lagged_climate_fits.rds, corrected IFE) and the same draw seed, so draw b
## uses the same standard-normal vector in every scenario.
##
## Also reports the climate change each scenario implies over 2021-2100 and,
## for SSP585, the change relative to the pre-fix snapshot in
## output/_prefix_2026-08 (IFE before the missing-cell imputation fix).
##
## Out: output/ssp_comparison_global.csv , _ie.csv , _country.csv , _climate.csv
##      output/ssp_comparison.txt
## ========================================================================== ##

suppressMessages(library(tidyverse))

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source(file.path(root_dir, "Revision_2026Aug", "_projection_common.R"))
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
pre_dir <- file.path(out_dir, "_prefix_2026-08")

SSPS <- c("SSP126", "SSP245", "SSP370", "SSP585")
sfx  <- function(ssp) if (ssp == "SSP585") "" else paste0("_", tolower(ssp))
rd   <- function(stem, ssp, dir = out_dir)
    read_csv(file.path(dir, paste0(stem, sfx(ssp), ".csv")), show_col_types = FALSE)

## ========================================================================== ##
## 1. Climate change implied by each scenario, 2021-2100 -----------------------
## ========================================================================== ##
climate <- map_dfr(SSPS, function(ssp) {
    inp <- load_projection_inputs(ssp, root_dir)
    w   <- inp$POP[, 1] / sum(inp$POP[, 1])           # 2021 population weights
    dT  <- inp$cl$tmp_trend * PROJ_HORIZ
    dP  <- inp$cl$pre_trend * PROJ_HORIZ
    tibble(ssp = ssp, countries = nrow(inp$cl),
           dT_mean = mean(dT), dT_popw = sum(w * dT),
           dT_p10 = quantile(dT, .10), dT_p90 = quantile(dT, .90),
           dP_mean = mean(dP), dP_popw = sum(w * dP))
})

## ========================================================================== ##
## 2. Global 2100 damage -------------------------------------------------------
## ========================================================================== ##
global <- map_dfr(SSPS, ~ rd("bootstrap_lagged_summary", .x)) %>%
    select(ssp, estimator, L, point, median, q05, q95, q025, q975,
           p_worse_than_50pct)

## ========================================================================== ##
## 3. Interactive contribution (IE) at 2100 ------------------------------------
## ========================================================================== ##
ie <- map_dfr(SSPS, function(ssp) {
    pt <- rd("IE_effects_path_quantiles", ssp) %>%
        filter(year == max(year)) %>%
        select(estimator, L, component, point) %>%
        pivot_wider(names_from = component, values_from = point,
                    names_prefix = "point_")
    rd("IE_effects_draws_2100", ssp) %>%
        group_by(estimator, L) %>%
        summarise(median = median(IE_2100),
                  q05 = quantile(IE_2100, .05), q95 = quantile(IE_2100, .95),
                  p_mitigate = mean(IE_2100 > 0), .groups = "drop") %>%
        left_join(pt, by = c("estimator", "L")) %>%
        mutate(ssp = ssp, .before = 1)
})

## ========================================================================== ##
## 4. Country-level IE at L = 0 ------------------------------------------------
## ========================================================================== ##
country_all <- map_dfr(SSPS, ~ rd("IE_country_decomposition", .x) %>% mutate(ssp = .x))
country <- country_all %>%
    group_by(ssp, estimator) %>%
    summarise(
        countries     = n(),
        share_IE_pos  = mean(IE_effect > 0),
        share_all_neg = mean(delta_all < 0),
        share_dir_neg = mean(delta_dir < 0),
        share_flip    = mean(sign(delta_all) != sign(delta_dir)),
        share_dominant = mean(IE_effect > 0 & delta_all < 0 & delta_dir < 0),
        median_all    = median(delta_all),
        median_dir    = median(delta_dir),
        median_IE     = median(IE_effect),
        .groups = "drop")

## same country, same estimator: does its IE sign change across scenarios?
ie_sign <- country_all %>%
    select(ssp, estimator, ISO_C3, IE_effect) %>%
    pivot_wider(names_from = ssp, values_from = IE_effect) %>%
    filter(if_all(all_of(SSPS), ~ !is.na(.x))) %>%     # countries in all four
    group_by(estimator) %>%
    summarise(countries = n(),
              same_sign_all4 = mean((SSP126 > 0) == (SSP245 > 0) &
                                    (SSP245 > 0) == (SSP370 > 0) &
                                    (SSP370 > 0) == (SSP585 > 0)),
              .groups = "drop")

## ========================================================================== ##
## 5. SSP585 before vs after the IFE fix ---------------------------------------
## ========================================================================== ##
fix_cmp <- if (dir.exists(pre_dir)) {
    old <- read_csv(file.path(pre_dir, "bootstrap_lagged_summary.csv"), show_col_types = FALSE)
    global %>% filter(ssp == "SSP585") %>%
        select(estimator, L, point_new = point, q05_new = q05, q95_new = q95) %>%
        left_join(old %>% select(estimator, L, point_old = point,
                                 q05_old = q05, q95_old = q95),
                  by = c("estimator", "L"))
} else NULL

## ========================================================================== ##
## 6. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(global,  file.path(out_dir, "ssp_comparison_global.csv"))
write_csv(ie,      file.path(out_dir, "ssp_comparison_ie.csv"))
write_csv(country, file.path(out_dir, "ssp_comparison_country.csv"))
write_csv(climate, file.path(out_dir, "ssp_comparison_climate.csv"))

pp  <- function(x) round(100 * x, 1)
sink(file.path(out_dir, "ssp_comparison.txt"))
cat("SCENARIO COMPARISON: SSP126 / SSP245 / SSP370 / SSP585\n")
cat("======================================================\n")
cat("Interactive specification (M = 8), corrected IFE fits, BHM aggregation,\n")
cat("1,000 coefficient draws per configuration. Units: % of 2100 GDP.\n\n")

cat("--- 1. Climate change 2021-2100 (country trends x 80 years) ---\n")
print(as.data.frame(climate %>% mutate(across(where(is.double), ~round(.x, 2)))),
      row.names = FALSE)

cat("\n--- 2. Global GDP impact in 2100: point [90% CI], P(loss > 50%) ---\n")
print(as.data.frame(global %>% transmute(
    ssp, estimator, L, point = pp(point), median = pp(median),
    q05 = pp(q05), q95 = pp(q95), p_worse_than_50pct = round(p_worse_than_50pct, 3))),
    row.names = FALSE)

cat("\n--- 3. Interactive contribution IE = delta^All - delta^Dir at 2100 ---\n")
cat("    (positive = interactions mitigate)\n")
print(as.data.frame(ie %>% transmute(
    ssp, estimator, L, IE = pp(point_IE), All = pp(point_All), Dir = pp(point_Dir),
    median = pp(median), q05 = pp(q05), q95 = pp(q95), p_mitigate = round(p_mitigate, 3))),
    row.names = FALSE)

cat("\n--- 4. Country level, L = 0, 2100 ---\n")
print(as.data.frame(country %>% mutate(across(starts_with("share"), ~round(100 * .x, 1)),
                                       across(starts_with("median"), pp))),
      row.names = FALSE)
cat("\n    share of countries whose IE sign is the same in all four scenarios:\n")
print(as.data.frame(ie_sign %>% mutate(same_sign_all4 = round(100 * same_sign_all4, 1))),
      row.names = FALSE)

if (!is.null(fix_cmp)) {
    cat("\n--- 5. SSP585 global 2100 impact, before vs after the IFE fix ---\n")
    print(as.data.frame(fix_cmp %>% mutate(across(c(-estimator, -L), pp))), row.names = FALSE)
}
sink()

cat(readLines(file.path(out_dir, "ssp_comparison.txt")), sep = "\n")
