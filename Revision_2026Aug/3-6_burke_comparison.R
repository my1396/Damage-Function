## ========================================================================== ##
## Why do more lags lower the loss here, but raise it in Burke et al. (2026)? --
##
## Burke, Zahid, Diffenbaugh & Hsiang (2026, Nature 651) estimate
##     g_it = sum_{k=0}^{n} f(T_{i,t-k}, P_{i,t-k}) + a_i + d_t + c_i t + e_i t^2
##     f = b1k T + b2k T^2 + l1k P + l2k P^2
## by OLS (AFE), 1961-2019, all countries with data (n = 8,895 at 0 lags),
## ERA5-Land population-weighted climate, n = 0..10 lags, baseline n = 5.
## Their "more lags -> more negative" statement (Ext. Data Figs. 3-4) is about
## the GDP-WEIGHTED cumulative marginal effect
##     ME_w = sum_i w_i sum_k (b1k + 2 Tbar_i b2k),  w_i = GDP share,
## evaluated at each country's average temperature, and their projections use
## SSP3-7.0 with the 5-lag model.
##
## This script refits their specification on our data with plain lags, for
## n = 0..10, on the stationary (122) and full (170) samples, and reports
##   (1) ME_w, the GDP-weighted cumulative marginal effect (their statistic),
##   (2) the cumulative marginal effect at fixed temperatures,
##   (3) the global 2100 GDP impact under SSP370 with our projection machinery,
## for the Direct specification (theirs) and, for comparison, our Interactive
## specification. AFE only: their estimator.
##
## Out: output/burke_comparison.csv , output/burke_comparison.txt
## ========================================================================== ##

suppressMessages(library(tidyverse))
suppressMessages(library(fixest))
library(haven)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source(file.path(root_dir, "Revision_2026Aug", "_projection_common.R"))
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")

LAGS     <- 0:10
SSP      <- "SSP370"                      # Burke et al.'s projection scenario
T_EVAL   <- c(5, 10, 15, 20, 25, 28)      # fixed evaluation temperatures (°C)
AVG_YRS  <- 2010:2019                     # country average climate, end of sample
GDP_YRS  <- 2015:2019                     # GDP weights
SPECS    <- list(Direct = REGS_DIRECT, Interactive = REGS_INTERACT)

## ========================================================================== ##
## 1. Data ---------------------------------------------------------------------
## ========================================================================== ##
prep <- function(d) {
    d <- d %>%
        select(iso, year, logD_gdp, tmp, pre) %>%
        arrange(iso, year) %>%
        mutate(tmp2 = tmp^2, pre2 = pre^2,
               tmp_pre = tmp*pre, tmp2_pre = tmp^2*pre,
               pre2_tmp = pre^2*tmp, tmp2_pre2 = tmp^2*pre^2,
               tt = year - min(year) + 1, tt2 = tt^2) %>%
        group_by(iso)
    for (v in REGS_INTERACT) for (k in seq_len(max(LAGS))) {
        d <- d %>% mutate("l{k}_{v}" := dplyr::lag(.data[[v]], k))
    }
    ungroup(d)
}

stat <- read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE) %>% prep()
full <- read_dta("data/GDP_reg_panelData_full_sample.dta") %>%
    mutate(iso = as.character(iso)) %>%
    filter(iso != "KIR") %>%
    rename(logD_gdp = logd_gdp) %>%
    prep()
samples <- list(Stationary = stat, Full = full)

## country average climate (end of sample) and GDP weights
avg_clim <- full %>%
    filter(year %in% AVG_YRS) %>%
    group_by(iso) %>%
    summarise(Tbar = mean(tmp, na.rm = TRUE), Pbar = mean(pre, na.rm = TRUE),
              .groups = "drop")
gdp_w <- read_csv("data/cntry_ann_climate_gdpKD_1961to2019.csv",
                  show_col_types = FALSE, na = "..") %>%
    filter(year %in% GDP_YRS) %>%
    group_by(iso = ISO_C3) %>%
    summarise(gdp = mean(NY.GDP.MKTP.KD, na.rm = TRUE), .groups = "drop") %>%
    filter(is.finite(gdp))
P_MED <- median(stat$pre, na.rm = TRUE)

## ========================================================================== ##
## 2. Fit and summarise one (sample, spec, n) ----------------------------------
## ========================================================================== ##
## d g / d T at (T, P) for one lag's coefficient block, in REGS_INTERACT order
grad_T <- function(Tv, Pv, regs) {
    g <- c(tmp = 1, tmp2 = 2*Tv, pre = 0, pre2 = 0,
           tmp_pre = Pv, tmp2_pre = 2*Tv*Pv, pre2_tmp = Pv^2, tmp2_pre2 = 2*Tv*Pv^2)
    g[regs]
}

run_one <- function(smp, sp, L) {
    regs <- SPECS[[sp]]
    d    <- samples[[smp]]
    terms <- c(regs, if (L >= 1) as.vector(outer(paste0("l", seq_len(L), "_"), regs, paste0)))
    f <- as.formula(paste("logD_gdp ~", paste(terms, collapse = " + "),
                          "| iso[tt, tt2] + year"))
    m <- feols(f, data = d, cluster = ~iso, notes = FALSE, warn = FALSE)
    b <- coef(m)[terms]; V <- vcov(m)[terms, terms]

    ## beta_j matrix (rows j = 0..L) for the projection
    B <- matrix(0, L + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- b[regs]
    if (L >= 1) for (j in 1:L) B[j + 1, ] <- b[paste0("l", j, "_", regs)]

    ## cumulative marginal effect is linear in b: the same gradient on every
    ## lag, matched to the coefficient names (terms are ordered by variable)
    cum_w <- function(g) {
        w <- setNames(numeric(length(terms)), terms)
        for (v in regs) w[c(v, if (L >= 1) paste0("l", seq_len(L), "_", v))] <- g[[v]]
        w
    }
    lin   <- function(w) c(est = sum(w * b), se = sqrt(drop(t(w) %*% V %*% w)))

    ## (1) GDP-weighted, at each estimation-sample country's average climate
    cc <- tibble(iso = unique(d$iso[obs(m)])) %>%
        inner_join(avg_clim, by = "iso") %>% inner_join(gdp_w, by = "iso") %>%
        mutate(w = gdp / sum(gdp))
    gw <- Reduce(`+`, Map(function(Tv, Pv, w) w * grad_T(Tv, Pv, regs),
                          cc$Tbar, cc$Pbar, cc$w))
    mw <- lin(cum_w(gw))

    ## (2) fixed temperatures, median precipitation
    fixed <- map_dfr(T_EVAL, function(Tv) {
        r <- lin(cum_w(grad_T(Tv, P_MED, regs)))
        tibble(T_eval = Tv, me = r[["est"]], me_se = r[["se"]])
    })

    ## (3) global 2100 impact under SSP370
    d2100 <- tail(global_delta(eta_matrix(inp$cl, B, regs), inp$G, inp$POP, inp$gp0), 1)

    list(summary = tibble(sample = smp, spec = sp, L = L, nobs = nobs(m),
                          countries = n_distinct(d$iso[obs(m)]),
                          gdp_w_Tbar = sum(cc$w * cc$Tbar),
                          me_gdpw = mw[["est"]], me_gdpw_se = mw[["se"]],
                          impact_2100 = d2100),
         fixed = fixed %>% mutate(sample = smp, spec = sp, L = L, .before = 1))
}

inp <- load_projection_inputs(SSP, root_dir)

## ========================================================================== ##
## 3. Run the grid -------------------------------------------------------------
## ========================================================================== ##
grid <- expand_grid(sample = names(samples), spec = names(SPECS), L = LAGS)
res  <- pmap(grid, function(sample, spec, L) {
    cat(sprintf("  %-10s %-11s L=%2d\n", sample, spec, L))
    run_one(sample, spec, L)
})
summ  <- map_dfr(res, "summary")
fixed <- map_dfr(res, "fixed")

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(left_join(summ, fixed %>%
                        mutate(T_eval = paste0("me_", T_eval, "C")) %>%
                        select(-me_se) %>%
                        pivot_wider(names_from = T_eval, values_from = me),
                    by = c("sample", "spec", "L")),
          file.path(out_dir, "burke_comparison.csv"))

sink(file.path(out_dir, "burke_comparison.txt"))
cat("BURKE ET AL. (2026) SPECIFICATION ON OUR DATA: AFE, PLAIN LAGS 0..10\n")
cat("====================================================================\n\n")
cat(sprintf("GDP weights: mean GDP %d-%d; country climate: mean %d-%d; median P = %.3f\n",
            min(GDP_YRS), max(GDP_YRS), min(AVG_YRS), max(AVG_YRS), P_MED))
cat(sprintf("Projection: %s, BHM aggregation, %d countries, point estimates\n\n",
            SSP, nrow(inp$cl)))
cat("--- (1) GDP-weighted cumulative marginal effect and (3) 2100 impact ---\n")
print(as.data.frame(summ %>% mutate(across(c(me_gdpw, me_gdpw_se), ~round(.x, 5)),
                                    gdp_w_Tbar = round(gdp_w_Tbar, 1),
                                    impact_2100 = round(100 * impact_2100, 1))),
      row.names = FALSE)
cat("\n--- (2) cumulative marginal effect at fixed T (median P) ---\n")
print(as.data.frame(fixed %>% select(-me_se) %>%
                        mutate(T_eval = paste0(T_eval, "C"), me = round(me, 4)) %>%
                        pivot_wider(names_from = T_eval, values_from = me)),
      row.names = FALSE)
sink()

cat(readLines(file.path(out_dir, "burke_comparison.txt")), sep = "\n")
