## ========================================================================== ##
## Near-balanced panel for IFE -------------------------------------------------
##
## IFE fills missing cells with the factor fit and re-estimates the factors from
## the filled grid. In the unrestricted panel most of the residual variation
## the factors are fitted to comes from filled cells of a few countries with
## long gaps (Libya, Yemen, Montenegro, Turkmenistan), which makes IFE
## sensitive to the sample. IFE (and AFE, on the same observations) is
## therefore estimated on a near-balanced panel, the countries observed in at
## least MIN_SHARE (75%) of the 58 years 1962-2019 of the L = 0 model, and
## compared with the unrestricted panel (170 countries), for
##   - L = 0 and L = 5, every observation with L lags of climate available
##     (the L = 5 model of the near-balanced panel keeps the countries of the
##     L = 0 model: the main sample),
##   - Interactive and Direct specifications.
##
## Section 3.2 of the paper quotes the share of the IFE grid that is imputed
## (imputed_share: 20-29% unrestricted, about 3% restricted) and the country
## carrying most of each factor's loadings (factors: LBY in the unrestricted
## panel). The cumulative coefficients of the restricted rows are those of
## Table S1 and of the AFE column of Table S4; 07_main_fits.R checks them
## against its own fits, 09_sample_robustness.R checks the unrestricted rows
## against its full-sample fits.
##
## Usage: Rscript code/02_sample_selection.R
## Out: output/sample_selection_samples.csv  one row per model: observations,
##                                           countries, years, IFE grid cells,
##                                           imputed share, factor loadings
##      output/sample_selection_cum.csv      cumulative coefficient
##                                           sum_j beta_j of every climate term
## ========================================================================== ##

## ========================================================================== ##
## 1. Data and estimators ------------------------------------------------------
## ========================================================================== ##
source("../src/_setup.R")
NLAG <- 5
source(file.path(root_dir, "code", "_estimators.R"))

MIN_SHARE <- 0.75

## _estimators.R restricts the outcome to observations with 5 lags available;
## the L = 0 model uses all available observations
base <- full
raw  <- read_dta(file.path(data_dir, "GDP_reg_panelData_full_sample.dta")) %>%
    mutate(iso = as.character(iso)) %>%
    filter(iso != "KIR") %>%
    rename(logD_gdp = logd_gdp) %>%
    arrange(iso, year)
stopifnot(identical(raw$iso, base$iso), identical(raw$year, base$year))
base_nat <- base
base_nat$logD_gdp <- raw$logD_gdp

set_model <- function(sp, LL) {
    regs  <<- regs_for(sp)
    L     <<- LL
    terms <<- c(regs, if (LL > 0) as.vector(outer(paste0("l", 1:LL, "_"), regs, paste0)))
}

## observations of the LL-lag model (logD_gdp NA elsewhere)
lag_sample <- function(LL) {
    d <- if (LL == 0) base_nat else base
    lag_terms <- if (LL > 0) as.vector(outer(paste0("l", 1:LL, "_"), regs, paste0))
    d$logD_gdp[!complete.cases(d[, c("logD_gdp", regs, lag_terms)])] <- NA
    d
}

## estimation sample; restrict = TRUE keeps the years with data, and the
## countries observed in >= MIN_SHARE of the years with data of the ref-lag
## sample (ref = LL: the model's own sample), and rebuilds the country trend
## columns
make_sample <- function(LL, restrict, ref = LL) {
    d <- lag_sample(LL)
    if (!restrict) return(d)
    yk <- sort(unique(d$year[!is.na(d$logD_gdp)]))
    r  <- lag_sample(ref)
    ok <- !is.na(r$logD_gdp)
    sh <- tapply(ok, r$iso, sum) / n_distinct(r$year[ok])
    ck <- names(sh)[sh >= MIN_SHARE]
    d  <- d %>%
        filter(iso %in% ck, year %in% yk) %>%
        select(-starts_with("T1_"), -starts_with("T2_")) %>%
        arrange(iso, year)
    T1 <- diag(length(ck)) %x% matrix(yk - min(base$year) + 1, ncol = 1)
    T2 <- T1^2
    colnames(T1) <- paste0("T1_", seq_along(ck))
    colnames(T2) <- paste0("T2_", seq_along(ck))
    bind_cols(d, as_tibble(T1), as_tibble(T2))
}

## linear combination w'b of the climate coefficients and its standard error
lin <- function(f, w) c(est = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))

## ========================================================================== ##
## 2. Fit ----------------------------------------------------------------------
## ========================================================================== ##
## ref_L: lag length whose sample selects the countries of a restricted panel;
## the main sample takes the countries of the L = 0 model for both lag lengths
cfg <- expand_grid(L = c(0, 5), restricted = c(FALSE, TRUE),
                   estimator = c("IFE", "AFE"), spec = c("Interactive", "Direct")) %>%
    mutate(ref_L = if_else(restricted, 0, L))
res <- mclapply(seq_len(nrow(cfg)), function(r) {
    cf <- cfg[r, ]
    set_model(cf$spec, cf$L)
    d <- make_sample(cf$L, cf$restricted, cf$ref_L)
    f <- if (cf$estimator == "IFE") run_ife(d) else run_afe(d)
    cm <- map_dfr(regs, function(v) {
        x <- lin(f, setNames(as.numeric(terms %in% c(v, if (L > 0) paste0("l", 1:L, "_", v))), terms))
        tibble(term = v, estimate = x[["est"]], std.error = x[["se"]],
               p.value = 2 * pnorm(-abs(x[["est"]] / x[["se"]])))
    })
    ## the N x T grid of the sample; IFE imputes the cells without an observation
    cells <- n_distinct(d$iso) * n_distinct(d$year)
    list(sample = bind_cols(cf, tibble(nobs = f$nobs, countries = f$countries,
                                       years = paste(f$years, collapse = "-"),
                                       cells = cells, imputed_share = 1 - f$nobs / cells,
                                       factors = if (is.null(f$fac_top)) NA_character_ else
                                           paste(sprintf("%s %.0f%%", f$fac_top$top_iso,
                                                         100 * f$fac_top$top_share), collapse = ", "))),
         cum = bind_cols(cf, cm, tibble(nobs = f$nobs, countries = f$countries,
                                        years = paste(f$years, collapse = "-"))))
}, mc.cores = 16)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))

## ========================================================================== ##
## 3. Export -------------------------------------------------------------------
## ========================================================================== ##
smp <- map_dfr(res, "sample")
write_csv(smp,                 file.path(out_dir, "sample_selection_samples.csv"))
write_csv(map_dfr(res, "cum"), file.path(out_dir, "sample_selection_cum.csv"))
cat("Wrote output/sample_selection_{samples,cum}.csv\n\n")
print(as.data.frame(smp %>%
    filter(estimator == "IFE", spec == "Interactive") %>%
    mutate(imputed_share = sprintf("%.2f%%", 100 * imputed_share)) %>%
    select(L, restricted, nobs, countries, years, cells, imputed_share, factors)),
    row.names = FALSE)
