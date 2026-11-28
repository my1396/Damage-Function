## ========================================================================== ##
## Main sample and evaluation points -------------------------------------------
##
## Sourced by the estimation scripts after _setup.R; sources _estimators.R
## with lags 1..NMAX of every climate term.
##
## Main sample: the full sample restricted to a near-balanced panel, the
## countries observed in at least MIN_SHARE = 75% of the 58 years from 1962 to
## 2019 in the L = 0 model (112 of 170 countries; CNTRY). make_sample() returns
## the estimation sample of a model with LL lags: the main-sample countries and
## the observations with LL lags of climate available (LL = NMAX: the common
## sample of the lag-length comparisons), with the country trend columns
## rebuilt.
##
## Evaluation points of d g / d T:
##   g_w   GDP-weighted gradient, at each country's 2010-2019 climate, weights =
##         mean GDP 2015-2019 over the main-sample countries
##   Tq    10th, 50th and 90th percentile temperature of the L = 0 main-sample
##         observations, at their median precipitation Pm
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample --------------------------------------------------------------
## ========================================================================== ##
NMAX <- 10
NLAG <- NMAX                                      # lags built by _estimators.R
source(file.path(root_dir, "code", "_estimators.R"))

MIN_SHARE <- 0.75
SPECS     <- c("Direct", "Interactive")
T_PCT     <- c(.10, .50, .90)                     # temperature evaluation points

## _estimators.R keeps only the observations with 5 lags available; restore
## the outcome
base <- full
raw  <- read_dta(file.path(data_dir, "GDP_reg_panelData_full_sample.dta")) %>%
    mutate(iso = as.character(iso)) %>%
    filter(iso != "KIR") %>%
    rename(logD_gdp = logd_gdp) %>%
    arrange(iso, year)
stopifnot(identical(raw$iso, base$iso), identical(raw$year, base$year))
base$logD_gdp <- raw$logD_gdp

## observations of the model with LL lags (logD_gdp NA elsewhere)
lag_sample <- function(LL, regs) {
    lag_terms <- if (LL > 0) as.vector(outer(paste0("l", 1:LL, "_"), regs, paste0))
    d <- base
    d$logD_gdp[!complete.cases(d[, c("logD_gdp", regs, lag_terms)])] <- NA
    d
}

## main-sample countries: observed in >= MIN_SHARE of the years of the L = 0 model
r0    <- lag_sample(0, REGS_INTERACT)
ok0   <- !is.na(r0$logD_gdp)
share <- tapply(ok0, r0$iso, sum) / n_distinct(r0$year[ok0])
CNTRY <- names(share)[share >= MIN_SHARE]
cat(sprintf("main sample: %d of %d countries, %d years\n",
            length(CNTRY), length(share), n_distinct(r0$year[ok0])))

## estimation sample: the main-sample countries and the observations with LL
## lags available (NMAX: the common sample, the same for every lag length;
## 07_main_fits.R uses LL = L); country trend columns rebuilt
make_sample <- function(regs, LL = NMAX) {
    d  <- lag_sample(LL, regs)
    yk <- sort(unique(d$year[!is.na(d$logD_gdp)]))
    d  <- d %>%
        filter(iso %in% CNTRY, year %in% yk) %>%
        select(-starts_with("T1_"), -starts_with("T2_")) %>%
        arrange(iso, year)
    T1 <- diag(length(CNTRY)) %x% matrix(yk - min(base$year) + 1, ncol = 1)
    T2 <- T1^2
    colnames(T1) <- paste0("T1_", seq_along(CNTRY))
    colnames(T2) <- paste0("T2_", seq_along(CNTRY))
    bind_cols(d, as_tibble(T1), as_tibble(T2))
}

## ========================================================================== ##
## 2. Evaluation ---------------------------------------------------------------
## ========================================================================== ##
## d g / d T at (T, P) for one lag's coefficient block
grad_T <- function(Tv, Pv) c(tmp = 1, tmp2 = 2*Tv, pre = 0, pre2 = 0, tmp_pre = Pv,
                             tmp2_pre = 2*Tv*Pv, pre2_tmp = Pv^2, tmp2_pre2 = 2*Tv*Pv^2)

## GDP weights over the main-sample countries
wmain <- wset %>% filter(iso %in% CNTRY) %>% mutate(w = gdp / sum(gdp))
g_w   <- Reduce(`+`, Map(function(Tv, Pv, w) w * grad_T(Tv, Pv),
                         wmain$Tbar, wmain$Pbar, wmain$w))
cat(sprintf("GDP weights: %d countries\n", nrow(wmain)))

## temperature points: percentiles over the observations of the L = 0 model,
## at median precipitation
est0 <- ok0 & r0$iso %in% CNTRY
Tq   <- quantile(r0$tmp[est0], T_PCT)
Pm   <- median(r0$pre[est0])
cat(sprintf("evaluation points: T = %s C (%s pct), P = %.3f\n",
            paste(sprintf("%.1f", Tq), collapse = " / "),
            paste(names(Tq), collapse = " / "), Pm))

