## ========================================================================== ##
## Lag stabilization on the main sample ----------------------------------------
##
## The distributed lag (DL) curves of 3-7_lag_stabilization.R, re-estimated on
## the main sample: the full sample restricted to a near-balanced panel, i.e.
## the countries observed in at least 75% of the 58 years from 1962 to 2019 in
## the L = 0 model (112 countries; as 3-11_ife_balanced_preview.R Full). Every
## lag length n = 0..10 uses the same countries and the same observations:
## those with 10 lags of climate available (common sample), so the curves
## reflect the lag length only. The data have no climate before a country's
## first GDP year, so a late entrant also loses its first 10 years (24
## countries, among them DEU, CAN, ARE, SAU, IRQ).
##
## GDP-weighted cumulative marginal effect of temperature on growth,
##     ME_w(n) = sum_i w_i sum_{k=0}^{n} d g / d T_{t-k} |_(Tbar_i, Pbar_i),
## at each country's 2010-2019 climate, weights = mean GDP 2015-2019 over the
## main-sample countries. AFE (fixest, clustered by country) and IFE (corrected
## estimator, 4 factors, tolerance 1e-5), as in 3-9 and 3-11. The breakpoint
## regression of 3-7 is repeated on the DL curves. Also the cumulative
## d g / d T at the 10th, 50th and 90th percentile temperature of the main
## sample (median precipitation), as in 3_lagged_climate.R.
##
## Usage: Rscript 3-12_lag_stabilization_main.R
## Out: output/lag_stabilization_main.csv , .txt (the csv has the columns of
##      lag_stabilization_common.csv, plus countries and years);
##      output/lag_stabilization_main_me.csv (temperature points)
## ========================================================================== ##

## ========================================================================== ##
## 1. Data and estimators (from 3-9) -------------------------------------------
## ========================================================================== ##
NMAX <- 10
src  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-9_lag5_sample_robustness.R"
ex   <- parse(src, keep.source = TRUE)
stop_line   <- grep("^## 3\\. Impulse", readLines(src))
commandArgs <- function(...) c("Interactive", "1e-5", NMAX)    # lags 1..NMAX of every term
for (e in seq_along(ex)) if (getSrcref(ex[e])[[1]][1] < stop_line) eval(ex[[e]], globalenv())
rm(commandArgs)

MIN_SHARE <- 0.75
SPECS     <- c("Direct", "Interactive")
T_PCT     <- c(.10, .50, .90)                     # temperature evaluation points

## 3-9 keeps only the observations with 5 lags available; restore the outcome
base <- full
raw  <- read_dta("data/GDP_reg_panelData_full_sample.dta") %>%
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

## estimation sample (the same for every n): the main-sample countries and the
## observations with LL lags available (NMAX: the common sample; 3-14 uses
## LL = L); country trend columns rebuilt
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

## ========================================================================== ##
## 3. Distributed lag models, n = 0..NMAX --------------------------------------
## ========================================================================== ##
dl_one <- function(est, sp, n) {
    regs  <<- regs_for(sp)
    L     <<- n
    terms <<- c(regs, if (n > 0) as.vector(outer(paste0("l", 1:n, "_"), regs, paste0)))
    d <- make_sample(regs)
    f <- if (est == "IFE") run_ife(d) else run_afe(d)
    ## cumulative effect for gradient g: same gradient on every lag
    lin <- function(g) {
        w <- setNames(numeric(length(terms)), terms)
        for (v in regs) w[c(v, if (n > 0) paste0("l", 1:n, "_", v))] <- g[[v]]
        c(est = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))
    }
    gw <- lin(g_w)
    list(curve = tibble(method = "DL", estimator = est, spec = sp, n = n, nobs = f$nobs,
                        countries = f$countries, years = paste(f$years, collapse = "-"),
                        me_w = gw[["est"]], se = gw[["se"]]),
         pts = map_dfr(names(Tq), function(q) {
             x <- lin(grad_T(Tq[[q]], Pm))
             tibble(estimator = est, spec = sp, n = n, T_pct = q, T_val = Tq[[q]],
                    P_val = Pm, dg_dT = x[["est"]], se = x[["se"]])
         }))
}

## slowest models (IFE, many lags) first
jobs <- expand_grid(est = c("IFE", "AFE"), sp = SPECS, n = NMAX:0)
t0 <- Sys.time()
res <- mclapply(seq_len(nrow(jobs)), function(r)
    dl_one(jobs$est[r], jobs$sp[r], jobs$n[r]), mc.cores = 16, mc.preschedule = FALSE)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
curves <- map_dfr(res, "curve") %>% arrange(estimator, spec, n)
pts    <- map_dfr(res, "pts") %>% arrange(estimator, spec, T_val, n)
cat(sprintf("fitted %d models in %.1f min\n", nrow(curves),
            as.numeric(Sys.time() - t0, units = "mins")))

## ========================================================================== ##
## 4. Breakpoints (as 3-7) -----------------------------------------------------
## ========================================================================== ##
breakpoint <- function(n, y, grid = seq(0.5, max(n) - 0.5, by = 0.01)) {
    ssr <- vapply(grid, function(p) sum(resid(lm(y ~ n + pmax(n - p, 0)))^2), numeric(1))
    psi <- grid[which.min(ssr)]
    m   <- lm(y ~ n + pmax(n - psi, 0))
    b   <- coef(m); V <- vcov(m)
    post <- b[[2]] + b[[3]]; post_se <- sqrt(V[2, 2] + V[3, 3] + 2 * V[2, 3])
    tibble(psi = psi, slope_pre = b[[2]], slope_post = post, slope_post_se = post_se,
           me_at_psi = predict(m, newdata = data.frame(n = psi)))
}
breaks <- curves %>%
    group_by(estimator, spec) %>%
    group_modify(~ breakpoint(.x$n, .x$me_w)) %>% ungroup()

## ========================================================================== ##
## 5. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(curves, file.path(out_dir, "lag_stabilization_main.csv"))
write_csv(pts,    file.path(out_dir, "lag_stabilization_main_me.csv"))
sink(file.path(out_dir, "lag_stabilization_main.txt"))
cat("LAG STABILIZATION, MAIN SAMPLE\n")
cat("==============================\n\n")
cat(sprintf("%d countries (>= %.0f%% of the years of the L = 0 model); observations with %d lags available for every model\n",
            length(CNTRY), 100 * MIN_SHARE, NMAX))
cat(sprintf("GDP weights: mean GDP 2015-2019 over %d countries; climate 2010-2019\n\n",
            nrow(wmain)))
cat("--- GDP-weighted cumulative marginal effect, pp per degree C (SE) ---\n")
print(as.data.frame(curves %>%
    mutate(cell = sprintf("%+.2f (%.2f)", 100 * me_w, 100 * se)) %>%
    select(n, estimator, spec, cell) %>%
    pivot_wider(names_from = c(estimator, spec), values_from = cell) %>%
    left_join(curves %>% filter(estimator == "IFE", spec == "Interactive") %>%
                  select(n, nobs, years), by = "n")),
    row.names = FALSE)
cat("\n--- Breakpoints: ME_w(n) = a + b n + c (n - psi)_+ , slopes in pp per lag ---\n")
print(as.data.frame(breaks %>%
    mutate(across(c(slope_pre, slope_post, slope_post_se, me_at_psi), ~ 100 * .x)) %>%
    mutate(across(where(is.double), ~ round(.x, 2)))),
    row.names = FALSE)
cat(sprintf("\n--- Cumulative d g / d T at P = %.3f, pp per degree C (SE) ---\n", Pm))
print(as.data.frame(pts %>%
    mutate(T_pt = sprintf("%s (%.1f C)", T_pct, T_val),
           cell = sprintf("%+.2f (%.2f)", 100 * dg_dT, 100 * se)) %>%
    select(T_pt, n, estimator, spec, cell) %>%
    pivot_wider(names_from = c(estimator, spec), values_from = cell)),
    row.names = FALSE)
sink()
cat(readLines(file.path(out_dir, "lag_stabilization_main.txt")), sep = "\n")
