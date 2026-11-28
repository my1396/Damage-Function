## ========================================================================== ##
## Lag stabilization on the main sample ----------------------------------------
##
## Distributed lag (DL) models with n = 0..10 lags of every climate term,
## estimated on the main near-balanced sample: the 112 countries observed in
## at least 75% of the 58 years from 1962 to 2019 in the L = 0 model. Every lag
## length uses the same countries and the same observations, those with 10
## lags of climate available (common sample), so the curves reflect the lag
## length only. 
##
## GDP-weighted cumulative marginal effect of temperature on growth,
##     ME_w(n) = sum_i w_i sum_{k=0}^{n} d g / d T_{t-k} |_(Tbar_i, Pbar_i),
## at each country's 2010-2019 climate, weights = mean GDP 2015-2019 over the
## main-sample countries; and the cumulative d g / d T at the 10th, 50th and
## 90th percentile temperature of the main sample (median precipitation). AFE
## (fixest, clustered by country) and IFE (4 factors, tolerance 1e-5). A
## breakpoint regression on the DL curves locates where they flatten.
##
## Fig 1 of the paper (04_fig_lag_marginal_effect.R) plots these curves; the
## persistence ratio (06) and the lag selection (05) check against them.
##
## Usage: Rscript code/03_lag_stabilization.R
## Out: output/lag_stabilization_main.csv , .txt   (GDP-weighted curves)
##      output/lag_stabilization_main_me.csv        (temperature points)
## ========================================================================== ##

source("../src/_setup.R")
source(file.path(root_dir, "code", "_main_sample.R"))

## ========================================================================== ##
## 1. Distributed lag models, n = 0..NMAX --------------------------------------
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
## 2. Breakpoints --------------------------------------------------------------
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
## 3. Export -------------------------------------------------------------------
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
