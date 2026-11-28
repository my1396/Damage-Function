## ========================================================================== ##
## Main-sample fits, L = 0 and L = 5 -------------------------------------------
##
## The models of the main estimation table (tab_cumulative_main, from
## 3-11_ife_balanced_preview.R Full): the full sample restricted to the main
## sample of 3-12_lag_stabilization_main.R, the countries observed in at least
## 75% of the 58 years from 1962 to 2019 (112 countries), with every
## observation that has L lags of climate available (all years), for L = 0 and
## L = 5. AFE (fixest, clustered by country) and IFE (corrected estimator, 4
## factors, tolerance 1e-5), Interactive and Direct. 3-11 keeps only the
## cumulative coefficients; this keeps every lag with the covariance matrix,
## for the projections (8_plot_global_path.R). The cumulative coefficients are
## checked against output/ife_balanced_preview_full_cum.csv.
##
## Usage: Rscript 3-14_main_fits.R
## In : output/ife_balanced_preview_full_cum.csv   (check only)
## Out: output/main_fits.rds                (b, vcov, sample, k and SSR of each
##                                           model)
##      output/main_coefficients_long.csv   (beta_0..beta_L and their sum, in
##                                           the format of lag_coefficients_long.csv)
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample (from 3-12) --------------------------------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

LAGS <- c(0, 5)
ESTS <- c("AFE", "IFE")

## ========================================================================== ##
## 2. Fit ----------------------------------------------------------------------
## ========================================================================== ##
fit_one <- function(est, sp, n) {
    regs  <<- regs_for(sp)
    L     <<- n
    terms <<- c(regs, if (n > 0) as.vector(outer(paste0("l", 1:n, "_"), regs, paste0)))
    d <- make_sample(regs, n)
    f <- if (est == "IFE") run_ife(d) else run_afe(d)
    list(spec = sp, estimator = est, L = n, regs = regs, b = f$b, vcov = f$vcov,
         nobs = f$nobs, countries = f$countries, years = f$years,
         k = length(terms), ssr = sum(f$resid^2, na.rm = TRUE))   # for the AIC (4-4)
}

## slowest models (IFE, L = 5) first
jobs <- expand_grid(est = rev(ESTS), sp = SPECS, n = rev(LAGS))
t0 <- Sys.time()
fits <- mclapply(seq_len(nrow(jobs)), function(r)
    fit_one(jobs$est[r], jobs$sp[r], jobs$n[r]), mc.cores = 16, mc.preschedule = FALSE)
stopifnot(!vapply(fits, inherits, logical(1), "try-error"))
names(fits) <- sprintf("%s | L=%d | %s", jobs$sp, jobs$n, jobs$est)
cat(sprintf("fitted %d models in %.1f min\n", nrow(jobs),
            as.numeric(Sys.time() - t0, units = "mins")))

## beta_0..beta_L of every climate term, and their sum (the cumulative effect)
coef_long <- map_dfr(fits, function(f) {
    se   <- sqrt(diag(f$vcov))
    lags <- map_dfr(0:f$L, function(j) {
        nm <- if (j == 0) f$regs else paste0("l", j, "_", f$regs)
        tibble(variable = f$regs, coef = paste0("b", j),
               estimate = unname(f$b[nm]), std.error = unname(se[nm]))
    })
    sums <- map_dfr(f$regs, function(v) {
        w <- as.numeric(names(f$b) %in% c(v, if (f$L > 0) paste0("l", 1:f$L, "_", v)))
        tibble(variable = v, coef = "sum", estimate = sum(w * f$b),
               std.error = sqrt(drop(t(w) %*% f$vcov %*% w)))
    })
    bind_rows(sums, lags) %>%
        mutate(p.value = 2 * pnorm(-abs(estimate / std.error)),
               spec = f$spec, L = f$L, estimator = f$estimator)
})

## ========================================================================== ##
## 3. Check against 3-11 -------------------------------------------------------
## ========================================================================== ##
## the main-sample rows of 3-11 Full: restricted, all years, countries of L = 0
chk <- read_csv(file.path(out_dir, "ife_balanced_preview_full_cum.csv"),
                show_col_types = FALSE) %>%
    filter(restricted, window == "All years", ref_L == 0, L %in% LAGS) %>%
    inner_join(coef_long %>% filter(coef == "sum"),
               by = c("spec", "estimator", "L", term = "variable"),
               suffix = c("_311", ""))
dev    <- max(abs(chk$estimate_311 - chk$estimate))
dev_se <- max(abs(chk$std.error_311 - chk$std.error))
cat(sprintf("cumulative vs ife_balanced_preview_full_cum.csv: %d rows, max |diff| = %.1e (se %.1e)\n",
            nrow(chk), dev, dev_se))
stopifnot(nrow(chk) == sum(coef_long$coef == "sum"), dev < 1e-8, dev_se < 1e-8)

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
saveRDS(fits, file.path(out_dir, "main_fits.rds"))
write_csv(coef_long, file.path(out_dir, "main_coefficients_long.csv"))
cat("Wrote output/main_fits.rds and output/main_coefficients_long.csv\n\n")
print(as.data.frame(map_dfr(fits, ~ tibble(spec = .x$spec, estimator = .x$estimator,
                                           L = .x$L, nobs = .x$nobs,
                                           countries = .x$countries,
                                           years = paste(.x$years, collapse = "-")))),
      row.names = FALSE)
