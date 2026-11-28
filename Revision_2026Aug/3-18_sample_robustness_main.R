## ========================================================================== ##
## Sample robustness of the main fits, L = 0 or 5 ------------------------------
##
## The L = 0 or L = 5 models of the main table (tab_cumulative_main,
## 3-14_main_fits.R) re-estimated on near-balanced panels with other coverage
## thresholds: the countries observed in at least 50%, 67%, 75% (the main
## sample) or 90% of the years of the L = 0 model (58 years, 1962-2019), and
## the full sample (every country with an observation). As in the main sample,
## the countries are selected on the L = 0 model and the model with L lags uses
## every observation with L lags of climate available; the country trend
## columns are rebuilt for each country set (make_sample of
## 3-12_lag_stabilization_main.R), so the samples differ in their countries
## only. IFE (corrected estimator, 4 factors, tolerance 1e-5) and AFE (fixest,
## clustered by country), Interactive and Direct.
##
## Checks: the 75% rows against output/main_fits.rds, and the full-sample rows
## against the unrestricted rows of 3-11 Full (whose IFE grid also keeps the
## years without data, 1961-1966; the estimates agree to ~1e-12).
##
## Usage: Rscript 3-18_sample_robustness_main.R [L]    (L = 0 or 5, default 5)
## In : output/main_fits.rds                      (check only)
##      output/ife_balanced_preview_full_cum.csv  (check only)
## Out: output/sample_robustness_main_L<L>.csv   (cumulative coefficient
##                                                sum_j beta_j of every climate
##                                                term, by sample, estimator and
##                                                spec)
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample (from 3-12) --------------------------------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

args   <- commandArgs(trailingOnly = TRUE)
L_FIT  <- if (length(args) >= 1) as.integer(args[1]) else 5L
stopifnot(L_FIT %in% c(0L, 5L))                    # the lag lengths of main_fits.rds
ESTS   <- c("IFE", "AFE")
SHARES <- c("Full" = 0, "50%" = 0.50, "67%" = 0.67, "75%" = 0.75, "90%" = 0.90)

## countries of each sample, by their share of the years of the L = 0 model
## (share, from 3-12); Full: every country with an observation
sets <- lapply(SHARES, function(s) names(share)[share > 0 & share >= s])
stopifnot(identical(sets[["75%"]], CNTRY))
yrs0 <- range(r0$year[ok0])
cat(sprintf("%s: %d countries\n", names(sets), lengths(sets)), sep = "")

## ========================================================================== ##
## 2. Fit ----------------------------------------------------------------------
## ========================================================================== ##
fit_one <- function(est, sp, smp) {
    CNTRY <<- sets[[smp]]                          # read by make_sample
    regs  <<- regs_for(sp)
    L     <<- L_FIT
    terms <<- c(regs, if (L_FIT > 0) as.vector(outer(paste0("l", 1:L_FIT, "_"), regs, paste0)))
    d <- make_sample(regs, L_FIT)
    f <- if (est == "IFE") run_ife(d) else run_afe(d)
    map_dfr(regs, function(v) {
        w <- as.numeric(names(f$b) %in% c(v, if (L_FIT > 0) paste0("l", 1:L_FIT, "_", v)))
        tibble(sample = smp, min_share = SHARES[[smp]], estimator = est, spec = sp,
               L = L_FIT, term = v, estimate = sum(w * f$b),
               std.error = sqrt(drop(t(w) %*% f$vcov %*% w)),
               nobs = f$nobs, countries = f$countries,
               years = paste(f$years, collapse = "-"))
    })
}

## slowest models (IFE, large samples) first
jobs <- expand_grid(est = ESTS, sp = SPECS, smp = names(SHARES))
t0 <- Sys.time()
res <- mclapply(seq_len(nrow(jobs)), function(r)
    fit_one(jobs$est[r], jobs$sp[r], jobs$smp[r]), mc.cores = 16, mc.preschedule = FALSE)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
cum <- bind_rows(res) %>%
    mutate(p.value   = 2 * pnorm(-abs(estimate / std.error)),
           ref_years = paste(yrs0, collapse = "-"),
           ref_nyear = n_distinct(r0$year[ok0]))
cat(sprintf("fitted %d models in %.1f min\n", nrow(jobs),
            as.numeric(Sys.time() - t0, units = "mins")))

## ========================================================================== ##
## 3. Checks -------------------------------------------------------------------
## ========================================================================== ##
## 75%: the models of 3-14 with the same L
main <- map_dfr(Filter(function(f) f$L == L_FIT, readRDS(file.path(out_dir, "main_fits.rds"))),
                function(f) map_dfr(f$regs, function(v) {
    w <- as.numeric(names(f$b) %in% c(v, if (f$L > 0) paste0("l", 1:f$L, "_", v)))
    tibble(estimator = f$estimator, spec = f$spec, term = v, estimate = sum(w * f$b))
}))
chk <- inner_join(cum %>% filter(sample == "75%"), main,
                  by = c("estimator", "spec", "term"), suffix = c("", "_314"))
dev <- max(abs(chk$estimate - chk$estimate_314))
cat(sprintf("75%% vs main_fits.rds: %d rows, max |diff| = %.1e\n", nrow(chk), dev))
stopifnot(nrow(chk) == sum(cum$sample == "75%"), dev < 1e-8)

## Full: the unrestricted rows of 3-11 Full with the same L
cmp <- read_csv(file.path(out_dir, "ife_balanced_preview_full_cum.csv"),
                show_col_types = FALSE) %>%
    filter(!restricted, window == "All years", L == L_FIT) %>%
    inner_join(cum %>% filter(sample == "Full"),
               by = c("estimator", "spec", "term"), suffix = c("_311", ""))
dev <- max(abs(cmp$estimate - cmp$estimate_311))
cat(sprintf("Full vs 3-11 unrestricted: %d rows, max |diff| = %.1e\n", nrow(cmp), dev))
stopifnot(nrow(cmp) == sum(cum$sample == "Full"), cmp$nobs == cmp$nobs_311, dev < 1e-8)

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
csv_out <- sprintf("sample_robustness_main_L%d.csv", L_FIT)
write_csv(cum, file.path(out_dir, csv_out))
cat("Wrote output/", csv_out, "\n\n", sep = "")
print(as.data.frame(cum %>% distinct(sample, estimator, spec, nobs, countries, years)),
      row.names = FALSE)
