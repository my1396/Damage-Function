## ========================================================================== ##
## Persistence ratio on the main sample ----------------------------------------
##
## The persistence ratio of 3-2_lag_persistence_ratio.R,
##     rho = [dg/dT | sum_j beta_j] / [dg/dT | beta_0],
## re-estimated on the main sample of 3-12_lag_stabilization_main.R: the full
## sample restricted to the countries observed in at least 75% of the 58 years
## from 1962 to 2019 (112 countries), every lag length L = 1..5 estimated on the
## observations with 10 lags of climate available (1972-2019), so rho varies
## with the lag length only. rho = 1 is a pure growth effect, rho = 0 a pure
## level effect; L = 0 is excluded because rho = 1 there by construction.
##
## Plain distributed lags (as 3-9 and 3-12), so beta_0 is the coefficient block
## of the contemporaneous terms and sum_j beta_j the sum over all blocks. Both
## are linear in the same coefficient vector b, rho = (a_cum' b) / (a_imp' b),
## and the delta method uses the full covariance matrix (as 3-2). AFE (fixest,
## clustered by country) and IFE (corrected estimator, 4 factors, tolerance
## 1e-5); d g / d T at the 50th and 90th percentile temperature of the main
## sample, median precipitation (the points of 3-12). The cumulative effects
## are checked against output/lag_stabilization_main_me.csv.
##
## Usage: Rscript 3-13_persistence_ratio_main.R
## In : output/lag_stabilization_main_me.csv   (check only)
## Out: output/persistence_ratio_main.csv , .txt
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample and evaluation points (from 3-12) ----------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

LAGS   <- 1:5                          # L = 0 gives rho == 1 by construction
ESTS   <- c("AFE", "IFE")
T_PCTS <- c("50%", "90%")              # temperature points, as 3-2
ZCRIT  <- 1.96                         # 95% normal band, as 3-2
stopifnot(all(T_PCTS %in% names(Tq)))

## ========================================================================== ##
## 2. Persistence ratio, L = 1..5 ----------------------------------------------
## ========================================================================== ##
pr_one <- function(est, sp, n) {
    regs  <<- regs_for(sp)
    L     <<- n
    terms <<- c(regs, as.vector(outer(paste0("l", 1:n, "_"), regs, paste0)))
    d <- make_sample(regs)
    f <- if (est == "IFE") run_ife(d) else run_afe(d)
    map_dfr(T_PCTS, function(q) {
        g <- grad_T(Tq[[q]], Pm)
        ## a_imp loads the contemporaneous terms, a_cum every lag
        a_imp <- setNames(numeric(length(terms)), terms)
        a_imp[regs] <- g[regs]
        a_cum <- a_imp
        for (v in regs) a_cum[paste0("l", 1:n, "_", v)] <- g[[v]]
        imp <- sum(a_imp * f$b)
        cum <- sum(a_cum * f$b)
        rho <- cum / imp
        gr  <- a_cum / imp - rho * a_imp / imp
        se  <- sqrt(drop(t(gr) %*% f$vcov %*% gr))
        tibble(spec = sp, estimator = est, L = n, T_pct = q, T_val = Tq[[q]],
               P_val = Pm, impact_b0 = imp, cumulative = cum, ratio = rho,
               se_ratio = se, lo = rho - ZCRIT * se, hi = rho + ZCRIT * se,
               nobs = f$nobs, countries = f$countries,
               years = paste(f$years, collapse = "-"))
    })
}

## slowest models (IFE, many lags) first
jobs <- expand_grid(est = rev(ESTS), sp = SPECS, n = rev(LAGS))
t0 <- Sys.time()
res <- mclapply(seq_len(nrow(jobs)), function(r)
    pr_one(jobs$est[r], jobs$sp[r], jobs$n[r]), mc.cores = 16, mc.preschedule = FALSE)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
ratio <- bind_rows(res) %>%
    arrange(match(spec, SPECS), match(estimator, ESTS), L, T_pct)
cat(sprintf("fitted %d models in %.1f min\n", nrow(jobs),
            as.numeric(Sys.time() - t0, units = "mins")))

## ========================================================================== ##
## 3. Check against 3-12 -------------------------------------------------------
## ========================================================================== ##
## same sample and estimators, so the cumulative effects must reproduce 3-12
chk <- read_csv(file.path(out_dir, "lag_stabilization_main_me.csv"),
                show_col_types = FALSE) %>%
    inner_join(ratio, by = c("estimator", "spec", n = "L", "T_pct"))
dev <- max(abs(chk$dg_dT - chk$cumulative))
cat(sprintf("cumulative vs lag_stabilization_main_me.csv: %d rows, max |diff| = %.1e\n",
            nrow(chk), dev))
stopifnot(nrow(chk) == nrow(ratio), dev < 1e-8)

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(ratio, file.path(out_dir, "persistence_ratio_main.csv"))

## n is a ROW count: the two temperature points of a model share one
## coefficient vector
summ <- ratio %>%
    group_by(spec, estimator) %>%
    summarise(n = n(), mean = mean(ratio), median = median(ratio), sd = sd(ratio),
              min = min(ratio), max = max(ratio), se_mean = mean(se_ratio),
              covers_0 = sum(lo <= 0 & hi >= 0), covers_1 = sum(lo <= 1 & hi >= 1),
              .groups = "drop")

rnd <- function(d) d %>% mutate(across(where(is.double), ~round(.x, 3)))

options(width = 150)                   # one line per row in the .txt
sink(file.path(out_dir, "persistence_ratio_main.txt"))
cat("PERSISTENCE RATIO, MAIN SAMPLE\n")
cat("==============================\n\n")
cat(sprintf("%d countries, %d observations (%s), the same for every L\n",
            ratio$countries[1], ratio$nobs[1], ratio$years[1]))
cat("rho = [dg/dT at sum_j beta_j] / [dg/dT at beta_0]; rho = 1 growth, rho = 0 level\n")
cat(sprintf("dg/dT at P = %.3f and T = %s C (%s pct)\n",
            Pm, paste(sprintf("%.1f", Tq[T_PCTS]), collapse = " / "),
            paste(T_PCTS, collapse = " / ")))
cat(sprintf("delta-method se; lo/hi are rho -/+ %.2f x se_ratio\n\n", ZCRIT))
print(as.data.frame(ratio %>% select(-P_val, -nobs, -countries, -years) %>%
                        mutate(across(where(is.double), ~signif(.x, 4)))),
      row.names = FALSE)
cat("\n--- Summary by specification and estimator (n = rows) ---\n")
print(as.data.frame(rnd(summ)), row.names = FALSE)
sink()
cat(readLines(file.path(out_dir, "persistence_ratio_main.txt")), sep = "\n")
