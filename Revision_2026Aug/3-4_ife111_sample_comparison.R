## ========================================================================== ##
## IFE (1,1,1): stationary sample vs full sample -------------------------------
##
## Interactive specification with one lag of every climate block,
## (L_T, L_P, L_I) = (1, 1, 1), estimated by IFE (Bai 2009, 4 factors) in
## Bewley form, so the level-term coefficients are the cumulative effects
##     c_0 = beta_0 + beta_1
## and the first-difference coefficients give the lag split
##     beta_0 = c_0 + c_1   (impact),     beta_1 = -c_1   (one-year lag).
##
## Samples
##   Stationary        122 countries (GDP_reg_panelData_V2.csv), every obs
##                     with one lag available
##   Stationary, 1970+ same countries, the common sample of 3-3_lag_selection.R
##                     (8 lags available) -- links to the AIC/BIC results
##   Full              170 countries (GDP_reg_panelData_full_sample.dta); the
##                     48 extra countries are mostly transition economies that
##                     enter in the 1990s
## On the 122 common countries the two data files are identical.
##
## dg/dT is evaluated at the SAME points in every sample: T at the 10/50/90th
## percentile and median P of the stationary estimation sample.
##
## Factors orthogonal to trends (TREND_ORTHO = TRUE). A factor f_t in
## span(1, t, t^2) times country loadings IS a set of country quadratic trends,
## which X already contains, so without a restriction trends and factors are not
## separately identified: the fit is flat along that direction and, with missing
## cells, the EM step drifts along it (the leading factor became ~55% quadratic
## trend in the stationary sample). The factor step therefore takes principal
## components of the residual matrix after projecting each country's series off
## (1, t, t^2), i.e. factors are the common shocks net of trends:
##     min ||W - Lambda F'||^2  s.t.  F' tau = 0,  tau = [1, t, t^2]
## solved by PCA of W M_tau, M_tau = I - tau (tau'tau)^{-1} tau'.
##
## Out: output/ife111_sample_comparison_coefs.csv , _me.csv , .txt
## ========================================================================== ##

suppressMessages(library(tidyverse))
library(haven)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")

NFAC        <- 4
IFE_TOL     <- 1e-5    # same as 3-3_lag_selection.R
IFE_MAXIT   <- 10000
TREND_ORTHO <- TRUE    # factors orthogonal to (1, t, t^2); see header
LMAX_COMMON <- 8     # lag depth defining the 1970+ common sample

blk_T <- c("tmp", "tmp2")
blk_P <- c("pre", "pre2")
blk_I <- c("tmp_pre", "tmp2_pre", "pre2_tmp", "tmp2_pre2")
level <- c(blk_T, blk_P, blk_I)
diffs <- paste0("d1_", level)
regs  <- c(level, diffs)

## ========================================================================== ##
## 1. Data ---------------------------------------------------------------------
## ========================================================================== ##
prep_panel <- function(d) {
    d <- d %>%
        select(iso, year, logD_gdp, tmp, pre) %>%
        arrange(iso, year) %>%
        mutate(tmp2 = tmp^2, pre2 = pre^2,
               tmp_pre = tmp*pre, tmp2_pre = tmp^2*pre,
               pre2_tmp = pre^2*tmp, tmp2_pre2 = tmp^2*pre^2)
    n_iso <- n_distinct(d$iso); n_year <- n_distinct(d$year)
    stopifnot(nrow(d) == n_iso * n_year)

    ## d<j>_<v> = x_{t-j+1} - x_{t-j}; d1 enters the model, d8 marks the common sample
    d <- d %>% group_by(iso)
    for (v in level) {
        d <- d %>% mutate("d1_{v}" := .data[[v]] - dplyr::lag(.data[[v]], 1),
                          "d{LMAX_COMMON}_{v}" :=
                              dplyr::lag(.data[[v]], LMAX_COMMON - 1) -
                              dplyr::lag(.data[[v]], LMAX_COMMON))
    }
    d <- ungroup(d)

    ttrend  <- diag(n_iso) %x% matrix(1:n_year, ncol = 1)
    ttrend2 <- diag(n_iso) %x% matrix((1:n_year)^2, ncol = 1)
    colnames(ttrend)  <- paste("T1", 1:n_iso, sep = "_")
    colnames(ttrend2) <- paste("T2", 1:n_iso, sep = "_")
    bind_cols(d, as_tibble(ttrend), as_tibble(ttrend2))
}

stat <- read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE) %>%
    prep_panel()
full <- read_dta("data/GDP_reg_panelData_full_sample.dta") %>%
    mutate(iso = as.character(iso)) %>%
    filter(iso != "KIR") %>%                    # as in S1_dynamic_lagged_y.do
    rename(logD_gdp = logd_gdp) %>%
    prep_panel()

## 1970+ common sample: drop obs without LMAX_COMMON lags
stat_common <- stat
lag_ok <- complete.cases(stat_common[, paste0("d", LMAX_COMMON, "_", level)])
stat_common$logD_gdp[!lag_ok] <- NA

samples <- list("Stationary"        = stat,
                "Stationary, 1970+" = stat_common,
                "Full"              = full)

## ========================================================================== ##
## 2. IFE estimator ------------------------------------------------------------
## ========================================================================== ##
## as in 3-3_lag_selection.R (with the corrected missing-cell imputation), plus
## the trend-orthogonal factor step; returns the coefficients and sandwich
## covariance of the climate regressors
run_ife <- function(dat, regs, nfac = NFAC, tol = IFE_TOL, maxit = IFE_MAXIT,
                    trend_ortho = TREND_ORTHO) {
    ## drop years with no usable observation (1961-62; 1961-69 in the 1970+
    ## sample): their factor values never touch the data and only add a free
    ## direction to the factor step. Trends span the same space on the
    ## remaining (contiguous) years.
    yr_keep <- dat$year[complete.cases(dat[, c("logD_gdp", regs)])]
    dat <- dat[dat$year %in% unique(yr_keep), ]
    extra <- grep("^T[12]_", names(dat), value = TRUE)
    n <- n_distinct(dat$iso); t <- n_distinct(dat$year)

    M <- as.matrix(dat[, c("logD_gdp", regs, extra)])
    bad <- rowSums(is.na(M)) > 0
    M[bad, ] <- NA
    ok <- !bad; obs <- sum(ok)
    iso_i <- rep(1:n, each = t); year_i <- rep(1:t, times = n)
    tpcs <- as.vector(rowsum(as.numeric(ok), iso_i))

    ## countries with no usable obs contribute nothing; keep them out of the
    ## country means (0/0) by giving them a zero weight
    M0 <- M; M0[bad, ] <- 0
    mean_i <- rowsum(M0, iso_i)  / pmax(as.vector(rowsum(as.numeric(ok), iso_i)), 1)
    mean_t <- rowsum(M0, year_i) / pmax(as.vector(rowsum(as.numeric(ok), year_i)), 1)
    mean_g <- colSums(M0) / obs
    A <- M - mean_i[iso_i, , drop = FALSE] - mean_t[year_i, , drop = FALSE] +
        matrix(mean_g, nrow = nrow(M), ncol = ncol(M), byrow = TRUE)

    XData <- A[, -1, drop = FALSE]; XData[is.na(XData)] <- 0
    YData <- A[,  1];               YData[is.na(YData)] <- 0
    k <- ncol(XData)

    ## time-domain projection off (1, t, t^2) over the estimation years
    Qtau <- qr.Q(qr(cbind(1, 1:t, (1:t)^2)))
    Mtau <- if (trend_ortho) diag(t) - tcrossprod(Qtau) else diag(t)

    Bai1 <- solve(crossprod(XData))
    Bai2 <- Bai1 %*% crossprod(XData, YData)
    resid  <- YData - XData %*% Bai2
    resid0 <- t(matrix(resid, nrow = t))
    eiv    <- eigen(crossprod(resid0 %*% Mtau) / obs)
    Fmat   <- sqrt(t) * eiv$vectors[, 1:nfac]
    Lambda <- t((t(Fmat) %*% t(resid0)) / t)
    LFact  <- as.vector(Fmat %*% t(Lambda))

    it <- 0
    repeat {
        bit <- Bai2
        YData0 <- YData - LFact; YData0[bad] <- 0
        Bai2   <- Bai1 %*% crossprod(XData, YData0)
        resid  <- YData - XData %*% Bai2
        resid1 <- t(matrix(resid, nrow = t))
        resid1[resid0 == 0] <- t(matrix(LFact, nrow = t))[resid0 == 0]
        eiv    <- eigen(crossprod(resid1 %*% Mtau) / obs)
        Fmat   <- sqrt(t) * eiv$vectors[, 1:nfac]
        Lambda <- t((t(Fmat) %*% t(resid1)) / t)
        LFact  <- as.vector(Fmat %*% t(Lambda))
        it <- it + 1
        if (sqrt(sum((Bai2 - bit)^2)) <= tol || it >= maxit) break
    }
    if (it >= maxit) warning(sprintf("IFE hit maxit (k = %d)", k))

    mfh <- diag(t) - tcrossprod(Fmat) / t
    Aall <- A; Aall[is.na(Aall)] <- 0
    xpcar <- array(Aall[, -1, drop = FALSE], dim = c(t, n, k))
    for (j in seq_len(k)) xpcar[, , j] <- mfh %*% xpcar[, , j]
    aik <- Lambda %*% solve(crossprod(Lambda) / n) %*% t(Lambda)
    for (j in seq_len(k)) xpcar[, , j] <- xpcar[, , j] - (xpcar[, , j] %*% aik) / n
    ZData <- matrix(xpcar, nrow = n * t, ncol = k); ZData[bad, ] <- 0
    rm(xpcar, aik)

    insm <- array(0, dim = c(k, k, n))
    for (i in seq_len(n)) {
        idx <- ((i - 1) * t + 1):(i * t)
        insm[, , i] <- crossprod(ZData[idx, , drop = FALSE])
    }
    d0 <- apply(insm, c(1, 2), sum) / obs
    residf <- as.vector(YData - XData %*% Bai2 - LFact); residf[bad] <- 0
    eps2 <- vapply(seq_len(n), function(i) {
        idx <- ((i - 1) * t + 1):(i * t); sum(residf[idx]^2) }, numeric(1)) /
        pmax(tpcs, 1)
    d1 <- matrix(0, k, k)
    for (i in seq_len(n)) d1 <- d1 + insm[, , i] * eps2[i]
    d1 <- d1 / obs
    d0i <- solve(d0)
    Vfull <- d0i %*% d1 %*% d0i / obs
    dimnames(Vfull) <- list(c(regs, extra), c(regs, extra))

    yrs <- dat$year[ok]
    list(b = setNames(as.vector(Bai2)[seq_along(regs)], regs),
         vcov = Vfull[regs, regs], iters = it, nobs = obs,
         n_iso = n_distinct(dat$iso[ok]), years = range(yrs))
}

## ========================================================================== ##
## 3. Estimate -----------------------------------------------------------------
## ========================================================================== ##
fits <- imap(samples, function(d, nm) {
    t0 <- Sys.time()
    f <- run_ife(d, regs)
    cat(sprintf("  %-18s %4d obs  %3d countries  %d-%d  %5d iters  %.0fs\n",
                nm, f$nobs, f$n_iso, f$years[1], f$years[2], f$iters,
                as.numeric(Sys.time() - t0, units = "secs")))
    f
})

## ---- coefficients: cumulative c0, impact c0 + c1, lag -c1 --------------------
lin_comb <- function(f, w) {
    est <- sum(w * f$b); se <- sqrt(as.numeric(t(w) %*% f$vcov %*% w))
    c(est = est, se = se)
}
unit <- function(nm) setNames(as.numeric(regs == nm), regs)

coefs <- imap_dfr(fits, function(f, nm) {
    map_dfr(level, function(v) {
        parts <- list(cumulative = unit(v),
                      impact     = unit(v) + unit(paste0("d1_", v)),
                      lag1       = -unit(paste0("d1_", v)))
        imap_dfr(parts, function(w, what) {
            r <- lin_comb(f, w)
            tibble(sample = nm, term = v, effect = what,
                   estimate = r[["est"]], std.error = r[["se"]],
                   p.value = 2*pnorm(-abs(r[["est"]] / r[["se"]])))
        })
    })
})

## ---- dg/dT at common evaluation points ----------------------------------------
est_rows <- !is.na(stat$logD_gdp) & complete.cases(stat[, regs])
Tq <- quantile(stat$tmp[est_rows], c(.10, .50, .90))
Pm <- median(stat$pre[est_rows])

grad_T <- function(Tv, Pv) c(1, 2*Tv, 0, 0, Pv, 2*Tv*Pv, Pv^2, 2*Tv*Pv^2)

me <- imap_dfr(fits, function(f, nm) {
    map_dfr(names(Tq), function(q) {
        g <- setNames(grad_T(Tq[[q]], Pm), level)
        w_cum <- setNames(numeric(length(regs)), regs); w_cum[level] <- g
        w_imp <- w_cum; w_imp[paste0("d1_", level)] <- g
        cum <- lin_comb(f, w_cum); imp <- lin_comb(f, w_imp)
        tibble(sample = nm, T_pct = q, T_val = Tq[[q]], P_val = Pm,
               impact = imp[["est"]], impact_se = imp[["se"]],
               cumulative = cum[["est"]], cumulative_se = cum[["se"]],
               cum_p = 2*pnorm(-abs(cum[["est"]] / cum[["se"]])),
               ratio = cum[["est"]] / imp[["est"]])
    })
})

info <- imap_dfr(fits, function(f, nm)
    tibble(sample = nm, nobs = f$nobs, countries = f$n_iso,
           first_year = f$years[1], last_year = f$years[2], iters = f$iters))

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(coefs, file.path(out_dir, "ife111_sample_comparison_coefs.csv"))
write_csv(me,    file.path(out_dir, "ife111_sample_comparison_me.csv"))

wide_coefs <- coefs %>%
    mutate(cell = sprintf("%9.5f (%.5f)", estimate, std.error)) %>%
    select(term, effect, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell) %>%
    arrange(factor(effect, c("cumulative", "impact", "lag1")),
            factor(term, level))

sink(file.path(out_dir, "ife111_sample_comparison.txt"))
cat("IFE (L_T, L_P, L_I) = (1, 1, 1), Interactive: stationary vs full sample\n")
cat("======================================================================\n\n")
print(as.data.frame(info), row.names = FALSE)
cat(sprintf("\n--- dg/dT at median P = %.3f (stationary sample), T at its 10/50/90th pct ---\n",
            Pm))
cat("    impact = beta_0, cumulative = beta_0 + beta_1, ratio = cumulative / impact\n\n")
print(as.data.frame(me %>% mutate(across(where(is.double), ~signif(.x, 4)))),
      row.names = FALSE)
cat("\n\n--- Coefficients: estimate (se) ---\n\n")
print(as.data.frame(wide_coefs), row.names = FALSE)
sink()

print(as.data.frame(info), row.names = FALSE)
print(as.data.frame(me), row.names = FALSE)
cat("\nWritten to output/ife111_sample_comparison_*.csv and .txt\n")
