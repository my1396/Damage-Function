## ========================================================================== ##
## Lag-length selection by AIC / BIC, separate lag per climate variable --------
##
## Distributed-lag model with a block-specific lag length
##
##   y_t = sum_{j=0}^{L_T} b_Tj' T_{t-j} + sum_{j=0}^{L_P} b_Pj' P_{t-j} + ...
##
##   T-block = (tmp, tmp2)      P-block = (pre, pre2)
##   interaction block (Interactive spec only) gets its own lag L_I
##
## Lags are chosen per climate VARIABLE, not per regressor: tmp and tmp2 are one
## quadratic temperature response, and giving them different lags would make the
## shape of the response change arbitrarily across horizons. The interaction
## terms enter both dg/dT and dg/dP; three rules set their lag L_I:
##   "max"  (default)  L_I = max(L_T, L_P): neither marginal response truncated
##   "min"             L_I = min(L_T, L_P): L_T = 0 means no lagged T anywhere
##   "free"            L_I in 0..min(L_T, L_P), selected jointly with (L_T, L_P)
##
## (L_T, L_P) is searched jointly on the grid 0..LMAX x 0..LMAX. Every model is
## estimated on the SAME sample (the one available at L = LMAX for all blocks);
## otherwise longer lags drop early years and the IC are not comparable.
##
##   AIC = n log(SSR/n) + 2 k        BIC = n log(SSR/n) + k log(n)
##
## k counts the climate coefficients only: FE, trends and (IFE) factors are the
## same in every model and cancel from the comparison. n = N*T obs in the common
## sample. The Bewley reparameterisation leaves SSR unchanged, so the selected
## model's level-term coefficients are again the cumulative effects.
##
## The fits are independent and run in parallel (NCORE forks), largest designs
## first. IFE fits record their iteration count; 'converged' is FALSE when one
## stopped at IFE_MAXIT.
##
## Out: output/lag_selection_<est>_ic.csv , _best.csv , _cumulative_me.csv , .txt
##      (<est> = AFE, IFE or AFE_IFE, plus suffix _intmin / _intfree by rule)
## ========================================================================== ##

library(plyr)
suppressMessages(library(tidyverse))
library(plm); library(lmtest); library(sandwich)
library(parallel)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

NFAC      <- 4
IFE_TOL   <- 1e-5    # tighter than 3_lagged_climate.R: SSR must be comparable across models
IFE_MAXIT <- 10000
LMAX      <- 10
LGRID     <- 0:LMAX
NCORE     <- 16

## estimators and interaction-lag rule, e.g.  Rscript 3-3_lag_selection.R AFE free
args       <- commandArgs(trailingOnly = TRUE)
stopifnot(all(args %in% c("AFE", "IFE", "max", "min", "free")))
ESTIMATORS <- intersect(c("AFE", "IFE"), args)
if (length(ESTIMATORS) == 0) ESTIMATORS <- c("AFE", "IFE")
INT_RULE   <- intersect(c("max", "min", "free"), args)
stopifnot(length(INT_RULE) <= 1)
if (length(INT_RULE) == 0) INT_RULE <- "max"
out_tag <- paste0("lag_selection_", paste(ESTIMATORS, collapse = "_"),
                  if (INT_RULE != "max") paste0("_int", INT_RULE) else "")

## ========================================================================== ##
## 1. Data and full lag design -------------------------------------------------
## ========================================================================== ##
Pdata <- read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE) %>%
    arrange(iso, year) %>%
    mutate(tmp2 = tmp^2, pre2 = pre^2,
           tmp_pre = tmp*pre, tmp2_pre = tmp^2*pre,
           pre2_tmp = pre^2*tmp, tmp2_pre2 = tmp^2*pre^2)

n_iso <- n_distinct(Pdata$iso); n_year <- n_distinct(Pdata$year)
stopifnot(nrow(Pdata) == n_iso * n_year)

ttrend  <- diag(n_iso) %x% matrix(1:n_year, ncol = 1)
ttrend2 <- diag(n_iso) %x% matrix((1:n_year)^2, ncol = 1)
colnames(ttrend)  <- paste("T1", 1:n_iso, sep = "_")
colnames(ttrend2) <- paste("T2", 1:n_iso, sep = "_")
Pdata <- bind_cols(Pdata, as_tibble(ttrend), as_tibble(ttrend2))
extra <- c(colnames(ttrend), colnames(ttrend2))

blk_T <- c("tmp", "tmp2")
blk_P <- c("pre", "pre2")
blk_I <- c("tmp_pre", "tmp2_pre", "pre2_tmp", "tmp2_pre2")
specs <- list(Direct = c(blk_T, blk_P), Interactive = c(blk_T, blk_P, blk_I))

## Bewley difference terms d<j>_<var> = dx_{t-j+1}, j = 1..LMAX, for every var
Pdata <- Pdata %>% group_by(iso)
for (v in specs$Interactive) {
    Pdata <- Pdata %>% mutate("d1_{v}" := .data[[v]] - dplyr::lag(.data[[v]], 1))
    for (j in 2:LMAX) {
        Pdata <- Pdata %>%
            mutate("d{j}_{v}" := dplyr::lag(.data[[paste0("d1_", v)]], j - 1))
    }
}
Pdata <- ungroup(Pdata)

## common estimation sample: everything observed at the longest lag
all_cols <- c("logD_gdp", specs$Interactive,
              paste0("d", LMAX, "_", specs$Interactive))
in_sample <- complete.cases(Pdata[, all_cols])
Pdata$logD_gdp[!in_sample] <- NA
cat(sprintf("Common sample: %d obs, %d countries, years %d-%d\n",
            sum(in_sample), n_distinct(Pdata$iso[in_sample]),
            min(Pdata$year[in_sample]), max(Pdata$year[in_sample])))

## interaction lags admissible under INT_RULE (NA: spec has no interactions)
int_lags <- function(spec, LT, LP) {
    if (spec == "Direct") return(NA_integer_)
    switch(INT_RULE, max = max(LT, LP), min = min(LT, LP), free = 0:min(LT, LP))
}

## regressor list for a given (L_T, L_P, L_I)
design_regs <- function(regs, LT, LP, LI) {
    lagfor <- c(setNames(rep(LT, length(blk_T)), blk_T),
                setNames(rep(LP, length(blk_P)), blk_P),
                setNames(rep(LI, length(blk_I)), blk_I))
    diffs <- unlist(lapply(regs, function(v) {
        if (lagfor[[v]] == 0) character(0) else paste0("d", 1:lagfor[[v]], "_", v)
    }))
    c(regs, diffs)
}

## ========================================================================== ##
## 2. Estimators ---------------------------------------------------------------
## ========================================================================== ##
## same estimators as 3_lagged_climate.R, additionally returning SSR and nobs;
## the IFE sandwich variance is only computed when se = TRUE (selected models)
run_afe <- function(dat, regs, level) {
    f <- as.formula(paste("logD_gdp ~", paste(c(regs, extra), collapse = " + ")))
    m <- plm(f, data = dat, index = c("iso", "year"),
             effect = "twoways", model = "within")
    V  <- vcovHC(m, type = "HC0", cluster = "group")
    list(b = coef(m)[level], vcov = V[level, level, drop = FALSE],
         ssr = sum(residuals(m)^2), nobs = nobs(m))
}

run_ife <- function(dat, regs, level, se = FALSE,
                    nfac = NFAC, tol = IFE_TOL, maxit = IFE_MAXIT) {
    n <- n_distinct(dat$iso); t <- n_distinct(dat$year)

    M <- as.matrix(dat[, c("logD_gdp", regs, extra)])
    bad <- rowSums(is.na(M)) > 0
    M[bad, ] <- NA
    ok <- !bad; obs <- sum(ok)
    iso_i <- rep(1:n, each = t); year_i <- rep(1:t, times = n)
    tpcs <- as.vector(rowsum(as.numeric(ok), iso_i))

    M0 <- M; M0[bad, ] <- 0
    mean_i <- rowsum(M0, iso_i)  / as.vector(rowsum(as.numeric(ok), iso_i))
    mean_t <- rowsum(M0, year_i) / as.vector(rowsum(as.numeric(ok), year_i))
    mean_g <- colSums(M0) / obs
    A <- M - mean_i[iso_i, , drop = FALSE] - mean_t[year_i, , drop = FALSE] +
        matrix(mean_g, nrow = nrow(M), ncol = ncol(M), byrow = TRUE)

    XData <- A[, -1, drop = FALSE]; XData[is.na(XData)] <- 0
    YData <- A[,  1];               YData[is.na(YData)] <- 0
    k <- ncol(XData)

    Bai1 <- solve(crossprod(XData))
    Bai2 <- Bai1 %*% crossprod(XData, YData)
    resid  <- YData - XData %*% Bai2
    resid0 <- t(matrix(resid, nrow = t))
    eiv    <- eigen(crossprod(resid0) / obs)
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
        eiv    <- eigen(crossprod(resid1) / obs)
        Fmat   <- sqrt(t) * eiv$vectors[, 1:nfac]
        Lambda <- t((t(Fmat) %*% t(resid1)) / t)
        LFact  <- as.vector(Fmat %*% t(Lambda))
        it <- it + 1
        if (sqrt(sum((Bai2 - bit)^2)) <= tol || it >= maxit) break
    }
    if (it >= maxit) warning(sprintf("IFE hit maxit (k = %d)", k))

    residf <- as.vector(YData - XData %*% Bai2 - LFact); residf[bad] <- 0
    b <- setNames(as.vector(Bai2)[seq_along(regs)], regs)[level]
    out <- list(b = b, vcov = NULL, ssr = sum(residf^2), nobs = obs, iters = it)
    if (!se) return(out)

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
    eps2 <- vapply(seq_len(n), function(i) {
        idx <- ((i - 1) * t + 1):(i * t); sum(residf[idx]^2) }, numeric(1)) / tpcs
    d1 <- matrix(0, k, k)
    for (i in seq_len(n)) d1 <- d1 + insm[, , i] * eps2[i]
    d1 <- d1 / obs
    d0i <- solve(d0)
    Vfull <- d0i %*% d1 %*% d0i / obs
    dimnames(Vfull) <- list(c(regs, extra), c(regs, extra))
    out$vcov <- Vfull[level, level, drop = FALSE]
    out
}

## ========================================================================== ##
## 3. IC grid over (L_T, L_P, L_I) ---------------------------------------------
## ========================================================================== ##
grid <- expand_grid(spec = names(specs), estimator = ESTIMATORS,
                    L_T = LGRID, L_P = LGRID) %>%
    mutate(L_I = pmap(list(spec, L_T, L_P), int_lags)) %>%
    unnest(L_I)

fit_ic <- function(spec, estimator, L_T, L_P, L_I) {
    regs    <- specs[[spec]]
    allregs <- design_regs(regs, L_T, L_P, L_I)
    fit <- if (estimator == "AFE") run_afe(Pdata, allregs, regs)
           else run_ife(Pdata, allregs, regs)
    cat(sprintf("  %-11s %s  L_T=%d L_P=%d L_I=%s  k=%2d  SSR=%.5f\n",
                spec, estimator, L_T, L_P, L_I, length(allregs), fit$ssr))
    n <- fit$nobs; k <- length(allregs)
    iters <- if (is.null(fit$iters)) NA_real_ else fit$iters
    tibble(spec = spec, estimator = estimator, L_T = L_T, L_P = L_P, L_I = L_I,
           k = k, nobs = n, ssr = fit$ssr,
           AIC = n * log(fit$ssr / n) + 2 * k,
           BIC = n * log(fit$ssr / n) + k * log(n),
           iters = iters, converged = is.na(iters) | iters < IFE_MAXIT)
}

## largest designs first, so the slowest IFE fits do not start last
jobs <- grid %>%
    mutate(k = pmap_int(list(spec, L_T, L_P, L_I), function(sp, a, b, c)
        length(design_regs(specs[[sp]], a, b, c)))) %>%
    arrange(desc(k))
t0 <- Sys.time()
res <- mclapply(seq_len(nrow(jobs)), function(r)
    with(jobs[r, ], fit_ic(spec, estimator, L_T, L_P, L_I)),
    mc.cores = NCORE, mc.preschedule = FALSE)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
ic <- bind_rows(res) %>% arrange(spec, estimator, L_T, L_P, L_I)
cat(sprintf("fitted %d models in %.1f min; %d IFE fits stopped at IFE_MAXIT\n",
            nrow(ic), as.numeric(Sys.time() - t0, units = "mins"), sum(!ic$converged)))
stopifnot(n_distinct(ic$nobs) == 1)   # common sample across all models

ic <- ic %>%
    group_by(spec, estimator) %>%
    mutate(dAIC = AIC - min(AIC), dBIC = BIC - min(BIC)) %>%
    ungroup()

## optimum over the full grid (0..LMAX), over L_T, L_P >= 1, and (free rule)
## additionally over L_I >= 1
pick <- function(d, crit, lmin, imin = 0) {
    d %>% filter(L_T >= lmin, L_P >= lmin, is.na(L_I) | L_I >= imin) %>%
        group_by(spec, estimator) %>% slice_min(.data[[crit]], n = 1) %>%
        ungroup() %>%
        transmute(spec, estimator, criterion = crit,
                  grid = sprintf("%d..%d%s", lmin, LMAX,
                                 if (imin > 0) ", L_I>=1" else ""),
                  L_T, L_P, L_I, k,
                  IC = .data[[crit]], dIC = .data[[paste0("d", crit)]])
}
best <- bind_rows(pick(ic, "AIC", 0), pick(ic, "BIC", 0),
                  pick(ic, "AIC", 1), pick(ic, "BIC", 1))
if (INT_RULE == "free") {
    best <- bind_rows(best, pick(filter(ic, spec == "Interactive"), "AIC", 1, 1),
                      pick(filter(ic, spec == "Interactive"), "BIC", 1, 1))
}
best <- arrange(best, spec, estimator, grid, criterion)

## ========================================================================== ##
## 4. Cumulative marginal effects at the selected lags -------------------------
## ========================================================================== ##
Tq <- quantile(Pdata$tmp[in_sample], c(.10, .50, .90))
Pm <- median(Pdata$pre[in_sample])

grad_T <- function(Tv, Pv, interactive) {
    g <- c(1, 2*Tv, 0, 0)
    if (interactive) g <- c(g, Pv, 2*Tv*Pv, Pv^2, 2*Tv*Pv^2)
    g
}

## selected models plus the all-0 and all-LMAX references
sel <- best %>% filter(grid == sprintf("0..%d", LMAX)) %>%
    distinct(spec, estimator, L_T, L_P, L_I) %>%
    bind_rows(ic %>% filter(L_T == L_P, L_T %in% c(0, LMAX),
                            is.na(L_I) | L_I == L_T) %>%
                  distinct(spec, estimator, L_T, L_P, L_I)) %>%
    distinct()

cum_me <- mclapply(seq_len(nrow(sel)), function(r) with(sel[r, ], {
    regs    <- specs[[spec]]
    allregs <- design_regs(regs, L_T, L_P, L_I)
    fit <- if (estimator == "AFE") run_afe(Pdata, allregs, regs)
           else run_ife(Pdata, allregs, regs, se = TRUE)
    map_dfr(names(Tq), function(q) {
        g  <- grad_T(Tq[[q]], Pm, spec == "Interactive")
        me <- sum(g * fit$b)
        sm <- sqrt(as.numeric(t(g) %*% fit$vcov %*% g))
        tibble(spec = spec, estimator = estimator, L_T = L_T, L_P = L_P, L_I = L_I,
               T_pct = q, T_val = Tq[[q]], dg_dT = me, se = sm,
               p.value = 2*pnorm(-abs(me/sm)))
    })
}), mc.cores = NCORE, mc.preschedule = FALSE)
stopifnot(!vapply(cum_me, inherits, logical(1), "try-error"))
cum_me <- bind_rows(cum_me)

## ========================================================================== ##
## 5. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(ic,     file.path(out_dir, paste0(out_tag, "_ic.csv")))
write_csv(best,   file.path(out_dir, paste0(out_tag, "_best.csv")))
write_csv(cum_me, file.path(out_dir, paste0(out_tag, "_cumulative_me.csv")))

## (L_T x L_P) matrix of a column; under the free rule each cell is the best
## L_I for that (L_T, L_P), and with best_li = TRUE the matrix shows that L_I
ic_matrix <- function(d, crit, best_li = FALSE) {
    d %>% group_by(L_T, L_P) %>% slice_min(.data[[crit]], n = 1) %>% ungroup() %>%
        transmute(L_T, L_P, val = if (best_li) L_I else round(.data[[crit]], 1)) %>%
        pivot_wider(names_from = L_P, values_from = val, names_prefix = "L_P=") %>%
        as.data.frame()
}

sink(file.path(out_dir, paste0(out_tag, ".txt")))
cat("LAG SELECTION BY AIC / BIC: separate lag for temperature and precipitation\n")
cat("==========================================================================\n\n")
cat(sprintf("Grid L_T, L_P in 0..%d; interaction lag L_I (Interactive): %s\n", LMAX,
            switch(INT_RULE, max = "max(L_T, L_P)", min = "min(L_T, L_P)",
                   free = "selected from 0..min(L_T, L_P)")))
cat(sprintf("Common sample for all models: n = %d obs, years %d-%d\n", ic$nobs[1],
            min(Pdata$year[in_sample]), max(Pdata$year[in_sample])))
if (any(!ic$converged))
    cat(sprintf("IFE fits stopped at IFE_MAXIT = %d: %d of %d\n", IFE_MAXIT,
                sum(!ic$converged), sum(ic$estimator == "IFE")))
cat("k = number of climate coefficients (FE, trends, factors common to all models)\n\n")

cat("--- Selected (L_T, L_P, L_I) ---\n")
print(as.data.frame(best %>% mutate(across(c(IC, dIC), ~round(.x, 2)))),
      row.names = FALSE)

cat("\n\n--- Cumulative dg/dT at median P: selected lags vs L=0 and L=", LMAX,
    " ---\n", sep = "")
print(as.data.frame(cum_me %>% mutate(across(where(is.double), ~signif(.x, 4)))),
      row.names = FALSE)

for (sp in names(specs)) for (est in ESTIMATORS) for (crit in c("dAIC", "dBIC")) {
    cat(sprintf("\n\n--- %s | %s | %s  (rows L_T, cols L_P; 0 = best) ---\n",
                sp, est, crit))
    d <- filter(ic, spec == sp, estimator == est)
    print(ic_matrix(d, crit), row.names = FALSE)
    if (INT_RULE == "free" && sp == "Interactive") {
        cat(sprintf("\n    best L_I in each cell (by %s)\n", crit))
        print(ic_matrix(d, crit, best_li = TRUE), row.names = FALSE)
    }
}
sink()

cat("\n--- selected lags ---\n"); print(as.data.frame(best), row.names = FALSE)
cat("\n--- cumulative dg/dT ---\n"); print(as.data.frame(cum_me), row.names = FALSE)
cat(sprintf("\nWritten to output/%s_*.csv and %s.txt\n", out_tag, out_tag))
