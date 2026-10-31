## ========================================================================== ##
## Lag selection by stabilization of the damage, following Burke et al. (2026) -
##
## Burke, Zahid, Diffenbaugh & Hsiang (2026, SI S2.3 and Ext. Data Fig. 4) pick
## the lag length at which the GDP-weighted cumulative marginal effect stops
## changing:
##   1. distributed lag (DL) models with n = 0..10 lags of every climate term,
##   2. GDP-weighted cumulative marginal effect at each country's average
##      temperature,  ME_w(n) = sum_i w_i sum_k d g / d T_{t-k} |_(Tbar_i, Pbar_i),
##   3. a breakpoint regression of ME_w on n to locate where it stabilizes,
##   4. the same for local projections (LP) of the response at horizon j,
##        log y_{t+j} - log y_{t-1} = rho g_{t-1} + b1 T_t + b2 T_t Tbar_i
##                                    + l1 P_t + l2 P_t^2 + FE + trends,
##      and the lag at which DL and LP agree (their baseline: 5).
## Run here for AFE (fixest, identical to the plm fit) and IFE (the corrected
## estimator of 3_lagged_climate.R, tolerance 1e-5), Direct and Interactive
## specifications, stationary sample, each model on its own lag-available sample.
##
## The breakpoint is the least-squares estimate of psi in
##     ME_w(n) = a + b n + c (n - psi)_+
## found by grid search (equivalent to segmented::segmented with one break);
## "stabilized" means the slope after the break, b + c, is small.
##
## Out: output/lag_stabilization.csv , output/lag_stabilization.txt ,
##      figures/fig_lag_stabilization.png
## ========================================================================== ##

suppressMessages(library(tidyverse))
suppressMessages(library(fixest))
library(parallel)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source("/Users/menghan/Library/CloudStorage/OneDrive-Norduniversitet/_shared-resources/scripts/_fig_theme.R")
source(file.path(root_dir, "Revision_2026Aug", "_projection_common.R"))
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")

## options: Rscript 3-7_lag_stabilization.R [NMAX] [common]
##   NMAX   largest lag / horizon (default 10)
##   common estimate every DL model on the sample with NMAX lags available and
##          every LP on the sample with the NMAX-year outcome available, so the
##          curves are not driven by the sample shrinking as lags are added
args      <- commandArgs(trailingOnly = TRUE)
NMAX      <- if (length(args) >= 1) as.integer(args[1]) else 10
COMMON    <- "common" %in% args
TAG       <- paste0(if (NMAX != 10) paste0("_n", NMAX) else "", if (COMMON) "_common" else "")
NFAC      <- 4
IFE_TOL   <- 1e-5             # 5e-4 (3_lagged_climate.R) stops far from
IFE_MAXIT <- 200000           # convergence with many lags; 1e-5 is within ~0.04 pp of 1e-6
AVG_YRS   <- 2010:2019        # evaluation temperature: country average, end of sample
GDP_YRS   <- 2015:2019        # GDP weights
SPECS     <- list(Direct = REGS_DIRECT, Interactive = REGS_INTERACT)

## ========================================================================== ##
## 1. Data ---------------------------------------------------------------------
## ========================================================================== ##
Pdata <- read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE) %>%
    arrange(iso, year) %>%
    mutate(tmp2 = tmp^2, pre2 = pre^2,
           tmp_pre = tmp*pre, tmp2_pre = tmp^2*pre,
           pre2_tmp = pre^2*tmp, tmp2_pre2 = tmp^2*pre^2,
           tt = year - min(year) + 1, tt2 = tt^2)
n_iso <- n_distinct(Pdata$iso); n_year <- n_distinct(Pdata$year)
stopifnot(nrow(Pdata) == n_iso * n_year)

## country average temperature over the sample (LP interaction term)
Pdata <- Pdata %>% group_by(iso) %>%
    mutate(Tbar_s = mean(tmp, na.rm = TRUE), T_x_Tbar = tmp * Tbar_s) %>% ungroup()

## plain lags of every climate term; LP outcomes = cumulative growth t..t+j
Pdata <- Pdata %>% group_by(iso)
for (v in REGS_INTERACT) for (k in seq_len(NMAX))
    Pdata <- Pdata %>% mutate("l{k}_{v}" := dplyr::lag(.data[[v]], k))
Pdata <- Pdata %>% mutate(g_lag = dplyr::lag(logD_gdp, 1))
for (j in 0:NMAX) {
    Pdata <- Pdata %>% mutate("cg{j}" := Reduce(`+`, lapply(0:j, function(k)
        dplyr::lead(logD_gdp, k))))
}
Pdata <- ungroup(Pdata)

if (COMMON) {
    ## DL: rows with every lag up to NMAX; LP: rows with the NMAX-year outcome
    dl_ok <- complete.cases(Pdata[, c("logD_gdp", paste0("l", NMAX, "_", REGS_INTERACT))])
    lp_ok <- !is.na(Pdata[[paste0("cg", NMAX)]]) & !is.na(Pdata$g_lag)
    Pdata$logD_gdp[!dl_ok] <- NA
    for (j in 0:NMAX) Pdata[[paste0("cg", j)]][!lp_ok] <- NA
}

ttrend  <- diag(n_iso) %x% matrix(1:n_year, ncol = 1)
ttrend2 <- diag(n_iso) %x% matrix((1:n_year)^2, ncol = 1)
colnames(ttrend)  <- paste("T1", 1:n_iso, sep = "_")
colnames(ttrend2) <- paste("T2", 1:n_iso, sep = "_")
Pdata <- bind_cols(Pdata, as_tibble(ttrend), as_tibble(ttrend2))
extra <- c(colnames(ttrend), colnames(ttrend2))

## evaluation climate and GDP weights
avg_clim <- Pdata %>% filter(year %in% AVG_YRS) %>% group_by(iso) %>%
    summarise(Tbar = mean(tmp, na.rm = TRUE), Pbar = mean(pre, na.rm = TRUE),
              .groups = "drop")
gdp_w <- read_csv("data/cntry_ann_climate_gdpKD_1961to2019.csv",
                  show_col_types = FALSE, na = "..") %>%
    filter(year %in% GDP_YRS) %>%
    group_by(iso = ISO_C3) %>%
    summarise(gdp = mean(NY.GDP.MKTP.KD, na.rm = TRUE), .groups = "drop") %>%
    filter(is.finite(gdp))

## ========================================================================== ##
## 2. Estimators ---------------------------------------------------------------
## ========================================================================== ##
## AFE: two-way FE + country quadratic trends, clustered by country
run_afe <- function(dat, y, regs) {
    f <- as.formula(paste(y, "~", paste(regs, collapse = " + "), "| iso[tt, tt2] + year"))
    m <- feols(f, data = dat, cluster = ~iso, notes = FALSE, warn = FALSE)
    list(b = coef(m)[regs], vcov = vcov(m)[regs, regs], nobs = nobs(m),
         used = unique(dat$iso[obs(m)]))
}

## IFE: as 3_lagged_climate.R (corrected imputation), outcome column y
run_ife <- function(dat, y, regs, nfac = NFAC, tol = IFE_TOL, maxit = IFE_MAXIT) {
    nvar <- length(regs)
    n <- n_distinct(dat$iso); t <- n_distinct(dat$year)
    M <- as.matrix(dat[, c(y, regs, extra)])
    bad <- rowSums(is.na(M)) > 0
    M[bad, ] <- NA
    ok <- !bad; obs <- sum(ok)
    iso_i <- rep(1:n, each = t); year_i <- rep(1:t, times = n)
    tpcs <- as.vector(rowsum(as.numeric(ok), iso_i))

    M0 <- M; M0[bad, ] <- 0
    mean_i <- rowsum(M0, iso_i)  / pmax(as.vector(rowsum(as.numeric(ok), iso_i)), 1)
    mean_t <- rowsum(M0, year_i) / pmax(as.vector(rowsum(as.numeric(ok), year_i)), 1)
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
    V <- Vfull[1:nvar, 1:nvar, drop = FALSE]; dimnames(V) <- list(regs, regs)
    list(b = setNames(as.vector(Bai2)[1:nvar], regs), vcov = V, nobs = obs,
         used = unique(dat$iso[ok]), iters = it)
}

## GDP weights over the countries a model actually uses
weights_for <- function(used) {
    tibble(iso = used) %>% inner_join(avg_clim, by = "iso") %>%
        inner_join(gdp_w, by = "iso") %>% mutate(w = gdp / sum(gdp))
}

## d g / d T at (T, P) for one lag's coefficient block
grad_T <- function(Tv, Pv, regs) {
    c(tmp = 1, tmp2 = 2*Tv, pre = 0, pre2 = 0, tmp_pre = Pv, tmp2_pre = 2*Tv*Pv,
      pre2_tmp = Pv^2, tmp2_pre2 = 2*Tv*Pv^2)[regs]
}

## ========================================================================== ##
## 3. Distributed lag models, n = 0..NMAX --------------------------------------
## ========================================================================== ##
dl_one <- function(est, sp, n) {
    regs  <- SPECS[[sp]]
    terms <- c(regs, if (n >= 1) as.vector(outer(paste0("l", seq_len(n), "_"), regs, paste0)))
    f <- if (est == "AFE") run_afe(Pdata, "logD_gdp", terms) else
        run_ife(Pdata, "logD_gdp", terms)
    cc <- weights_for(f$used)
    gw <- Reduce(`+`, Map(function(Tv, Pv, w) w * grad_T(Tv, Pv, regs),
                          cc$Tbar, cc$Pbar, cc$w))
    w  <- setNames(numeric(length(terms)), terms)        # same gradient on every lag
    for (v in regs) w[c(v, if (n >= 1) paste0("l", seq_len(n), "_", v))] <- gw[[v]]
    tibble(method = "DL", estimator = est, spec = sp, n = n, nobs = f$nobs,
           me_w = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))
}

## ========================================================================== ##
## 4. Local projections, horizon j = 0..NMAX -----------------------------------
## ========================================================================== ##
lp_one <- function(est, j) {
    regs <- c("tmp", "T_x_Tbar", "g_lag", "pre", "pre2")
    f <- if (est == "AFE") run_afe(Pdata, paste0("cg", j), regs) else
        run_ife(Pdata, paste0("cg", j), regs)
    cc <- weights_for(f$used)
    w  <- setNames(c(1, sum(cc$w * cc$Tbar), 0, 0, 0), regs)   # b1 + b2 * sum w_i Tbar_i
    tibble(method = "LP", estimator = est, spec = "Burke LP", n = j, nobs = f$nobs,
           me_w = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))
}

jobs_dl <- expand_grid(est = c("AFE", "IFE"), sp = names(SPECS), n = 0:NMAX)
jobs_lp <- expand_grid(est = c("AFE", "IFE"), j = 0:NMAX)
t0 <- Sys.time()
res_dl <- mclapply(seq_len(nrow(jobs_dl)), function(r)
    dl_one(jobs_dl$est[r], jobs_dl$sp[r], jobs_dl$n[r]), mc.cores = 12)
res_lp <- mclapply(seq_len(nrow(jobs_lp)), function(r)
    lp_one(jobs_lp$est[r], jobs_lp$j[r]), mc.cores = 12)
stopifnot(!vapply(c(res_dl, res_lp), inherits, logical(1), "try-error"))
curves <- bind_rows(res_dl, res_lp)
cat(sprintf("fitted %d models in %.1f min\n", nrow(curves),
            as.numeric(Sys.time() - t0, units = "mins")))

## ========================================================================== ##
## 5. Breakpoints and the DL-LP crossing ---------------------------------------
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
    group_by(method, estimator, spec) %>%
    group_modify(~ breakpoint(.x$n, .x$me_w)) %>% ungroup()

## lag at which DL and LP are closest (their baseline is where the two agree)
cross <- curves %>% filter(method == "DL") %>%
    inner_join(curves %>% filter(method == "LP") %>%
                   select(estimator, n, me_lp = me_w), by = c("estimator", "n")) %>%
    filter(n >= 1) %>%
    group_by(estimator, spec) %>%
    slice_min(abs(me_w - me_lp), n = 1) %>% ungroup() %>%
    transmute(estimator, spec, n_agree = n, me_dl = me_w, me_lp, gap = me_w - me_lp)

## ========================================================================== ##
## 6. Figure (as Burke et al. Ext. Data Fig. 4) --------------------------------
## ========================================================================== ##
COL <- c("DL Direct" = "#2a78d6", "DL Interactive" = "#1b4f8f", "LP" = "#eb6834")
pd <- curves %>%
    mutate(series = if_else(method == "LP", "LP", paste("DL", spec)))
bd <- breaks %>%
    mutate(series = if_else(method == "LP", "LP", paste("DL", spec)))
p <- ggplot(pd, aes(n, me_w, colour = series)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_ribbon(aes(ymin = me_w - 1.645 * se, ymax = me_w + 1.645 * se, fill = series),
                alpha = 0.10, colour = NA) +
    geom_line(linewidth = 0.8) + geom_point(size = 1.8) +
    geom_vline(data = bd, aes(xintercept = psi, colour = series),
               linetype = "22", linewidth = 0.5, show.legend = FALSE) +
    facet_wrap(~ estimator, nrow = 1) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_fill_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = 0:NMAX) +
    labs(title = "GDP-weighted cumulative marginal effect of temperature by lag length",
         subtitle = "DL: model with n lags. LP: response n years after a shock. Band = 90% CI; dashed = estimated breakpoint.",
         x = "Number of lags / years after shock",
         y = "Change in growth per °C (GDP-weighted)",
         caption = paste0("Stationary sample, ",
                          if (COMMON) sprintf("common sample with %d lags available for every model", NMAX)
                          else "each model on its own lag-available sample",
                          ". Following Burke et al. (2026), Extended Data Fig. 4.")) +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(fig_dir, paste0("fig_lag_stabilization", TAG, ".png")), p,
       width = 10, height = 4.8, dpi = 300, bg = "white")

## ========================================================================== ##
## 7. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(curves, file.path(out_dir, paste0("lag_stabilization", TAG, ".csv")))
sink(file.path(out_dir, paste0("lag_stabilization", TAG, ".txt")))
cat("LAG SELECTION BY STABILIZATION (Burke et al. 2026 procedure)\n")
cat("============================================================\n\n")
cat(sprintf("GDP weights: mean GDP %d-%d; evaluation climate: country mean %d-%d\n",
            min(GDP_YRS), max(GDP_YRS), min(AVG_YRS), max(AVG_YRS)))
cat(sprintf("lags 0..%d; %s\n\n", NMAX,
            if (COMMON) "COMMON sample (fixed across lag lengths)" else "each model on its own sample"))
cat("--- GDP-weighted cumulative marginal effect by lag / horizon ---\n")
print(as.data.frame(curves %>%
    mutate(cell = sprintf("%+.4f (%.4f)", me_w, se)) %>%
    select(method, estimator, spec, n, cell) %>%
    pivot_wider(names_from = c(method, estimator, spec), values_from = cell)),
    row.names = FALSE)
cat("\n--- Breakpoints: ME_w(n) = a + b n + c (n - psi)_+ ---\n")
print(as.data.frame(breaks %>% mutate(across(where(is.double), ~signif(.x, 3)))),
      row.names = FALSE)
cat("\n--- Lag at which DL and LP agree most closely (n >= 1) ---\n")
print(as.data.frame(cross %>% mutate(across(where(is.double), ~signif(.x, 3)))),
      row.names = FALSE)
sink()
cat(readLines(file.path(out_dir, paste0("lag_stabilization", TAG, ".txt"))), sep = "\n")
