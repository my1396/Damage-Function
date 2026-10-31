## ========================================================================== ##
## (5, 5, 5) model: stationary vs full sample ----------------------------------
##
## Interactive or Direct specification (argument) with 5 lags of every climate
## term, the lag length
## selected by stabilization (3-7_lag_stabilization.R) and the baseline of
## Burke et al. (2026), estimated on
##   Stationary  122 countries (GDP_reg_panelData_V2.csv)
##   Full        170 countries (GDP_reg_panelData_full_sample.dta)
## over three windows:
##   All years          every observation with 5 lags available
##   1971-2019          the common-sample window of the lag selection; drops
##                      the thin 1960s years in which IFE was unstable
##   10 lags available  1971-2019 and 10 lags of climate available (the common
##                      sample of 3-7_lag_stabilization.R)
## with AFE (fixest, clustered by country) and IFE (corrected estimator of
## 3_lagged_climate.R, 4 factors, tolerance 1e-5 by default). Plain lags, so the
## coefficients are beta_0..beta_5 directly.
##
## Optional impulse-indicator saturation (IIS, fourth argument "iis"): one
## impulse dummy per country-year, retained if |residual| > c * sigma with
## c = qnorm(1 - alpha/2), alpha = 1/N, so about one impulse is retained by
## chance. An impulse removes its observation exactly; in IFE this equals a
## missing cell in the EM algorithm. Iterated 1-step Huber-skip (Johansen and
## Nielsen 2016): refit without the flagged cells, recompute the residuals of
## ALL cells (flagged ones as prediction errors), re-flag, until the flagged
## set no longer changes. sigma is estimated on the retained cells with a
## degrees-of-freedom correction (fixed effects, trends, factors) and the
## consistency factor for truncation at c. The first step is the plain fit, so
## an IIS run reports both ("None", "IIS").
##
## Everything is evaluated identically across samples, so only the
## coefficients differ:
##   - cumulative d g / d T at the 10/50/90th percentile temperature of the
##     stationary sample (median P),
##   - GDP-weighted cumulative effect over the SAME countries (all 170, at their
##     2010-2019 climate, weights = GDP 2015-2019),
##   - global 2100 GDP impact for the four SSPs, 1,000 coefficient draws.
##
## Usage: Rscript 3-9_lag5_sample_robustness.R [Interactive|Direct] [tol] [L] [iis]
##   L lags (default 5); the samples are always defined by 5 lags available, so
##   other lag lengths are estimated on the same observations
## Out: output/lag5_sample_robustness_<spec>[_iis]_{me,proj}.csv , .txt ;
##      with iis also _iis_flagged.csv (the retained impulses)
## ========================================================================== ##

suppressMessages(library(tidyverse))
suppressMessages(library(fixest))
library(haven); library(parallel)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source(file.path(root_dir, "Revision_2026Aug", "_projection_common.R"))
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")

args      <- commandArgs(trailingOnly = TRUE)
SPEC      <- if (length(args) >= 1) args[1] else "Interactive"
stopifnot(SPEC %in% c("Interactive", "Direct"))
L         <- if (length(args) >= 3) as.integer(args[3]) else 5
LS        <- 5
NFAC      <- 4
IFE_TOL   <- if (length(args) >= 2) as.numeric(args[2]) else 1e-5
IFE_MAXIT <- 200000
IIS       <- length(args) >= 4 && tolower(args[4]) == "iis"
IIS_MAXIT <- 20
METHODS   <- if (IIS) c("None", "IIS") else "None"
WINDOWS   <- c("All years", "1971-2019", "10 lags available")
TAG       <- paste0("_", tolower(SPEC), if (L != LS) paste0("_L", L) else "",
                    if (IIS) "_iis" else "")
NDRAW     <- 1000
SEED      <- 20260814
SSPS      <- c("SSP126", "SSP245", "SSP370", "SSP585")
WIN_START <- 1971
regs      <- regs_for(SPEC)
terms     <- c(regs, as.vector(outer(paste0("l", 1:L, "_"), regs, paste0)))

## ========================================================================== ##
## 1. Data ---------------------------------------------------------------------
## ========================================================================== ##
prep <- function(d) {
    d <- d %>%
        select(iso, year, logD_gdp, tmp, pre) %>%
        arrange(iso, year) %>%
        mutate(tmp2 = tmp^2, pre2 = pre^2,
               tmp_pre = tmp*pre, tmp2_pre = tmp^2*pre,
               pre2_tmp = pre^2*tmp, tmp2_pre2 = tmp^2*pre^2,
               tt = year - min(year) + 1, tt2 = tt^2)
    n_iso <- n_distinct(d$iso); n_year <- n_distinct(d$year)
    stopifnot(nrow(d) == n_iso * n_year)
    d <- d %>% group_by(iso) %>%
        mutate(ok10 = !is.na(dplyr::lag(tmp, 10)) & !is.na(dplyr::lag(pre, 10)))
    for (v in regs) for (k in seq_len(max(L, LS))) d <- d %>% mutate("l{k}_{v}" := dplyr::lag(.data[[v]], k))
    d <- ungroup(d)
    ## the sample is defined by LS = 5 lags available, whatever L is
    d$logD_gdp[!complete.cases(d[, c(regs, as.vector(outer(paste0("l", 1:LS, "_"), regs, paste0)))])] <- NA
    ttrend  <- diag(n_iso) %x% matrix(1:n_year, ncol = 1)
    ttrend2 <- diag(n_iso) %x% matrix((1:n_year)^2, ncol = 1)
    colnames(ttrend)  <- paste("T1", 1:n_iso, sep = "_")
    colnames(ttrend2) <- paste("T2", 1:n_iso, sep = "_")
    bind_cols(d, as_tibble(ttrend), as_tibble(ttrend2))
}
window <- function(d, w) {
    if (w != "All years") d$logD_gdp[d$year < WIN_START] <- NA
    if (w == "10 lags available") d$logD_gdp[!d$ok10] <- NA
    d
}

stat <- read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE) %>% prep()
full <- read_dta("data/GDP_reg_panelData_full_sample.dta") %>%
    mutate(iso = as.character(iso)) %>%
    filter(iso != "KIR") %>%
    rename(logD_gdp = logd_gdp) %>%
    prep()
samples <- list(Stationary = stat, Full = full)

## common evaluation points
est_rows <- !is.na(stat$logD_gdp) & complete.cases(stat[, terms])
Tq <- quantile(stat$tmp[est_rows], c(.10, .50, .90))
Pm <- median(stat$pre[est_rows])
avg_clim <- full %>% filter(year %in% 2010:2019) %>% group_by(iso) %>%
    summarise(Tbar = mean(tmp, na.rm = TRUE), Pbar = mean(pre, na.rm = TRUE),
              .groups = "drop")
gdp_w <- read_csv("data/cntry_ann_climate_gdpKD_1961to2019.csv",
                  show_col_types = FALSE, na = "..") %>%
    filter(year %in% 2015:2019) %>%
    group_by(iso = ISO_C3) %>%
    summarise(gdp = mean(NY.GDP.MKTP.KD, na.rm = TRUE), .groups = "drop") %>%
    filter(is.finite(gdp))
wset <- avg_clim %>% inner_join(gdp_w, by = "iso") %>%
    filter(is.finite(Tbar), is.finite(Pbar)) %>% mutate(w = gdp / sum(gdp))

## ========================================================================== ##
## 2. Estimators ---------------------------------------------------------------
## ========================================================================== ##
## skip: cells removed by an impulse dummy. resid is returned for every cell of
## the estimation sample, skipped cells included (as prediction errors);
## npar counts all estimated parameters, for the residual variance
run_afe <- function(dat, skip = rep(FALSE, nrow(dat))) {
    f <- as.formula(paste("logD_gdp ~", paste(terms, collapse = " + "),
                          "| iso[tt, tt2] + year"))
    d1 <- dat; d1$logD_gdp[skip] <- NA
    m <- feols(f, data = d1, cluster = ~iso, notes = FALSE, warn = FALSE)
    list(b = coef(m)[terms], vcov = vcov(m)[terms, terms], nobs = nobs(m),
         countries = n_distinct(d1$iso[obs(m)]), years = range(d1$year[obs(m)]),
         iters = NA_integer_, resid = dat$logD_gdp - predict(m, newdata = dat),
         npar = m$nparams)
}

## IFE as 3_lagged_climate.R (corrected imputation); zero-observation guards
## for the full sample
run_ife <- function(dat, skip = rep(FALSE, nrow(dat)), nfac = NFAC, tol = IFE_TOL,
                    maxit = IFE_MAXIT) {
    ## country trends only for countries with retained observations (a window
    ## can leave a country empty, whose trend columns would then be all zero)
    has <- unique(dat$iso) %in%
        dat$iso[complete.cases(dat[, c("logD_gdp", terms)]) & !skip]
    extra <- c(paste0("T1_", which(has)), paste0("T2_", which(has)))
    nvar <- length(terms)
    n <- n_distinct(dat$iso); t <- n_distinct(dat$year)
    M <- as.matrix(dat[, c("logD_gdp", terms, extra)])
    Mfull <- M
    cand <- rowSums(is.na(M)) == 0
    bad <- !cand | skip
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
        # fill missing cells with the current factor estimate lambda_i'f_t
        resid1[resid0 == 0] <- t(matrix(LFact, nrow = t))[resid0 == 0]
        eiv    <- eigen(crossprod(resid1) / obs)
        Fmat   <- sqrt(t) * eiv$vectors[, 1:nfac]
        Lambda <- t((t(Fmat) %*% t(resid1)) / t)
        LFact  <- as.vector(Fmat %*% t(Lambda))
        it <- it + 1
        if (sqrt(sum((Bai2 - bit)^2)) <= tol || it >= maxit) break
    }

    ## residuals of all sample cells, demeaned with the retained cells' means
    Afull <- Mfull - mean_i[iso_i, , drop = FALSE] - mean_t[year_i, , drop = FALSE] +
        matrix(mean_g, nrow = nrow(M), ncol = ncol(M), byrow = TRUE)
    e_all <- rep(NA_real_, nrow(M))
    e_all[cand] <- Afull[cand, 1] - drop(Afull[cand, -1, drop = FALSE] %*% Bai2) - LFact[cand]
    n_eff <- n_distinct(iso_i[ok]); t_eff <- n_distinct(year_i[ok])
    npar  <- nvar + 3 * n_eff + t_eff - 1 + nfac * (n_eff + t_eff) - nfac^2
    ## which country dominates each factor: share of lambda_ik^2 * sum_t f_tk^2
    fac_top <- map_dfr(seq_len(nfac), function(j) {
        sh <- Lambda[, j]^2 / sum(Lambda[, j]^2)
        tibble(factor = j, top_iso = unique(dat$iso)[which.max(sh)], top_share = max(sh))
    })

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
    V <- Vfull[1:nvar, 1:nvar, drop = FALSE]; dimnames(V) <- list(terms, terms)
    list(b = setNames(as.vector(Bai2)[1:nvar], terms), vcov = V, nobs = obs,
         countries = n_distinct(dat$iso[ok]), years = range(dat$year[ok]), iters = it,
         resid = e_all, npar = npar, fac_top = fac_top)
}

## ========================================================================== ##
## 3. Impulse-indicator saturation ---------------------------------------------
## ========================================================================== ##
## start: initial impulse set. IFE starts from the AFE impulses of the same
## sample, because the factors absorb large outliers (a factor loading almost
## entirely on Libya fits its -98% / +80% growth in 2011-12), so they are
## masked in a plain IFE fit; every cell is then re-tested under IFE
iis_fit <- function(dat, est, start = NULL) {
    fit_fun <- if (est == "AFE") run_afe else run_ife
    f0   <- fit_fun(dat)
    cand <- !is.na(f0$resid)
    skip <- if (is.null(start)) rep(FALSE, nrow(dat)) else start & cand
    cut  <- qnorm(1 - 1 / (2 * sum(cand)))                  # alpha = 1/N
    tau  <- 1 - 2 * cut * dnorm(cut) / (2 * pnorm(cut) - 1)  # truncated variance
    f <- if (any(skip)) fit_fun(dat, skip) else f0
    conv <- FALSE
    for (s in seq_len(IIS_MAXIT)) {
        keep <- cand & !skip
        sig  <- sqrt(sum(f$resid[keep]^2) / (sum(keep) - f$npar) / (if (any(skip)) tau else 1))
        new  <- cand & abs(f$resid) > cut * sig
        if (identical(new, skip)) { conv <- TRUE; break }
        skip <- new
        f    <- fit_fun(dat, skip)
    }
    flagged <- tibble(iso = dat$iso[skip], year = dat$year[skip],
                      growth = dat$logD_gdp[skip], resid = f$resid[skip],
                      z = f$resid[skip] / sig)
    list(None = f0, IIS = f, flagged = flagged, skip = skip,
         summary = tibble(N = sum(cand), cut = cut, sigma = sig,
                          start = if (is.null(start)) 0L else sum(start & cand),
                          flagged = sum(skip), rounds = s, converged = conv))
}

## ========================================================================== ##
## 4. Fit ----------------------------------------------------------------------
## ========================================================================== ##
grid0 <- expand_grid(estimator = c("AFE", "IFE"), sample = names(samples),
                     window = WINDOWS)
fit_cell <- function(r, start = NULL) {
    d <- window(samples[[grid0$sample[r]]], grid0$window[r])
    if (IIS) iis_fit(d, grid0$estimator[r], start)
    else list(None = if (grid0$estimator[r] == "AFE") run_afe(d) else run_ife(d))
}
r_afe <- which(grid0$estimator == "AFE"); r_ife <- which(grid0$estimator == "IFE")
res <- vector("list", nrow(grid0))
res[r_afe] <- mclapply(r_afe, fit_cell, mc.cores = length(r_afe))
res[r_ife] <- mclapply(r_ife, function(r) {
    ra <- r_afe[grid0$sample[r_afe] == grid0$sample[r] & grid0$window[r_afe] == grid0$window[r]]
    fit_cell(r, if (IIS) res[[ra]]$skip)
}, mc.cores = length(r_ife))
saveRDS(list(grid0 = grid0, res = res),
        file.path(out_dir, paste0("lag5_sample_robustness", TAG, "_fits.rds")))
err <- vapply(res, inherits, logical(1), "try-error")
if (any(err)) stop("fit failed: ", paste(sprintf("%s %s %s: %s", grid0$estimator[err],
                                                  grid0$sample[err], grid0$window[err],
                                                  vapply(res[err], as.character, "")),
                                          collapse = "; "))
grid <- grid0 %>% mutate(r0 = row_number()) %>% expand_grid(method = METHODS)
fits <- map2(grid$r0, grid$method, ~ res[[.x]][[.y]])
grid <- grid %>% select(-r0)
if (IIS) {
    iis_sum <- map_dfr(seq_len(nrow(grid0)), ~ bind_cols(grid0[.x, ], res[[.x]]$summary))
    flagged <- map_dfr(seq_len(nrow(grid0)), ~ bind_cols(grid0[.x, ], res[[.x]]$flagged))
}

## ========================================================================== ##
## 5. Cumulative marginal effects ----------------------------------------------
## ========================================================================== ##
grad_T <- function(Tv, Pv) c(tmp = 1, tmp2 = 2*Tv, pre = 0, pre2 = 0, tmp_pre = Pv,
                             tmp2_pre = 2*Tv*Pv, pre2_tmp = Pv^2, tmp2_pre2 = 2*Tv*Pv^2)
cum_w <- function(g) {                      # same gradient on every lag
    w <- setNames(numeric(length(terms)), terms)
    for (v in regs) w[c(v, paste0("l", 1:L, "_", v))] <- g[[v]]
    w
}
lin <- function(f, w) c(est = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))
g_w <- Reduce(`+`, Map(function(Tv, Pv, w) w * grad_T(Tv, Pv), wset$Tbar, wset$Pbar, wset$w))

me <- map_dfr(seq_len(nrow(grid)), function(r) {
    f <- fits[[r]]
    pts <- c(setNames(as.list(Tq), paste0("T ", names(Tq))), list(`GDP-weighted` = NA))
    imap_dfr(pts, function(Tv, nm) {
        w <- cum_w(if (nm == "GDP-weighted") g_w else grad_T(Tv, Pm))
        x <- lin(f, w)
        tibble(point = nm, est = x[["est"]], se = x[["se"]])
    }) %>% mutate(estimator = grid$estimator[r], sample = grid$sample[r],
                  window = grid$window[r], method = grid$method[r],
                  nobs = f$nobs, countries = f$countries,
                  years = paste(f$years, collapse = "-"), iters = f$iters, .before = 1)
})

## ========================================================================== ##
## 6. Global 2100 impact, 1,000 draws ------------------------------------------
## ========================================================================== ##
draw_b <- function(bhat, V, n) {
    V <- (V + t(V)) / 2
    ev <- eigen(V, symmetric = TRUE); ev$values[ev$values < 0] <- 0
    A <- ev$vectors %*% diag(sqrt(ev$values), length(ev$values))
    matrix(bhat, n, length(bhat), byrow = TRUE) + matrix(rnorm(n * length(bhat)), n) %*% t(A)
}
B_of <- function(b) {
    B <- matrix(0, L + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- b[regs]
    for (j in 1:L) B[j + 1, ] <- b[paste0("l", j, "_", regs)]
    B
}
jobs <- expand_grid(r = seq_len(nrow(grid)), ssp = SSPS)
proj <- mclapply(seq_len(nrow(jobs)), function(q) {
    f   <- fits[[jobs$r[q]]]
    inp <- load_projection_inputs(jobs$ssp[q], root_dir)
    impact <- function(b) tail(global_delta(eta_matrix(inp$cl, B_of(b), regs),
                                            inp$G, inp$POP, inp$gp0), 1)
    set.seed(SEED)
    D  <- draw_b(f$b, f$vcov, NDRAW); colnames(D) <- terms
    dd <- vapply(seq_len(NDRAW), function(b) impact(D[b, ]), numeric(1))
    grid[jobs$r[q], ] %>%
        mutate(ssp = jobs$ssp[q], point = impact(f$b), median = median(dd),
               q05 = quantile(dd, .05), q95 = quantile(dd, .95),
               p_loss = mean(dd < 0), p_worse_than_50pct = mean(dd < -0.5))
}, mc.cores = 16)
stopifnot(!vapply(proj, inherits, logical(1), "try-error"))
proj <- bind_rows(proj)

## ========================================================================== ##
## 7. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(me   %>% mutate(spec = SPEC, .before = 1), file.path(out_dir, paste0("lag5_sample_robustness", TAG, "_me.csv")))
write_csv(proj %>% mutate(spec = SPEC, .before = 1), file.path(out_dir, paste0("lag5_sample_robustness", TAG, "_proj.csv")))
if (IIS) {
    write_csv(flagged %>% mutate(spec = SPEC, .before = 1),
              file.path(out_dir, paste0("lag5_sample_robustness", TAG, "_flagged.csv")))
    write_csv(iis_sum %>% mutate(spec = SPEC, .before = 1),
              file.path(out_dir, paste0("lag5_sample_robustness", TAG, "_summary.csv")))
}

sink(file.path(out_dir, paste0("lag5_sample_robustness", TAG, ".txt")))
cat(sprintf("5-LAG MODEL, %s SPECIFICATION: STATIONARY vs FULL SAMPLE (IFE tol %g)\n",
            toupper(SPEC), IFE_TOL))
cat("========================================================================\n\n")
cat(sprintf("Fixed-T evaluation at the stationary sample's 10/50/90th pct (%.1f / %.1f / %.1f C), median P = %.3f.\n",
            Tq[1], Tq[2], Tq[3], Pm))
cat(sprintf("GDP-weighted over the same %d countries for every fit.\n\n", nrow(wset)))
cat("--- Samples ---\n")
print(as.data.frame(me %>% distinct(estimator, sample, window, method, nobs, countries, years, iters)),
      row.names = FALSE)
if (IIS) {
    cat("\n--- Impulse-indicator saturation: alpha = 1/N, cut-off c, residual sd, impulses retained ---\n")
    print(as.data.frame(iis_sum %>% mutate(across(c(cut, sigma), ~ round(.x, 4)))), row.names = FALSE)
    cat("\n--- IFE factors: country with the largest share of each factor (%) ---\n")
    print(as.data.frame(map_dfr(which(grid$estimator == "IFE"), function(r)
        bind_cols(grid[r, ], fits[[r]]$fac_top)) %>%
        transmute(sample, window, method, factor,
                  top = sprintf("%s %.0f", top_iso, 100 * top_share)) %>%
        pivot_wider(names_from = factor, names_prefix = "f", values_from = top)), row.names = FALSE)
    cat("\n--- Impulses retained, IFE, stationary, 1971-2019 (growth and residual in %) ---\n")
    print(as.data.frame(flagged %>%
        filter(estimator == "IFE", sample == "Stationary", window == "1971-2019") %>%
        arrange(desc(abs(z))) %>%
        transmute(iso, year, growth = round(100 * growth, 1), resid = round(100 * resid, 1),
                  z = round(z, 1))), row.names = FALSE)
}
cat("\n--- Cumulative d g / d T: estimate (se) ---\n")
print(as.data.frame(me %>%
    mutate(cell = sprintf("%+.4f (%.4f)", est, se)) %>%
    select(estimator, window, method, point, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell) %>%
    left_join(me %>% select(estimator, window, method, point, sample, est, se) %>%
                  pivot_wider(names_from = sample, values_from = c(est, se)) %>%
                  transmute(estimator, window, method, point,
                            diff_in_se = round((est_Full - est_Stationary) /
                                                   pmax(se_Stationary, se_Full), 2)),
              by = c("estimator", "window", "method", "point"))), row.names = FALSE)
cat("\n--- Global 2100 GDP impact, % (point [90% interval]) ---\n")
print(as.data.frame(proj %>%
    mutate(cell = sprintf("%+.1f [%+.1f, %+.1f]", 100 * point, 100 * q05, 100 * q95)) %>%
    select(estimator, window, method, ssp, sample, cell) %>%
    pivot_wider(names_from = sample, values_from = cell)), row.names = FALSE)
sink()
cat(readLines(file.path(out_dir, paste0("lag5_sample_robustness", TAG, ".txt"))), sep = "\n")
