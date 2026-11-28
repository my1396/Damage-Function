## ========================================================================== ##
## Data and estimators ---------------------------------------------------------
##
## Sourced by _main_sample.R and 02_sample_selection.R, after _setup.R.
##
## Data: the full sample, data/GDP_reg_panelData_full_sample.dta (170
## countries, 1961-2019; KIR dropped), with the climate terms
##     T, T^2, P, P^2, T x P, T^2 x P, T x P^2, T^2 x P^2
## and lags 1..L of each, L = NLAG (set by the caller before sourcing; default
## 5). The outcome logD_gdp (log difference of GDP per capita) is set to NA
## where 5 lags of climate are not available; the callers restore it from the
## raw data where they need more observations. Country-specific quadratic trend
## columns T1_i, T2_i.
##
## GDP weights (wset): each country's mean climate over 2010-2019 and its mean
## GDP over 2015-2019, for the GDP-weighted marginal effects.
##
## Estimators, both reading the global vector `terms` (the climate regressors):
##   run_afe  additive fixed effects: country FE with country quadratic trends
##            and year FE (fixest), standard errors clustered by country
##   run_ife  interactive fixed effects (Bai 2009), NFAC factors, country
##            quadratic trends; missing cells are filled with the current
##            factor fit lambda_i' f_t; Bai's covariance
## ========================================================================== ##

suppressMessages(library(tidyverse))
suppressMessages(library(fixest))
library(haven); library(parallel)

source(file.path(root_dir, "code", "_projection_common.R"))

if (!exists("NLAG")) NLAG <- 5
L         <- as.integer(NLAG)   # lags 1..L of every climate term are built
LS        <- 5                  # the outcome is kept where LS lags are available
NFAC      <- 4                  # IFE factors
IFE_TOL   <- 1e-5               # IFE convergence: change in the coefficients
IFE_MAXIT <- 200000
regs      <- REGS_INTERACT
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
    d <- d %>% group_by(iso)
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

full <- read_dta(file.path(data_dir, "GDP_reg_panelData_full_sample.dta")) %>%
    mutate(iso = as.character(iso)) %>%
    filter(iso != "KIR") %>%
    rename(logD_gdp = logd_gdp) %>%
    prep()

## GDP weights: 2010-2019 climate, mean GDP 2015-2019
avg_clim <- full %>% filter(year %in% 2010:2019) %>% group_by(iso) %>%
    summarise(Tbar = mean(tmp, na.rm = TRUE), Pbar = mean(pre, na.rm = TRUE),
              .groups = "drop")
gdp_w <- read_csv(file.path(data_dir, "cntry_ann_climate_gdpKD_1961to2019.csv"),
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
## skip: cells left out of the estimation (none by default). resid is returned
## for every cell of the estimation sample, skipped cells included (as
## prediction errors); npar counts all estimated parameters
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

## IFE with the corrected imputation of the missing cells; zero-observation
## guards for the full sample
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
