## ========================================================================== ##
## Global 2100 GDP impact: selected lags vs contemporaneous model ----------------
##
## Usage: Rscript 7-1_bootstrap_selected_lags.R IFE   (default)
##        Rscript 7-1_bootstrap_selected_lags.R AFE
##
## IFE: lags chosen in 3-3_lag_selection.R (L_I = min rule)
##   AIC, 0..8 grid: Direct (L_T, L_P) = (6, 0); Interactive (5, 1, 1).
##   BIC, 0..8 grid: the contemporaneous model for both; BIC on the 1..8 grid
##   (at least one lag): Direct (1, 1); Interactive (1, 1, 1).
## AFE: AIC and BIC both select the contemporaneous model, under every L_I
##   rule, so the comparison uses
##   - the best model with at least one lag (AIC and BIC on the 1..8 grid):
##     Direct (1, 1); Interactive (1, 1, 1);
##   - the 5-lag baseline of Burke et al. (2026): every block lagged 5 years.
##
## Estimation follows 3_lagged_climate.R exactly (plm AFE with clustered HC0
## vcov; corrected IFE, 4 factors, tolerance 5e-4; stationary sample, each
## model on its own lag-available sample), so the results line up with the
## L = 0, 1, 2 rows of 7_; the only difference is that each climate block
## carries its own lag length. Bewley form per block: level term = cumulative
## effect, d<j>_<var> for j <= L_block.
##
## Bootstrap as in 7_: c ~ N(c_hat, V_hat), 1,000 draws, mapped to beta_j block
## by block, BHM global aggregation. The seed is reset for every model, so the
## four scenarios use the same draws (common random numbers).
##
## Out: output/bootstrap_selected_lags_{ife,afe}.csv and .txt
## ========================================================================== ##

suppressMessages(library(tidyverse))
library(parallel)
library(plm); library(lmtest); library(sandwich)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source(file.path(root_dir, "Revision_2026Aug", "_projection_common.R"))
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")

NFAC      <- 4
IFE_TOL   <- 5e-4          # as in 3_lagged_climate.R
IFE_MAXIT <- 1000
NDRAW     <- 1000
SEED      <- 20260814
SSPS      <- c("SSP126", "SSP245", "SSP370", "SSP585")

blk_T <- c("tmp", "tmp2")
blk_P <- c("pre", "pre2")
blk_I <- c("tmp_pre", "tmp2_pre", "pre2_tmp", "tmp2_pre2")

args <- commandArgs(trailingOnly = TRUE)
EST  <- if (length(args)) toupper(args[1]) else "IFE"
stopifnot(EST %in% c("AFE", "IFE"))

MODELS <- if (EST == "IFE") tribble(
    ~model,              ~spec,         ~L_T, ~L_P, ~L_I,
    "Contemporaneous",   "Direct",         0,    0,    0,
    "BIC-selected",      "Direct",         1,    1,    0,
    "AIC-selected",      "Direct",         6,    0,    0,
    "Contemporaneous",   "Interactive",    0,    0,    0,
    "BIC-selected",      "Interactive",    1,    1,    1,
    "AIC-selected",      "Interactive",    5,    1,    1
) else tribble(
    ~model,              ~spec,         ~L_T, ~L_P, ~L_I,
    "Contemporaneous",   "Direct",         0,    0,    0,
    "Best lagged",       "Direct",         1,    1,    0,
    "Burke 5-lag",       "Direct",         5,    5,    0,
    "Contemporaneous",   "Interactive",    0,    0,    0,
    "Best lagged",       "Interactive",    1,    1,    1,
    "Burke 5-lag",       "Interactive",    5,    5,    5)

## ========================================================================== ##
## 1. Data, as in 3_lagged_climate.R -------------------------------------------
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

## Bewley difference terms d<j>_<v> = x_{t-j+1} - x_{t-j}, j = 1..max lag
LMAX <- max(MODELS$L_T, MODELS$L_P, MODELS$L_I)
Pdata <- Pdata %>% group_by(iso)
for (v in REGS_INTERACT) {
    Pdata <- Pdata %>% mutate("d1_{v}" := .data[[v]] - dplyr::lag(.data[[v]], 1))
    if (LMAX >= 2) for (j in 2:LMAX)
        Pdata <- Pdata %>% mutate("d{j}_{v}" := dplyr::lag(.data[[paste0("d1_", v)]], j - 1))
}
Pdata <- ungroup(Pdata)

## lag length of each regressor under a (L_T, L_P, L_I) structure
lag_of <- function(regs, L_T, L_P, L_I) {
    c(setNames(rep(L_T, 2), blk_T), setNames(rep(L_P, 2), blk_P),
      setNames(rep(L_I, 4), blk_I))[regs]
}
design_regs <- function(regs, lags) {
    c(regs, unlist(lapply(regs, function(v)
        if (lags[[v]] == 0) character(0) else paste0("d", seq_len(lags[[v]]), "_", v))))
}

## ========================================================================== ##
## 2. Estimators, copied from 3_lagged_climate.R -------------------------------
## ========================================================================== ##
run_afe <- function(dat, regs) {
    f <- as.formula(paste("logD_gdp ~", paste(c(regs, extra), collapse = " + ")))
    m <- plm(f, data = dat, index = c("iso", "year"),
             effect = "twoways", model = "within")
    V <- vcovHC(m, type = "HC0", cluster = "group")
    cat(sprintf("    AFE (k_climate = %d, obs = %d)\n", length(regs), nobs(m)))
    list(b = coef(m)[regs], vcov = V[regs, regs, drop = FALSE],
         nobs = nobs(m), iters = NA_integer_)
}

run_ife <- function(dat, regs, nfac = NFAC, tol = IFE_TOL, maxit = IFE_MAXIT) {
    nvar <- length(regs)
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
        idx <- ((i - 1) * t + 1):(i * t); sum(residf[idx]^2) }, numeric(1)) / tpcs
    d1 <- matrix(0, k, k)
    for (i in seq_len(n)) d1 <- d1 + insm[, , i] * eps2[i]
    d1 <- d1 / obs
    d0i <- solve(d0)
    Vfull <- d0i %*% d1 %*% d0i / obs
    b  <- setNames(as.vector(Bai2)[1:nvar], regs)
    V  <- Vfull[1:nvar, 1:nvar, drop = FALSE]; dimnames(V) <- list(regs, regs)

    cat(sprintf("    IFE %d iters (k_climate = %d, obs = %d)\n", it, nvar, obs))
    list(b = b, vcov = V, nobs = obs, iters = it)
}

## ========================================================================== ##
## 3. Fit the four models ------------------------------------------------------
## ========================================================================== ##
fits <- pmap(MODELS, function(model, spec, L_T, L_P, L_I) {
    regs <- regs_for(spec)
    lags <- lag_of(regs, L_T, L_P, L_I)
    cat(sprintf("  %-11s %-15s (%d, %d, %d)\n", spec, model, L_T, L_P, L_I))
    f <- if (EST == "AFE") run_afe(Pdata, design_regs(regs, lags))
         else run_ife(Pdata, design_regs(regs, lags))
    c(f, list(regs = regs, lags = lags))
})

## ========================================================================== ##
## 4. Bootstrap the 2100 impact, model x scenario ------------------------------
## ========================================================================== ##
draw_c <- function(chat, V, n) {
    V <- (V + t(V)) / 2
    ev <- eigen(V, symmetric = TRUE)
    ev$values[ev$values < 0] <- 0                  # PSD repair
    A <- ev$vectors %*% diag(sqrt(ev$values), length(ev$values))
    matrix(chat, n, length(chat), byrow = TRUE) +
        matrix(rnorm(n * length(chat)), n) %*% t(A)
}

## c -> beta_j for one variable's block (c_0, c_1, ..., c_L), as in 7_
c_to_beta <- function(cc, L) {
    if (L == 0) return(cc)
    b <- numeric(L + 1)
    b[1] <- cc[1] + cc[2]
    if (L >= 2) for (j in 1:(L - 1)) b[j + 1] <- -cc[j + 1] + cc[j + 2]
    b[L + 1] <- -cc[L + 1]
    b
}

## (max lag + 1) x M beta matrix; a block with a shorter lag has zero rows beyond it
beta_from_c <- function(cc, regs, lags) {
    B <- matrix(0, max(lags) + 1, length(regs), dimnames = list(NULL, regs))
    for (v in regs) {
        L  <- lags[[v]]
        cn <- c(v, if (L >= 1) paste0("d", seq_len(L), "_", v))
        B[seq_len(L + 1), v] <- c_to_beta(cc[cn], L)
    }
    B
}

jobs <- expand_grid(m = seq_len(nrow(MODELS)), ssp = SSPS)
res <- mclapply(seq_len(nrow(jobs)), function(j) {
    f   <- fits[[jobs$m[j]]]
    inp <- load_projection_inputs(jobs$ssp[j], root_dir)
    impact <- function(B) tail(global_delta(eta_matrix(inp$cl, B, f$regs),
                                            inp$G, inp$POP, inp$gp0), 1)
    pt <- impact(beta_from_c(f$b, f$regs, f$lags))
    set.seed(SEED)                                # same draws in every scenario
    D  <- draw_c(f$b, f$vcov, NDRAW); colnames(D) <- names(f$b)
    dd <- vapply(seq_len(NDRAW), function(b)
        impact(beta_from_c(D[b, ], f$regs, f$lags)), numeric(1))
    MODELS[jobs$m[j], ] %>%
        mutate(ssp = jobs$ssp[j], nobs = f$nobs, iters = f$iters,
               point = pt, median = median(dd),
               q05 = quantile(dd, .05), q95 = quantile(dd, .95),
               p_worse_than_50pct = mean(dd < -0.5))
}, mc.cores = min(16, nrow(jobs)))
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
summ <- bind_rows(res) %>%
    mutate(model = factor(model, levels = unique(MODELS$model))) %>%
    arrange(ssp, spec, model) %>%
    mutate(estimator = EST, model = as.character(model), .before = 1)

## ========================================================================== ##
## 5. Export -------------------------------------------------------------------
## ========================================================================== ##
stem <- paste0("bootstrap_selected_lags_", tolower(EST))
write_csv(summ, file.path(out_dir, paste0(stem, ".csv")))

pp <- function(x) round(100 * x, 1)
sink(file.path(out_dir, paste0(stem, ".txt")))
cat(sprintf("GLOBAL 2100 GDP IMPACT: %s, SELECTED LAGS vs CONTEMPORANEOUS\n", EST))
cat("===============================================================\n\n")
cat(sprintf("%s, stationary sample, 1,000 draws, BHM aggregation.\n\n",
            if (EST == "IFE") "Corrected IFE, tolerance 5e-4" else "AFE (plm, clustered HC0)"))
print(as.data.frame(summ %>% transmute(
    ssp, spec, model, lags = sprintf("(%d,%d,%d)", L_T, L_P, L_I), nobs, iters,
    point = pp(point), median = pp(median), q05 = pp(q05), q95 = pp(q95),
    p_worse_than_50pct = round(p_worse_than_50pct, 3))), row.names = FALSE)
sink()

cat(readLines(file.path(out_dir, paste0(stem, ".txt"))), sep = "\n")
