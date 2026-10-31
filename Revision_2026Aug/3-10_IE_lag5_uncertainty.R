## ========================================================================== ##
## Interactive vs Direct at (5, 5, 5): difference and analytic uncertainty -----
##
## Main specification: 5 lags of every climate term, stationary sample,
## 1971-2019 (the common window of the lag selection). The interactive (M8) and
## direct (M4) models are fitted separately on the same panel, so their
## coefficients are strongly dependent; the uncertainty of their DIFFERENCE
## needs the cross-model covariance. As in 3-1_joint_covariance.R, it is
## recovered by stacking the two models' per-country scores into one sandwich:
##   V_clu  clustered meat, sum_i s_i s_i' (arbitrary serial correlation
##          within a country); AFE and IFE
##   V_bai  Bai (2009) heteroskedastic meat (no serial correlation); IFE only,
##          reproduces the IFE standard errors used elsewhere
##
## Reports
##   1. GDP-weighted cumulative d g / d T (and at 10/50/90th pct T) for M8, M4
##      and M8 - M4, with joint SEs and, for contrast, SEs that wrongly treat
##      the two models as independent;
##   2. the between-model interactive contribution to the 2100 global GDP
##      impact, IE = delta^M8 - delta^M4, four SSPs, 1,000 joint draws;
##   3. timings of single fits, to cost a country (pairs) bootstrap.
##
## Out: output/IE_lag5_uncertainty_<tag>_{me,proj}.csv , IE_lag5_uncertainty_<tag>.txt
##      output/IE_lag5_fits_<tag>.rds  coefficients and joint covariances of the
##      5-lag and the contemporaneous (L = 0) models on the same observations,
##      read by 11_main_lag5.R
## ========================================================================== ##

suppressMessages({library(tidyverse); library(fixest)})
library(parallel)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source(file.path(root_dir, "Revision_2026Aug", "_projection_common.R"))
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")

## options: Rscript 3-10_IE_lag5_uncertainty.R [lag5|common10] [tol]
##   lag5      every observation with 5 lags available, 1971-2019 (default)
##   common10  every observation with 10 lags available, the sample of the
##             lag-selection figures (3-7, 3-8)
##   tol       IFE stopping tolerance; 5e-4 stops far from convergence at 5
##             lags, 1e-5 is within ~0.04 pp of 1e-6 (default 1e-5)
##   L         lags in the model (default 5). The SAMPLE is always defined by 5
##             lags (or 10 for common10), so e.g. L = 1 is estimated on exactly
##             the observations of the 5-lag model
##   impute    IFE fill of missing cells in the EM step: "corrected" (default;
##             cell (i, t) gets its own factor fit lambda_i'f_t) or "original"
##             (resid1[resid0 == 0] = LFact[resid0 == 0] as in Version_1/,
##             which indexes the T x N factor fit with the N x T mask, so a
##             missing cell gets the factor fit of another country-year);
##             "original" adds _origimpute to the output tag
## e.g. Rscript 3-10_IE_lag5_uncertainty.R lag5 1e-5 1
args      <- commandArgs(trailingOnly = TRUE)
SAMPLE    <- if (length(args) >= 1) args[1] else "lag5"
stopifnot(SAMPLE %in% c("lag5", "common10"))
L         <- if (length(args) >= 3) as.integer(args[3]) else 5
LS        <- 5                      # lags that define the estimation sample
WIN_START <- 1971
NFAC      <- 4
IFE_TOL   <- if (length(args) >= 2) as.numeric(args[2]) else 1e-5
IFE_MAXIT <- 200000
IFE_IMPUTE <- if (length(args) >= 4) args[4] else "corrected"
stopifnot(IFE_IMPUTE %in% c("corrected", "original"))
TAG       <- paste0("_", SAMPLE, if (L != LS) paste0("_L", L) else "",
                    "_tol", format(IFE_TOL, scientific = TRUE),
                    if (IFE_IMPUTE == "original") "_origimpute" else "")
NDRAW     <- 1000
SEED      <- 20260814
SSPS      <- c("SSP126", "SSP245", "SSP370", "SSP585")
RG        <- list(M8 = REGS_INTERACT, M4 = REGS_DIRECT)
TERMS     <- lapply(RG, function(r) c(r, as.vector(outer(paste0("l", 1:L, "_"), r, paste0))))

## ========================================================================== ##
## 1. Data ---------------------------------------------------------------------
## ========================================================================== ##
Pdata <- read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE) %>%
    arrange(iso, year) %>%
    mutate(tmp2 = tmp^2, pre2 = pre^2,
           tmp_pre = tmp*pre, tmp2_pre = tmp^2*pre,
           pre2_tmp = pre^2*tmp, tmp2_pre2 = tmp^2*pre^2)
n_iso <- n_distinct(Pdata$iso); n_year <- n_distinct(Pdata$year)
stopifnot(nrow(Pdata) == n_iso * n_year)

Pdata <- Pdata %>% group_by(iso)
for (v in REGS_INTERACT) for (k in seq_len(max(L, LS)))
    Pdata <- Pdata %>% mutate("l{k}_{v}" := dplyr::lag(.data[[v]], k))
Pdata <- ungroup(Pdata)

## common sample: both models on the same observations, 1971-2019; common10
## additionally needs 10 lags of climate (climate is missing whenever GDP is)
ok_rows <- complete.cases(Pdata[, c("logD_gdp", REGS_INTERACT,
                                    as.vector(outer(paste0("l", 1:LS, "_"), REGS_INTERACT, paste0)))]) &
    Pdata$year >= WIN_START
if (SAMPLE == "common10") {
    l10 <- Pdata %>% group_by(iso) %>%
        mutate(a = !is.na(dplyr::lag(tmp, 10)) & !is.na(dplyr::lag(pre, 10))) %>% pull(a)
    ok_rows <- ok_rows & l10
}
Pdata$logD_gdp[!ok_rows] <- NA

ttrend  <- diag(n_iso) %x% matrix(1:n_year, ncol = 1)
ttrend2 <- diag(n_iso) %x% matrix((1:n_year)^2, ncol = 1)
colnames(ttrend)  <- paste("T1", 1:n_iso, sep = "_")
colnames(ttrend2) <- paste("T2", 1:n_iso, sep = "_")
Pdata <- bind_cols(Pdata, as_tibble(ttrend), as_tibble(ttrend2))
extra <- c(colnames(ttrend), colnames(ttrend2))
Pdata <- Pdata %>% mutate(tt = rep(seq_len(n_year), times = n_iso), tt2 = tt^2, id = iso)

## evaluation points
Tq <- quantile(Pdata$tmp[ok_rows], c(.10, .50, .90))
Pm <- median(Pdata$pre[ok_rows])
avg_clim <- Pdata %>% filter(year %in% 2010:2019) %>% group_by(iso) %>%
    summarise(Tbar = mean(tmp, na.rm = TRUE), Pbar = mean(pre, na.rm = TRUE), .groups = "drop")
gdp_w <- read_csv("data/cntry_ann_climate_gdpKD_1961to2019.csv",
                  show_col_types = FALSE, na = "..") %>%
    filter(year %in% 2015:2019) %>% group_by(iso = ISO_C3) %>%
    summarise(gdp = mean(NY.GDP.MKTP.KD, na.rm = TRUE), .groups = "drop")
wset <- tibble(iso = unique(Pdata$iso[ok_rows])) %>%
    inner_join(avg_clim, by = "iso") %>% inner_join(gdp_w, by = "iso") %>%
    filter(is.finite(gdp)) %>% mutate(w = gdp / sum(gdp))

## ========================================================================== ##
## 2. Scores: AFE (FWL) and IFE (Bai), as in 3-1_joint_covariance.R ------------
## ========================================================================== ##
afe_scores <- function(dat, terms) {
    d  <- dat[complete.cases(dat[, c("logD_gdp", terms)]), ]
    fe <- "| id[tt, tt2] + year"
    m  <- feols(as.formula(paste("logD_gdp ~", paste(terms, collapse = " + "), fe)),
                data = d, notes = FALSE, warn = FALSE)
    Z <- vapply(terms, function(v)
        resid(feols(as.formula(paste(v, "~ 1", fe)), data = d, notes = FALSE, warn = FALSE)),
        numeric(nrow(d)))
    list(b = coef(m)[terms], bread = solve(crossprod(Z)), scale = 1,
         Z = Z, e = resid(m), iso = d$iso, obs = nrow(d), terms = terms)
}

ife_scores <- function(dat, regs, nfac = NFAC, tol = IFE_TOL, maxit = IFE_MAXIT,
                       scores = TRUE) {
    nvar <- length(regs)
    n <- n_distinct(dat$iso); t <- n_distinct(dat$year)
    M <- as.matrix(dat[, c("logD_gdp", regs, extra)])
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
        fill   <- if (IFE_IMPUTE == "original") LFact else t(matrix(LFact, nrow = t))
        resid1[resid0 == 0] <- fill[resid0 == 0]
        eiv    <- eigen(crossprod(resid1) / obs)
        Fmat   <- sqrt(t) * eiv$vectors[, 1:nfac]
        Lambda <- t((t(Fmat) %*% t(resid1)) / t)
        LFact  <- as.vector(Fmat %*% t(Lambda))
        it <- it + 1
        if (sqrt(sum((Bai2 - bit)^2)) <= tol || it >= maxit) break
    }
    b <- setNames(as.vector(Bai2)[1:nvar], regs)
    if (!scores) return(list(b = b, iters = it))

    mfh <- diag(t) - tcrossprod(Fmat) / t
    Aall <- A; Aall[is.na(Aall)] <- 0
    xpcar <- array(Aall[, -1, drop = FALSE], dim = c(t, n, k))
    for (j in seq_len(k)) xpcar[, , j] <- mfh %*% xpcar[, , j]
    aik <- Lambda %*% solve(crossprod(Lambda) / n) %*% t(Lambda)
    for (j in seq_len(k)) xpcar[, , j] <- xpcar[, , j] - (xpcar[, , j] %*% aik) / n
    Z <- matrix(xpcar, nrow = n * t, ncol = k); Z[bad, ] <- 0
    rm(xpcar, aik)
    e <- as.vector(YData - XData %*% Bai2 - LFact); e[bad] <- 0
    list(b = b, bread = solve(crossprod(Z) / obs), scale = obs, Z = Z, e = e,
         iso = dat$iso, obs = obs, tpcs = tpcs, terms = regs, keep = seq_len(nvar),
         iters = it)
}

country_scores <- function(f) rowsum(f$Z * f$e, f$iso)
blk <- function(A, B) {
    out <- matrix(0, nrow(A) + nrow(B), ncol(A) + ncol(B))
    out[seq_len(nrow(A)), seq_len(ncol(A))] <- A
    out[nrow(A) + seq_len(nrow(B)), ncol(A) + seq_len(ncol(B))] <- B
    out
}
bai_meat <- function(f8, f4) {
    n <- length(f8$tpcs); t <- nrow(f8$Z) / n
    k8 <- ncol(f8$Z); k4 <- ncol(f4$Z)
    O <- matrix(0, k8 + k4, k8 + k4)
    for (i in seq_len(n)) {
        idx <- ((i - 1) * t + 1):(i * t)
        Z8 <- f8$Z[idx, , drop = FALSE]; Z4 <- f4$Z[idx, , drop = FALSE]
        e8 <- f8$e[idx]; e4 <- f4$e[idx]
        s <- c(sum(e8*e8), sum(e8*e4), sum(e4*e4)) / max(f8$tpcs[i], 1)
        O[1:k8, 1:k8]           <- O[1:k8, 1:k8]           + crossprod(Z8)     * s[1]
        O[1:k8, k8 + 1:k4]      <- O[1:k8, k8 + 1:k4]      + crossprod(Z8, Z4) * s[2]
        O[k8 + 1:k4, k8 + 1:k4] <- O[k8 + 1:k4, k8 + 1:k4] + crossprod(Z4)     * s[3]
    }
    O[k8 + 1:k4, 1:k8] <- t(O[1:k8, k8 + 1:k4])
    O / f8$obs
}
joint_V <- function(f8, f4) {
    stopifnot(f8$obs == f4$obs)
    S  <- cbind(country_scores(f8), country_scores(f4))
    k8 <- ncol(f8$Z)
    B  <- blk(f8$bread, f4$bread)
    sc <- if (f8$scale == 1) 1 else f8$obs
    Vc <- B %*% (crossprod(S) / sc) %*% B / sc
    Vb <- if (is.null(f8$tpcs)) NULL else B %*% bai_meat(f8, f4) %*% B / f8$obs
    i8 <- if (is.null(f8$keep)) seq_along(f8$terms) else f8$keep
    i4 <- if (is.null(f4$keep)) seq_along(f4$terms) else f4$keep
    sel <- c(i8, k8 + i4)
    nmv <- c(paste0("M8.", f8$terms[i8]), paste0("M4.", f4$terms[i4]))
    lab <- function(V) { V <- V[sel, sel, drop = FALSE]; dimnames(V) <- list(nmv, nmv); V }
    list(V_clu = lab(Vc), V_bai = if (is.null(Vb)) NULL else lab(Vb),
         b = c(setNames(f8$b, paste0("M8.", names(f8$b))),
               setNames(f4$b, paste0("M4.", names(f4$b)))))
}

## ========================================================================== ##
## 3. Fit both specifications under both estimators ----------------------------
## ========================================================================== ##
JV <- list(); timing <- list()
for (est in c("AFE", "IFE")) {
    f <- lapply(names(RG), function(m) {
        t0 <- Sys.time()
        x <- if (est == "AFE") afe_scores(Pdata, TERMS[[m]]) else ife_scores(Pdata, TERMS[[m]])
        timing[[paste(est, m, "with SE")]] <<- as.numeric(Sys.time() - t0, units = "secs")
        x
    })
    names(f) <- names(RG)
    JV[[est]] <- joint_V(f$M8, f$M4)
    cat(sprintf("  %s: obs %d, IFE iters %s\n", est, f$M8$obs,
                paste(c(f$M8$iters, f$M4$iters), collapse = "/")))
}

## contemporaneous (L = 0) models on the SAME observations, for comparison
JV0 <- list()
for (est in c("AFE", "IFE")) {
    f0 <- lapply(names(RG), function(m)
        if (est == "AFE") afe_scores(Pdata, RG[[m]]) else ife_scores(Pdata, RG[[m]]))
    names(f0) <- names(RG)
    JV0[[est]] <- joint_V(f0$M8, f0$M4)
}

## ========================================================================== ##
## 4. Cumulative effects and their difference ----------------------------------
## ========================================================================== ##
grad_T <- function(Tv, Pv, regs) c(tmp = 1, tmp2 = 2*Tv, pre = 0, pre2 = 0,
    tmp_pre = Pv, tmp2_pre = 2*Tv*Pv, pre2_tmp = Pv^2, tmp2_pre2 = 2*Tv*Pv^2)[regs]
## weight vector over the stacked coefficients for model m (other model zero)
wvec <- function(jv, m, g) {
    w <- setNames(numeric(length(jv$b)), names(jv$b))
    for (v in RG[[m]]) w[paste0(m, ".", c(v, paste0("l", 1:L, "_", v)))] <- g[[v]]
    w
}
gw <- function(m) Reduce(`+`, Map(function(Tv, Pv, w) w * grad_T(Tv, Pv, RG[[m]]),
                                  wset$Tbar, wset$Pbar, wset$w))
pts <- c(list(`GDP-weighted` = NULL), setNames(as.list(Tq), paste0("T ", names(Tq), " (", round(Tq, 1), "C)")))

me <- map_dfr(names(JV), function(est) {
    jv <- JV[[est]]
    imap_dfr(pts, function(Tv, nm) {
        w8 <- wvec(jv, "M8", if (is.null(Tv)) gw("M8") else grad_T(Tv, Pm, RG$M8))
        w4 <- wvec(jv, "M4", if (is.null(Tv)) gw("M4") else grad_T(Tv, Pm, RG$M4))
        wd <- w8 - w4
        se <- function(w, V) sqrt(drop(t(w) %*% V %*% w))
        V  <- if (est == "IFE") jv$V_bai else jv$V_clu
        tibble(estimator = est, point = nm,
               M8 = sum(w8 * jv$b), M8_se = se(w8, V),
               M4 = sum(w4 * jv$b), M4_se = se(w4, V),
               diff = sum(wd * jv$b),
               diff_se_joint = se(wd, V),
               diff_se_joint_clu = se(wd, jv$V_clu),
               diff_se_indep = sqrt(se(w8, V)^2 + se(w4, V)^2))
    })
})

## ========================================================================== ##
## 5. Between-model IE on the 2100 projection, joint draws ---------------------
## ========================================================================== ##
draw_joint <- function(b, V, n) {
    V <- (V + t(V)) / 2
    ev <- eigen(V, symmetric = TRUE); ev$values[ev$values < 0] <- 0
    A <- ev$vectors %*% diag(sqrt(ev$values), length(ev$values))
    D <- matrix(b, n, length(b), byrow = TRUE) + matrix(rnorm(n * length(b)), n) %*% t(A)
    colnames(D) <- names(b); D
}
B_of <- function(bb, m) {
    regs <- RG[[m]]
    B <- matrix(0, L + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- bb[paste0(m, ".", regs)]
    for (j in 1:L) B[j + 1, ] <- bb[paste0(m, ".l", j, "_", regs)]
    B
}
jobs <- expand_grid(est = names(JV), meat = c("V_bai", "V_clu"), ssp = SSPS) %>%
    filter(!(est == "AFE" & meat == "V_bai"))
proj <- mclapply(seq_len(nrow(jobs)), function(r) {
    jv  <- JV[[jobs$est[r]]]; V <- jv[[jobs$meat[r]]]
    inp <- load_projection_inputs(jobs$ssp[r], root_dir)
    dlt <- function(bb, m) tail(global_delta(eta_matrix(inp$cl, B_of(bb, m), RG[[m]]),
                                             inp$G, inp$POP, inp$gp0), 1)
    set.seed(SEED)
    D <- draw_joint(jv$b, V, NDRAW)
    d8 <- apply(D, 1, dlt, m = "M8"); d4 <- apply(D, 1, dlt, m = "M4")
    ie <- d8 - d4
    tibble(estimator = jobs$est[r], meat = jobs$meat[r], ssp = jobs$ssp[r],
           M8 = dlt(jv$b, "M8"), M4 = dlt(jv$b, "M4"), IE = dlt(jv$b, "M8") - dlt(jv$b, "M4"),
           IE_median = median(ie), IE_q05 = quantile(ie, .05), IE_q95 = quantile(ie, .95),
           IE_sd = sd(ie), p_IE_pos = mean(ie > 0), sd_M8 = sd(d8))
}, mc.cores = nrow(jobs))
stopifnot(!vapply(proj, inherits, logical(1), "try-error"))
proj <- bind_rows(proj)

## ========================================================================== ##
## 6. Timing for a country (pairs) bootstrap -----------------------------------
## ========================================================================== ##
## a bootstrap refit needs coefficients only (no sandwich); time point-estimate
## fits on a resampled panel in which each drawn country gets its own id
if (L == LS) {                      # timing only for the main lag length
set.seed(1)
draw_iso <- sample(unique(Pdata$iso), replace = TRUE)
Pb <- map_dfr(seq_along(draw_iso), function(k)
    Pdata %>% filter(iso == draw_iso[k]) %>% mutate(iso = sprintf("b%03d", k), id = iso)) %>%
    select(-all_of(extra))
tb <- diag(n_iso) %x% matrix(1:n_year, ncol = 1); tb2 <- diag(n_iso) %x% matrix((1:n_year)^2, ncol = 1)
colnames(tb) <- extra[1:n_iso]; colnames(tb2) <- extra[n_iso + 1:n_iso]
Pb <- bind_cols(Pb, as_tibble(tb), as_tibble(tb2))
for (m in names(RG)) {
    t0 <- Sys.time()
    feols(as.formula(paste("logD_gdp ~", paste(TERMS[[m]], collapse = " + "), "| id[tt, tt2] + year")),
          data = Pb, notes = FALSE, warn = FALSE)
    timing[[paste("AFE", m, "bootstrap refit")]] <- as.numeric(Sys.time() - t0, units = "secs")
    for (tol in c(5e-4, 1e-5)) {
        t0 <- Sys.time()
        x <- ife_scores(Pb, TERMS[[m]], tol = tol, maxit = 200000, scores = FALSE)
        timing[[sprintf("IFE %s bootstrap refit tol=%g (%d iters)", m, tol, x$iters)]] <-
            as.numeric(Sys.time() - t0, units = "secs")
    }
}
}
timing <- tibble(task = names(timing), seconds = unlist(timing))

## ========================================================================== ##
## 7. Export -------------------------------------------------------------------
## ========================================================================== ##
saveRDS(list(JV = JV, JV0 = JV0, RG = RG, L = L, sample = SAMPLE, tol = IFE_TOL,
             nobs = sum(ok_rows), countries = n_distinct(Pdata$iso[ok_rows]),
             years = range(Pdata$year[ok_rows]), Tq = Tq, Pm = Pm, wset = wset),
        file.path(out_dir, paste0("IE_lag5_fits", TAG, ".rds")))
write_csv(me,   file.path(out_dir, paste0("IE_lag5_uncertainty_me", TAG, ".csv")))
write_csv(proj, file.path(out_dir, paste0("IE_lag5_uncertainty_proj", TAG, ".csv")))
sink(file.path(out_dir, paste0("IE_lag5_uncertainty", TAG, ".txt")))
cat(sprintf("INTERACTIVE (M8) vs DIRECT (M4) WITH %d LAG(S): DIFFERENCE AND UNCERTAINTY\n", L))
cat("========================================================================\n\n")
cat(sprintf("Stationary sample, %d-2019, %s, %d obs, same observations for both models; IFE tol %g.\n",
            WIN_START, if (SAMPLE == "common10") "10 lags available" else "5 lags available",
            sum(ok_rows), IFE_TOL))
cat("IFE SEs: Bai meat (V_bai); AFE SEs: clustered meat (V_clu).\n\n")
cat("--- 1. Cumulative d g / d T (pp per C) ---\n")
print(as.data.frame(me %>% mutate(across(where(is.double), ~round(100 * .x, 3)))), row.names = FALSE)
cat("\n--- 2. Between-model IE on the 2100 global impact (%), 1,000 joint draws ---\n")
print(as.data.frame(proj %>% mutate(across(c(M8, M4, IE, IE_median, IE_q05, IE_q95, IE_sd, sd_M8),
                                           ~round(100 * .x, 1)), p_IE_pos = round(p_IE_pos, 3))),
      row.names = FALSE)
cat("\n--- 3. Timing (seconds, one fit) ---\n")
print(as.data.frame(timing %>% mutate(seconds = round(seconds, 2))), row.names = FALSE)
sink()
cat(readLines(file.path(out_dir, paste0("IE_lag5_uncertainty", TAG, ".txt"))), sep = "\n")
