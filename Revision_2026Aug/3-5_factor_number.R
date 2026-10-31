## ========================================================================== ##
## Number of factors: Bai-Ng information criteria and eigenvalue-ratio tests ---
##
## Model: IFE, Interactive specification, (L_T, L_P, L_I) = (1, 1, 1), with
## country quadratic trends and two-way FE, as in 3-4_ife111_sample_comparison.R.
##
## (a) Bai & Ng (2002) on the IFE fit (Bai 2009, sec. 9): for r = 0..RMAX fit the
##     model with r factors and set V(r) = SSR(r) / obs. With C2 = min(N, T),
##       IC_p1 = ln V(r) + r (N+T)/(NT) ln(NT/(N+T))
##       IC_p2 = ln V(r) + r (N+T)/(NT) ln(C2)
##       IC_p3 = ln V(r) + r ln(C2)/C2
##       PC_p1 = V(r) + r V(RMAX) (N+T)/(NT) ln(NT/(N+T))     (PC_p2 likewise)
##     NT is the number of observed cells, since the panel is unbalanced.
##
## (b) Ahn & Horenstein (2013) ER and GR on the residuals W = Y - X b_hat, with
##     b_hat from the RMAX-factor fit (consistent when r is overstated; Moon &
##     Weidner 2015). The eigenvalues need a COMPLETE matrix, and filling the
##     gaps with factor fits would build the factor structure in by construction
##     (see the eigenvalue diagnostic), so W is taken on BALANCED blocks only:
##     the countries observed in every year of the window, re-demeaned by
##     country and year inside the block. mu_k = k-th eigenvalue of W'W/(N_b T_b),
##       ER(k) = mu_k / mu_{k+1}
##       GR(k) = ln(V_{k-1}/V_k) / ln(V_k/V_{k+1}),   V_k = sum_{j>k} mu_j
##     with the mock eigenvalue mu_0 = V_0 / ln(min(N_b, T_b)) so k = 0 is allowed.
##     The standard Bai-Ng IC on the block's own PCA is reported alongside.
##
## Samples: Stationary (122), Stationary 1970+ (common lag-selection sample),
## Full (170), Full >= 15 usable years (168).
##
## Out: output/factor_number_ic.csv , _eigen.csv , factor_number.txt
## ========================================================================== ##

suppressMessages(library(tidyverse))
library(haven); library(parallel)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")

RMAX      <- 8
KMAX      <- 8        # largest k tested by ER / GR
IFE_TOL   <- 1e-5
IFE_MAXIT <- 20000
MIN_YEARS <- 15       # minimum usable years for the "Full >= 15" sample
LMAX_COMMON <- 8
N_CORES   <- 12
WINDOWS   <- list(c(1970, 2019), c(1995, 2019))   # balanced blocks for ER / GR

blk_T <- c("tmp", "tmp2")
blk_P <- c("pre", "pre2")
blk_I <- c("tmp_pre", "tmp2_pre", "pre2_tmp", "tmp2_pre2")
level <- c(blk_T, blk_P, blk_I)
regs  <- c(level, paste0("d1_", level))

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

stat_raw <- read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE)
full_raw <- read_dta("data/GDP_reg_panelData_full_sample.dta") %>%
    mutate(iso = as.character(iso)) %>%
    filter(iso != "KIR") %>%
    rename(logD_gdp = logd_gdp)

stat <- prep_panel(stat_raw)
full <- prep_panel(full_raw)

stat_common <- stat
lag_ok <- complete.cases(stat_common[, paste0("d", LMAX_COMMON, "_", level)])
stat_common$logD_gdp[!lag_ok] <- NA

## drop short series BEFORE building trends, so no all-zero trend columns remain
n_use <- full %>% group_by(iso) %>%
    summarise(n = sum(!is.na(logD_gdp) & complete.cases(pick(all_of(regs)))))
full_min <- full_raw %>% filter(iso %in% n_use$iso[n_use$n >= MIN_YEARS]) %>%
    prep_panel()

samples <- list("Stationary"        = stat,
                "Stationary, 1970+" = stat_common,
                "Full"              = full)
samples[[sprintf("Full, >=%d yrs", MIN_YEARS)]] <- full_min

## ========================================================================== ##
## 2. IFE with r factors -------------------------------------------------------
## ========================================================================== ##
## as in 3-4_ife111_sample_comparison.R, point estimates only; r = 0 is the
## two-way FE + trends regression. Returns SSR and the residual Y - X b on the
## (two-way demeaned) observed cells.
run_ife_r <- function(dat, regs, nfac, tol = IFE_TOL, maxit = IFE_MAXIT) {
    extra <- grep("^T[12]_", names(dat), value = TRUE)
    n <- n_distinct(dat$iso); t <- n_distinct(dat$year)

    M <- as.matrix(dat[, c("logD_gdp", regs, extra)])
    bad <- rowSums(is.na(M)) > 0
    M[bad, ] <- NA
    ok <- !bad; obs <- sum(ok)
    iso_i <- rep(1:n, each = t); year_i <- rep(1:t, times = n)

    M0 <- M; M0[bad, ] <- 0
    mean_i <- rowsum(M0, iso_i)  / pmax(as.vector(rowsum(as.numeric(ok), iso_i)), 1)
    mean_t <- rowsum(M0, year_i) / pmax(as.vector(rowsum(as.numeric(ok), year_i)), 1)
    mean_g <- colSums(M0) / obs
    A <- M - mean_i[iso_i, , drop = FALSE] - mean_t[year_i, , drop = FALSE] +
        matrix(mean_g, nrow = nrow(M), ncol = ncol(M), byrow = TRUE)

    XData <- A[, -1, drop = FALSE]; XData[is.na(XData)] <- 0
    YData <- A[,  1];               YData[is.na(YData)] <- 0

    Bai1 <- solve(crossprod(XData))
    Bai2 <- Bai1 %*% crossprod(XData, YData)
    it <- 0
    LFact <- numeric(n * t)

    if (nfac > 0) {
        resid  <- YData - XData %*% Bai2
        resid0 <- t(matrix(resid, nrow = t))
        eiv    <- eigen(crossprod(resid0) / obs)
        Fmat   <- sqrt(t) * eiv$vectors[, 1:nfac, drop = FALSE]
        Lambda <- t((t(Fmat) %*% t(resid0)) / t)
        LFact  <- as.vector(Fmat %*% t(Lambda))
        repeat {
            bit <- Bai2
            YData0 <- YData - LFact; YData0[bad] <- 0
            Bai2   <- Bai1 %*% crossprod(XData, YData0)
            resid  <- YData - XData %*% Bai2
            resid1 <- t(matrix(resid, nrow = t))
            resid1[resid0 == 0] <- t(matrix(LFact, nrow = t))[resid0 == 0]
            eiv    <- eigen(crossprod(resid1) / obs)
            Fmat   <- sqrt(t) * eiv$vectors[, 1:nfac, drop = FALSE]
            Lambda <- t((t(Fmat) %*% t(resid1)) / t)
            LFact  <- as.vector(Fmat %*% t(Lambda))
            it <- it + 1
            if (sqrt(sum((Bai2 - bit)^2)) <= tol || it >= maxit) break
        }
    }

    e  <- as.vector(YData - XData %*% Bai2)          # Y - X b, before factors
    ef <- e - LFact; ef[bad] <- 0
    list(ssr = sum(ef^2), obs = obs, n = n_distinct(dat$iso[ok]),
         t = n_distinct(dat$year[ok]), iters = it, converged = it < maxit,
         b = setNames(as.vector(Bai2)[seq_along(regs)], regs),
         W = tibble(iso = dat$iso, year = dat$year, w = ifelse(bad, NA, e)))
}

## ========================================================================== ##
## 3. Fit r = 0..RMAX in every sample ------------------------------------------
## ========================================================================== ##
jobs <- expand_grid(sample = names(samples), r = 0:RMAX)
t0 <- Sys.time()
fits <- mclapply(seq_len(nrow(jobs)), function(j) {
    run_ife_r(samples[[jobs$sample[j]]], regs, jobs$r[j])
}, mc.cores = N_CORES)
stopifnot(!vapply(fits, inherits, logical(1), "try-error"))
cat(sprintf("fitted %d models in %.1f min\n", nrow(jobs),
            as.numeric(Sys.time() - t0, units = "mins")))

## ---- (a) Bai-Ng on the IFE fits ------------------------------------------------
ic <- jobs %>%
    mutate(ssr   = map_dbl(fits, "ssr"),   obs = map_int(fits, "obs"),
           N     = map_int(fits, "n"),     T   = map_int(fits, "t"),
           iters = map_dbl(fits, "iters"), converged = map_lgl(fits, "converged"),
           V     = ssr / obs) %>%
    group_by(sample) %>%
    mutate(C2  = pmin(N, T),
           pen1 = (N + T) / obs * log(obs / (N + T)),
           pen2 = (N + T) / obs * log(C2),
           pen3 = log(C2) / C2,
           IC_p1 = log(V) + r * pen1,
           IC_p2 = log(V) + r * pen2,
           IC_p3 = log(V) + r * pen3,
           PC_p1 = V + r * V[r == RMAX] * pen1,
           PC_p2 = V + r * V[r == RMAX] * pen2) %>%
    ungroup()

ic_choice <- ic %>%
    group_by(sample) %>%
    summarise(across(c(IC_p1, IC_p2, IC_p3, PC_p1, PC_p2), ~ r[which.min(.x)]),
              .groups = "drop")

## ---- (b) ER / GR on balanced blocks of W = Y - X b(RMAX) ------------------------
eig_block <- function(W, window) {
    Wb <- W %>% filter(year >= window[1], year <= window[2])
    full_iso <- Wb %>% group_by(iso) %>%
        summarise(complete = all(!is.na(w)) & n() == diff(window) + 1) %>%
        filter(complete) %>% pull(iso)
    Wm <- Wb %>% filter(iso %in% full_iso) %>%
        pivot_wider(names_from = iso, values_from = w) %>%
        arrange(year) %>% select(-year) %>% as.matrix()     # T_b x N_b
    Wm <- sweep(Wm, 2, colMeans(Wm))                           # country means
    Wm <- sweep(Wm, 1, rowMeans(Wm))                           # year means
    Tb <- nrow(Wm); Nb <- ncol(Wm)
    mu <- eigen(crossprod(Wm) / (Nb * Tb), only.values = TRUE)$values
    mu <- mu[seq_len(min(Nb, Tb) - 2)]                         # drop the demeaning zeros
    list(mu = mu, Nb = Nb, Tb = Tb)
}

ahn_horenstein <- function(mu, Nb, Tb, kmax = KMAX) {
    m   <- min(Nb, Tb)
    V   <- rev(cumsum(rev(mu)))                    # V[k+1] = sum_{j>k} mu_j
    mu0 <- V[1] / log(m)                           # mock eigenvalue for k = 0
    muk <- c(mu0, mu)                              # muk[k+1] = mu_k, k = 0..
    Vk  <- c(V, 0)                                 # Vk[k+1] = V_k
    k   <- 0:kmax
    ER  <- muk[k + 1] / muk[k + 2]
    GR  <- vapply(k, function(kk) {
        Vm1 <- if (kk == 0) V[1] + mu0 else Vk[kk]
        log(Vm1 / Vk[kk + 1]) / log(Vk[kk + 1] / Vk[kk + 2])
    }, numeric(1))
    ## Bai-Ng IC on the block's own PCA, V(k)/(N T) per cell
    Vpc <- Vk[k + 1] * 1                            # mu already scaled by 1/(N T)
    pen <- (Nb + Tb) / (Nb * Tb) * log(Nb * Tb / (Nb + Tb))
    tibble(k = k, mu_k = muk[k + 1], ER = ER, GR = GR,
           IC_p1_block = log(Vpc) + k * pen)
}

eig <- map_dfr(names(samples), function(nm) {
    W <- fits[[which(jobs$sample == nm & jobs$r == RMAX)]]$W
    map_dfr(WINDOWS, function(win) {
        eb <- eig_block(W, win)
        ahn_horenstein(eb$mu, eb$Nb, eb$Tb) %>%
            mutate(sample = nm, window = sprintf("%d-%d", win[1], win[2]),
                   N_block = eb$Nb, T_block = eb$Tb, .before = 1)
    })
})

eig_choice <- eig %>%
    group_by(sample, window, N_block, T_block) %>%
    summarise(ER = k[which.max(ER)], GR = k[which.max(GR)],
              IC_p1_block = k[which.min(IC_p1_block)], .groups = "drop")

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(ic,  file.path(out_dir, "factor_number_ic.csv"))
write_csv(eig, file.path(out_dir, "factor_number_eigen.csv"))

sink(file.path(out_dir, "factor_number.txt"))
cat("NUMBER OF FACTORS: IFE Interactive (1,1,1), four samples\n")
cat("=========================================================\n\n")
cat("--- (a) Bai-Ng criteria on the IFE fit: selected r (0..", RMAX, ") ---\n", sep = "")
print(as.data.frame(ic_choice), row.names = FALSE)
cat("\n--- (b) Ahn-Horenstein ER / GR and block PCA IC_p1: selected k (0..",
    KMAX, ") ---\n", sep = "")
cat("    balanced blocks of W = Y - X b(r = ", RMAX, ")\n", sep = "")
print(as.data.frame(eig_choice), row.names = FALSE)

cat("\n\n--- (a) detail: V(r) = SSR/obs, criteria, convergence ---\n")
print(as.data.frame(ic %>% select(sample, r, obs, N, T, iters, converged, V,
                                  IC_p1, IC_p2, IC_p3, PC_p1, PC_p2) %>%
                        mutate(across(c(V, IC_p1, IC_p2, IC_p3, PC_p1, PC_p2),
                                      ~signif(.x, 6)))), row.names = FALSE)
cat("\n\n--- (b) detail: eigenvalues and ratios ---\n")
print(as.data.frame(eig %>% mutate(across(c(mu_k, ER, GR, IC_p1_block),
                                          ~signif(.x, 4)))), row.names = FALSE)
sink()

cat("\n--- Bai-Ng (IFE) ---\n");  print(as.data.frame(ic_choice), row.names = FALSE)
cat("\n--- ER / GR (blocks) ---\n"); print(as.data.frame(eig_choice), row.names = FALSE)
cat("\nWritten to output/factor_number_*.csv and factor_number.txt\n")
