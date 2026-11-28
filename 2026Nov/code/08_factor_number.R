## ========================================================================== ##
## Number of factors on the main sample, L = 5 ---------------------------------
##
## The number of factors r of the main specification: IFE, Interactive, 5
## plain lags of every climate term, on the main sample of 07_main_fits.R (the
## 112 countries observed in at least 75% of the 58 years from 1962 to 2019,
## all years with 5 lags available). Section 2.1 of the paper quotes the
## Bai-Ng choices (IC_p2 selects 2, IC_p1 selects 5) and the sensitivity of
## the results to r. The iteration cap is that of the main fits
## (_estimators.R).
##
## (a) Bai & Ng (2002) IC_p1..p3, PC_p1..p2 on the IFE fit, r = 0..RMAX.
## (b) Ahn & Horenstein (2013) ER / GR on balanced blocks of W = Y - X b(RMAX).
## (c) Sensitivity of the results to r, with the main estimator (run_ife of
##     _estimators.R, Bai's covariance): cumulative d g / d T at the 10/50/90th
##     percentile temperature of the main sample (median P) and GDP-weighted,
##     as 03_lag_stabilization.R; the 2100 global GDP impact under SSP585
##     (obs_ar6 climate, as 12_global_damage.R); and the country carrying the
##     largest loading share of each factor.
## The r = 4 fit must reproduce the IFE coefficients of output/main_fits.rds.
##
## Usage: Rscript code/08_factor_number.R
## In : output/main_fits.rds          (07_main_fits.R; check only)
##      output/climate_ar6_scale.csv  (01_climate_ar6_scale.R)
## Out: output/factor_number_main_{ic,eigen,sens}.csv , factor_number_main.txt
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample --------------------------------------------------------------
## ========================================================================== ##
source("../src/_setup.R")
source(file.path(root_dir, "code", "_main_sample.R"))

RMAX   <- 8
KMAX   <- 8                            # largest k tested by ER / GR
L_MAIN <- 5
NFAC_MAIN <- NFAC                      # the choice under test (_estimators.R)

regs  <- regs_for("Interactive")
L     <- L_MAIN
terms <- c(regs, as.vector(outer(paste0("l", 1:L_MAIN, "_"), regs, paste0)))
d     <- make_sample(regs, L_MAIN)
yrs   <- sort(unique(d$year[!is.na(d$logD_gdp)]))
WINDOWS <- list(c(min(yrs), 2019), c(1995, 2019))   # balanced blocks for ER / GR

## ========================================================================== ##
## 2. IFE with r factors and the eigenvalue-ratio tests ------------------------
## ========================================================================== ##
## IFE with r factors, point estimates only; r = 0 is the two-way FE + trends
## regression. Returns SSR and the residual Y - X b on the (two-way demeaned)
## observed cells.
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

## ---- eigenvalue-ratio tests on balanced blocks of W = Y - X b --------------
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

## ========================================================================== ##
## 3. Fit r = 0..RMAX ----------------------------------------------------------
## ========================================================================== ##
## run_ife_r (section 2) for the criteria, run_ife (_estimators.R) for the
## standard errors and the factor loadings; both are the same iteration,
## checked below
jobs <- bind_rows(tibble(fn = "crit", r = 0:RMAX), tibble(fn = "main", r = 1:RMAX))
t0 <- Sys.time()
res <- mclapply(seq_len(nrow(jobs)), function(j) {
    r <- jobs$r[j]
    f <- if (jobs$fn[j] == "crit") run_ife_r(d, terms, r, tol = IFE_TOL, maxit = IFE_MAXIT) else
        run_ife(d, nfac = r, tol = IFE_TOL, maxit = IFE_MAXIT)
    c(f, list(r = r))
}, mc.cores = 16, mc.preschedule = FALSE)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
crit <- res[jobs$fn == "crit"]
main <- res[jobs$fn == "main"]
cat(sprintf("fitted %d models in %.1f min (%d obs, %d countries, %d-%d)\n", nrow(jobs),
            as.numeric(Sys.time() - t0, units = "mins"), crit[[1]]$obs, crit[[1]]$n,
            min(yrs), max(yrs)))

## the two routines agree, and r = NFAC_MAIN reproduces the main fit
dev_fn <- max(map2_dbl(crit[-1], main, ~ max(abs(.x$b[terms] - .y$b[terms]))))
f_main <- readRDS(file.path(out_dir, "main_fits.rds"))[[sprintf("Interactive | L=%d | IFE", L_MAIN)]]
dev_main <- max(abs(main[[NFAC_MAIN]]$b[terms] - f_main$b[terms]))
cat(sprintf("run_ife_r vs run_ife: max |diff b| = %.1e; r = %d vs main_fits.rds: %.1e\n",
            dev_fn, NFAC_MAIN, dev_main))
stopifnot(dev_fn < 1e-8, dev_main < 1e-10)

## ========================================================================== ##
## 4. Criteria -----------------------------------------------------------------
## ========================================================================== ##
## ---- (a) Bai-Ng on the IFE fits ------------------------------------------------
ic <- tibble(r = 0:RMAX) %>%
    mutate(ssr   = map_dbl(crit, "ssr"),   obs = map_int(crit, "obs"),
           N     = map_int(crit, "n"),     T   = map_int(crit, "t"),
           iters = map_dbl(crit, "iters"), converged = map_lgl(crit, "converged"),
           V     = ssr / obs,
           C2  = pmin(N, T),
           pen1 = (N + T) / obs * log(obs / (N + T)),
           pen2 = (N + T) / obs * log(C2),
           pen3 = log(C2) / C2,
           IC_p1 = log(V) + r * pen1,
           IC_p2 = log(V) + r * pen2,
           IC_p3 = log(V) + r * pen3,
           PC_p1 = V + r * V[r == RMAX] * pen1,
           PC_p2 = V + r * V[r == RMAX] * pen2)

ic_choice <- ic %>%
    summarise(across(c(IC_p1, IC_p2, IC_p3, PC_p1, PC_p2), ~ r[which.min(.x)]))

## ---- (b) ER / GR on balanced blocks of W = Y - X b(RMAX) ------------------------
W   <- crit[[RMAX + 1]]$W
eig <- map_dfr(WINDOWS, function(win) {
    eb <- eig_block(W, win)
    ahn_horenstein(eb$mu, eb$Nb, eb$Tb) %>%
        mutate(window = sprintf("%d-%d", win[1], win[2]),
               N_block = eb$Nb, T_block = eb$Tb, .before = 1)
})

eig_choice <- eig %>%
    group_by(window, N_block, T_block) %>%
    summarise(ER = k[which.max(ER)], GR = k[which.max(GR)],
              IC_p1_block = k[which.min(IC_p1_block)], .groups = "drop")

## ========================================================================== ##
## 5. Sensitivity of the results to r ------------------------------------------
## ========================================================================== ##
inp <- load_projection_inputs("SSP585", root_dir, climate = "obs_ar6")

B_of <- function(b) {
    B <- matrix(0, L_MAIN + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- b[regs]
    for (j in 1:L_MAIN) B[j + 1, ] <- b[paste0("l", j, "_", regs)]
    B
}

## cumulative effect for gradient g: same gradient on every lag
cum_me <- function(f, g) {
    w <- setNames(numeric(length(terms)), terms)
    for (v in regs) w[c(v, paste0("l", 1:L_MAIN, "_", v))] <- g[[v]]
    c(est = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))
}

pts  <- c(setNames(as.list(Tq), sprintf("%s (%.1f C)", names(Tq), Tq)), list(`GDP-weighted` = NA))
sens <- map_dfr(main, function(f) {
    me <- imap_dfr(pts, function(Tv, nm) {
        x <- cum_me(f, if (nm == "GDP-weighted") g_w else grad_T(Tv, Pm))
        tibble(point = nm, est = x[["est"]], se = x[["se"]])
    })
    imp <- tail(global_delta(eta_matrix(inp$cl, B_of(f$b), regs),
                             inp$G, inp$POP, inp$gp0), 1)
    bind_rows(me, tibble(point = "2100 impact SSP585", est = imp, se = NA_real_)) %>%
        mutate(r = f$r, iters = f$iters, converged = f$iters < IFE_MAXIT,
               max_loading_share = max(f$fac_top$top_share),
               top_countries = paste(sprintf("%s %.0f%%", f$fac_top$top_iso,
                                             100 * f$fac_top$top_share), collapse = ", "),
               .before = 1)
})

## ========================================================================== ##
## 6. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(ic,   file.path(out_dir, "factor_number_main_ic.csv"))
write_csv(eig,  file.path(out_dir, "factor_number_main_eigen.csv"))
write_csv(sens, file.path(out_dir, "factor_number_main_sens.csv"))

options(width = 200)
sink(file.path(out_dir, "factor_number_main.txt"))
cat(sprintf("NUMBER OF FACTORS: IFE Interactive, L = %d, main sample\n", L_MAIN))
cat("=================================================\n\n")
cat(sprintf("%d countries, %d obs, %d-%d; IFE tol %g, max %d iterations; main fits use r = %d\n\n",
            crit[[1]]$n, crit[[1]]$obs, min(yrs), max(yrs), IFE_TOL, IFE_MAXIT, NFAC_MAIN))
cat("--- (a) Bai-Ng criteria on the IFE fit: selected r (0..", RMAX, ") ---\n", sep = "")
print(as.data.frame(ic_choice), row.names = FALSE)
cat("\n--- (b) Ahn-Horenstein ER / GR and block PCA IC_p1: selected k (0..",
    KMAX, ") ---\n", sep = "")
cat("    balanced blocks of W = Y - X b(r = ", RMAX, ")\n", sep = "")
print(as.data.frame(eig_choice), row.names = FALSE)

cat("\n--- (c) results by r: cumulative d g / d T, pp per degree C (SE); 2100 impact, % ---\n")
print(as.data.frame(sens %>%
    mutate(cell = if_else(is.na(se), sprintf("%+.2f", 100 * est),
                          sprintf("%+.2f (%.2f)", 100 * est, 100 * se))) %>%
    select(r, point, cell, converged, max_loading_share) %>%
    pivot_wider(names_from = point, values_from = cell) %>%
    mutate(max_loading_share = round(max_loading_share, 2))),
    row.names = FALSE)
cat("\n--- (c) country with the largest loading share, per factor ---\n")
print(as.data.frame(sens %>% distinct(r, top_countries)), row.names = FALSE)

cat("\n\n--- (a) detail: V(r) = SSR/obs, criteria, convergence ---\n")
print(as.data.frame(ic %>% select(r, obs, N, T, iters, converged, V,
                                  IC_p1, IC_p2, IC_p3, PC_p1, PC_p2) %>%
                        mutate(across(c(V, IC_p1, IC_p2, IC_p3, PC_p1, PC_p2),
                                      ~signif(.x, 6)))), row.names = FALSE)
cat("\n\n--- (b) detail: eigenvalues and ratios ---\n")
print(as.data.frame(eig %>% mutate(across(c(mu_k, ER, GR, IC_p1_block),
                                          ~signif(.x, 4)))), row.names = FALSE)
sink()
cat(readLines(file.path(out_dir, "factor_number_main.txt")), sep = "\n")
