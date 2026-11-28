## ========================================================================== ##
## Number of factors on the main sample, L = 5 ---------------------------------
##
## 3-5_factor_number.R repeated for the main specification: IFE, Interactive,
## 5 plain lags of every climate term, on the main sample of 3-14_main_fits.R
## (the 112 countries observed in at least 75% of the 58 years from 1962 to
## 2019, all years with 5 lags available). The IFE routine and the tests are
## those of 3-5, evaluated from that file (run_ife_r, eig_block,
## ahn_horenstein); the iteration cap is that of the main fits (3-9), since the
## 20,000 of 3-5 left the large-r fits of the full sample unconverged.
##
## (a) Bai & Ng (2002) IC_p1..p3, PC_p1..p2 on the IFE fit, r = 0..RMAX.
## (b) Ahn & Horenstein (2013) ER / GR on balanced blocks of W = Y - X b(RMAX).
## (c) Sensitivity of the results to r, with the main estimator (run_ife of
##     3-9, Bai's covariance): cumulative d g / d T at the 10/50/90th
##     percentile temperature of the main sample (median P) and GDP-weighted,
##     as 3-12; the 2100 global GDP impact under SSP585 (obs_ar6 climate, as
##     8_plot_global_path.R); and the country carrying the largest loading
##     share of each factor.
## The r = 4 fit must reproduce the IFE coefficients of output/main_fits.rds.
##
## Usage: Rscript 3-15_factor_number_main.R
## In : output/main_fits.rds   (check only)
## Out: output/factor_number_main_{ic,eigen,sens}.csv , factor_number_main.txt
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample (from 3-12) and the tests (from 3-5) -------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

## the function definitions of 3-5 only
src5  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-5_factor_number.R"
keep5 <- c("run_ife_r", "eig_block", "ahn_horenstein")
for (e5 in parse(src5)) {
    if (is.call(e5) && identical(e5[[1]], as.name("<-")) && is.name(e5[[2]]) &&
        as.character(e5[[2]]) %in% keep5) eval(e5, globalenv())
}
stopifnot(all(vapply(keep5, exists, logical(1))))

RMAX   <- 8
KMAX   <- 8                            # largest k tested by ER / GR
L_MAIN <- 5
NFAC_MAIN <- NFAC                      # the choice under test (3-9)

regs  <- regs_for("Interactive")
L     <- L_MAIN
terms <- c(regs, as.vector(outer(paste0("l", 1:L_MAIN, "_"), regs, paste0)))
d     <- make_sample(regs, L_MAIN)
yrs   <- sort(unique(d$year[!is.na(d$logD_gdp)]))
WINDOWS <- list(c(min(yrs), 2019), c(1995, 2019))   # balanced blocks for ER / GR

## ========================================================================== ##
## 2. Fit r = 0..RMAX ----------------------------------------------------------
## ========================================================================== ##
## run_ife_r (3-5) for the criteria, run_ife (3-9) for the standard errors and
## the factor loadings; both are the same iteration, checked below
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
## 3. Criteria (as 3-5) --------------------------------------------------------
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
## 4. Sensitivity of the results to r ------------------------------------------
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
## 5. Export -------------------------------------------------------------------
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
