## ========================================================================== ##
## Lag-length selection by AIC / BIC on the main sample ------------------------
##
## 3-3_lag_selection.R repeated on the main sample: the 112 countries observed
## in at least 75% of the 58 years from 1962 to 2019, with the estimators of
## the main fits (3-9 / 3-12: fixest AFE, IFE with 4 factors, tolerance 1e-5).
## Every model uses the same observations, those with 10 lags of climate
## available (the common sample of 3-12); otherwise longer lags drop early
## years and the IC are not comparable.
##
## Lags are chosen per climate VARIABLE, plain lags:
##   T-block = (tmp, tmp2), lag L_T      P-block = (pre, pre2), lag L_P
##   interaction block (Interactive spec only), lag L_I = max(L_T, L_P), so
##   neither marginal response is truncated (the "max" rule of 3-3)
## (L_T, L_P) is searched jointly on 0..LMAX x 0..LMAX. The diagonal L_T = L_P
## is the single-L model of the main fits (3-14).
##
##   AIC = n log(SSR/n) + 2 k        BIC = n log(SSR/n) + k log(n)
##
## k counts the climate coefficients only: FE, trends and (IFE) factors are the
## same in every model and cancel from the comparison.
##
## The IFE SSR is that of an iteration stopped by a tolerance on the change in
## the coefficients, and small AIC gaps can come from convergence alone (3-3).
## Section 4 therefore refits the leading IFE cells at TOL_CHECK.
##
## Usage: Rscript 3-17_lag_selection_main.R
## Out: output/lag_selection_main_ic.csv      IC of every (L_T, L_P) model
##      output/lag_selection_main_me.csv      cumulative d g / d T, every model
##      output/lag_selection_main_best.csv    selected lags
##      output/lag_selection_main_tolcheck.csv
##      output/lag_selection_main.txt
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample and estimators (from 3-12) -----------------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

LMAX      <- NMAX                      # 10, the common sample of 3-12
LGRID     <- 0:LMAX
NCORE     <- 16
TOL_CHECK <- 1e-7                      # section 4
NCHECK    <- 3                         # leading IFE cells refitted, per criterion
L_REF     <- c(0, 5, LMAX)             # single-L references in the report

blk_T <- c("tmp", "tmp2")
blk_P <- c("pre", "pre2")

## common sample: main-sample countries, observations with LMAX lags of every
## term (the interaction terms are products of tmp and pre, so the Direct and
## Interactive samples coincide)
dat  <- make_sample(REGS_INTERACT, LMAX)
in_s <- !is.na(dat$logD_gdp)
YRS  <- range(dat$year[in_s])
cat(sprintf("common sample: %d obs, %d countries, %d-%d\n",
            sum(in_s), n_distinct(dat$iso[in_s]), YRS[1], YRS[2]))

## lag of a regressor, and the plain-lag design for (L_T, L_P, L_I)
lag_of <- function(v, LT, LP, LI) if (v %in% blk_T) LT else if (v %in% blk_P) LP else LI
lags_v <- function(v, Lv) if (Lv > 0) paste0("l", seq_len(Lv), "_", v)
design <- function(regs, LT, LP, LI)
    c(regs, unlist(lapply(regs, function(v) lags_v(v, lag_of(v, LT, LP, LI)))))

## ========================================================================== ##
## 2. IC grid over (L_T, L_P) --------------------------------------------------
## ========================================================================== ##
PTS <- c(setNames(names(Tq), names(Tq)), `GDP-weighted` = "GDP-weighted")

fit_cell <- function(est, sp, L_T, L_P, L_I, tol = IFE_TOL) {
    regs  <- regs_for(sp)
    terms <<- design(regs, L_T, L_P, L_I)          # run_afe / run_ife read it
    f <- if (est == "IFE") run_ife(dat, tol = tol) else run_afe(dat)
    n <- f$nobs; k <- length(terms); ssr <- sum(f$resid^2, na.rm = TRUE)
    ## cumulative effect for gradient g: each term's gradient on all its lags
    lin <- function(g) {
        w <- setNames(numeric(k), terms)
        for (v in regs) w[c(v, lags_v(v, lag_of(v, L_T, L_P, L_I)))] <- g[[v]]
        c(est = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))
    }
    key <- tibble(spec = sp, estimator = est, L_T = L_T, L_P = L_P, L_I = L_I)
    list(ic = key %>% mutate(k = k, nobs = n, ssr = ssr,
                             AIC = n * log(ssr / n) + 2 * k,
                             BIC = n * log(ssr / n) + k * log(n),
                             iters = f$iters, converged = is.na(f$iters) | f$iters < IFE_MAXIT),
         me = map_dfr(names(PTS), function(p) {
             g <- if (p == "GDP-weighted") g_w else grad_T(Tq[[p]], Pm)
             x <- lin(g)
             key %>% mutate(point = p, T_val = if (p == "GDP-weighted") NA_real_ else Tq[[p]],
                            dg_dT = x[["est"]], se = x[["se"]])
         }))
}

## slowest models (IFE, most coefficients) first
jobs <- expand_grid(est = c("IFE", "AFE"), sp = SPECS, L_T = LGRID, L_P = LGRID) %>%
    mutate(L_I = if_else(sp == "Interactive", pmax(L_T, L_P), NA_integer_),
           k   = pmap_int(list(sp, L_T, L_P, L_I), function(s, a, b, c)
               length(design(regs_for(s), a, b, c)))) %>%
    arrange(est != "IFE", desc(k))
t0 <- Sys.time()
res <- mclapply(seq_len(nrow(jobs)), function(r)
    with(jobs[r, ], fit_cell(est, sp, L_T, L_P, L_I)),
    mc.cores = NCORE, mc.preschedule = FALSE)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
cat(sprintf("fitted %d models in %.1f min\n", nrow(jobs),
            as.numeric(Sys.time() - t0, units = "mins")))

ic <- map_dfr(res, "ic") %>%
    arrange(spec, estimator, L_T, L_P) %>%
    group_by(spec, estimator) %>%
    mutate(dAIC = AIC - min(AIC), dBIC = BIC - min(BIC)) %>%
    ungroup()
me <- map_dfr(res, "me") %>% arrange(spec, estimator, L_T, L_P, point)
stopifnot(n_distinct(ic$nobs) == 1, ic$nobs[1] == sum(in_s), all(ic$converged))

## the single-L models reproduce 3-12 (same sample, estimators and tolerance;
## only the column order differs, which moves the IFE iteration slightly)
ls12 <- read_csv(file.path(out_dir, "lag_stabilization_main.csv"), show_col_types = FALSE) %>%
    filter(method == "DL") %>% select(estimator, spec, L = n, me_w12 = me_w)
dev12 <- me %>% filter(point == "GDP-weighted", L_T == L_P) %>%
    inner_join(ls12, by = c("estimator", "spec", "L_T" = "L")) %>%
    group_by(estimator) %>% summarise(n = n(), dev = max(abs(dg_dT - me_w12)))
print(as.data.frame(dev12), row.names = FALSE)
stopifnot(all(dev12$n == 2 * (LMAX + 1)), dev12$dev < 1e-5)

## selected cell per spec x estimator x criterion; margin = the runner-up's dIC
best <- map_dfr(c("AIC", "BIC"), function(crit) {
    ic %>% group_by(spec, estimator) %>%
        arrange(.data[[crit]], .by_group = TRUE) %>%
        summarise(criterion = crit,
                  runner_up = sprintf("(%d, %d)", L_T[2], L_P[2]),   # before L_T, L_P are overwritten
                  margin = .data[[crit]][2] - .data[[crit]][1],
                  L_T = L_T[1], L_P = L_P[1], L_I = L_I[1], k = k[1],
                  IC = .data[[crit]][1], .groups = "drop")
}) %>%
    relocate(runner_up, margin, .after = IC) %>%
    arrange(spec, estimator, criterion)

## the single-L models (diagonal) and the best of them
diag_ic <- ic %>% filter(L_T == L_P) %>% transmute(spec, estimator, L = L_T, dAIC, dBIC)
diag_best <- diag_ic %>% group_by(spec, estimator) %>%
    summarise(L_AIC = L[which.min(dAIC)], dAIC = min(dAIC),
              L_BIC = L[which.min(dBIC)], dBIC = min(dBIC), .groups = "drop")

## ========================================================================== ##
## 3. Cumulative marginal effects at the selected lags -------------------------
## ========================================================================== ##
sel <- best %>% distinct(spec, estimator, L_T, L_P) %>% mutate(model = "selected") %>%
    bind_rows(expand_grid(spec = SPECS, estimator = c("AFE", "IFE"), L_T = L_REF) %>%
                  mutate(L_P = L_T, model = sprintf("single L = %d", L_T))) %>%
    group_by(spec, estimator, L_T, L_P) %>%
    summarise(model = paste(model, collapse = ", "), .groups = "drop")
me_sel <- me %>% inner_join(sel, by = c("spec", "estimator", "L_T", "L_P")) %>%
    mutate(cell = sprintf("%+.2f (%.2f)", 100 * dg_dT, 100 * se),
           point = factor(point, levels = names(PTS))) %>%
    select(spec, estimator, model, L_T, L_P, L_I, point, cell) %>%
    pivot_wider(names_from = point, values_from = cell) %>%
    arrange(spec, estimator, L_T + L_P)

## ========================================================================== ##
## 4. IFE convergence check ----------------------------------------------------
## ========================================================================== ##
## the NCHECK leading cells by AIC and by BIC, per spec, refitted at TOL_CHECK
chk_jobs <- map_dfr(c("AIC", "BIC"), function(crit)
    ic %>% filter(estimator == "IFE") %>% group_by(spec) %>%
        slice_min(.data[[crit]], n = NCHECK) %>% ungroup()) %>%
    distinct(spec, L_T, L_P, L_I)
t0 <- Sys.time()
chk <- mclapply(seq_len(nrow(chk_jobs)), function(r)
    with(chk_jobs[r, ], fit_cell("IFE", spec, L_T, L_P, L_I, tol = TOL_CHECK)$ic),
    mc.cores = NCORE, mc.preschedule = FALSE)
stopifnot(!vapply(chk, inherits, logical(1), "try-error"))
cat(sprintf("convergence check: %d IFE refits in %.1f min\n", nrow(chk_jobs),
            as.numeric(Sys.time() - t0, units = "mins")))
tolchk <- bind_rows(chk) %>%
    select(spec, L_T, L_P, L_I, AIC_tight = AIC, BIC_tight = BIC, iters_tight = iters) %>%
    inner_join(ic %>% filter(estimator == "IFE") %>% select(spec, L_T, L_P, AIC, BIC, iters),
               by = c("spec", "L_T", "L_P")) %>%
    group_by(spec) %>%
    mutate(dAIC_change = AIC_tight - AIC, dBIC_change = BIC_tight - BIC,
           rank_AIC = rank(AIC), rank_AIC_tight = rank(AIC_tight),
           rank_BIC = rank(BIC), rank_BIC_tight = rank(BIC_tight)) %>%
    ungroup() %>% arrange(spec, AIC)

## ========================================================================== ##
## 5. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(ic,     file.path(out_dir, "lag_selection_main_ic.csv"))
write_csv(me,     file.path(out_dir, "lag_selection_main_me.csv"))
write_csv(best,   file.path(out_dir, "lag_selection_main_best.csv"))
write_csv(tolchk, file.path(out_dir, "lag_selection_main_tolcheck.csv"))

## (L_T x L_P) matrix of dAIC or dBIC
ic_matrix <- function(d, crit) {
    d %>% transmute(L_T, L_P, val = round(.data[[crit]], 2)) %>%
        pivot_wider(names_from = L_P, values_from = val, names_prefix = "L_P=") %>%
        as.data.frame()
}

options(width = 200)
sink(file.path(out_dir, "lag_selection_main.txt"))
cat("LAG SELECTION BY AIC / BIC ON THE MAIN SAMPLE\n")
cat("=============================================\n\n")
cat(sprintf("Main sample: the %d countries observed in at least 75%% of the 58 years from\n",
            length(CNTRY)))
cat(sprintf("1962 to 2019; every model on the observations with %d lags of climate\n", LMAX))
cat(sprintf("available: n = %d obs, %d-%d.\n", ic$nobs[1], YRS[1], YRS[2]))
cat(sprintf("Grid L_T, L_P in 0..%d; interaction lag L_I = max(L_T, L_P). Plain lags.\n", LMAX))
cat(sprintf("AFE: fixest, country FE with quadratic trends + year FE. IFE: %d factors,\n", NFAC))
cat(sprintf("tolerance %g, max %d iterations (most used: %d).\n", IFE_TOL, IFE_MAXIT,
            max(ic$iters, na.rm = TRUE)))
cat("k = number of climate coefficients (FE, trends, factors common to all models).\n")
cat("margin = the runner-up's IC minus the selected model's.\n\n")

cat("--- Selected (L_T, L_P, L_I) ---\n")
print(as.data.frame(best %>% mutate(across(c(IC, margin), ~round(.x, 2)))), row.names = FALSE)

cat("\n\n--- Single-L models (L_T = L_P = L_I = L): dAIC, dBIC from the grid optimum ---\n")
print(as.data.frame(diag_ic %>%
    mutate(across(c(dAIC, dBIC), ~round(.x, 2))) %>%
    pivot_wider(names_from = c(spec, estimator), values_from = c(dAIC, dBIC),
                names_glue = "{.value}_{spec}_{estimator}")), row.names = FALSE)
cat("\n    best single L\n")
print(as.data.frame(diag_best %>% mutate(across(c(dAIC, dBIC), ~round(.x, 2)))),
      row.names = FALSE)

cat("\n\n--- Cumulative d g / d T, pp per degree C (SE): selected lags and single L = ",
    paste(L_REF, collapse = ", "), " ---\n", sep = "")
cat(sprintf("    temperature points: %s C at median P = %.3f m/yr; GDP-weighted as 3-12\n",
            paste(sprintf("%s %.2f", names(Tq), Tq), collapse = ", "), Pm))
print(as.data.frame(me_sel), row.names = FALSE)

cat(sprintf("\n\n--- IFE convergence check: leading cells refitted at tolerance %g ---\n",
            TOL_CHECK))
cat(sprintf("    d*_change = IC at %g minus IC at %g; ranks among the refitted cells\n",
            TOL_CHECK, IFE_TOL))
print(as.data.frame(tolchk %>%
    transmute(spec, L_T, L_P, L_I, iters, iters_tight,
              dAIC_change = round(dAIC_change, 2), dBIC_change = round(dBIC_change, 2),
              rank_AIC, rank_AIC_tight, rank_BIC, rank_BIC_tight)), row.names = FALSE)

for (sp in SPECS) for (est in c("AFE", "IFE")) for (crit in c("dAIC", "dBIC")) {
    cat(sprintf("\n\n--- %s | %s | %s  (rows L_T, cols L_P; 0 = best) ---\n",
                sp, est, crit))
    print(ic_matrix(filter(ic, spec == sp, estimator == est), crit), row.names = FALSE)
}
sink()
cat(readLines(file.path(out_dir, "lag_selection_main.txt"))[1:40], sep = "\n")
