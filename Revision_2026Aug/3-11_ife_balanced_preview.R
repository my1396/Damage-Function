## ========================================================================== ##
## IFE on a near-balanced panel (preview) --------------------------------------
##
## IFE fills missing cells with the factor fit and re-estimates the factors from
## the filled grid. In the unrestricted panel most of the residual variation
## the factors are fitted to comes from filled cells of a few countries with
## long gaps (Libya, Yemen, Montenegro, Turkmenistan), which makes IFE
## sensitive to the sample. Here IFE (and AFE, on the same observations) is
## estimated on a near-balanced panel:
##   - years with at least one observation in the estimation sample,
##   - countries observed in at least MIN_SHARE (75%) of those years,
## and compared with the unrestricted panel, for
##   - L = 5 (5 lags available) and L = 0 (all available observations),
##   - two windows: all years, and 1971-2019,
##   - Interactive and Direct specifications.
## Main sample (rows with ref_L = 0 and L = 5): all years, and for L = 5 the
## countries the restriction keeps in the L = 0 sample, so that the L = 0 and
## L = 5 models are estimated on the same countries.
##
## Estimators and evaluation are those of 3-9_lag5_sample_robustness.R (its
## data and estimator sections are evaluated here). Point estimates for the
## 2100 impacts (no draws); standard errors for the cumulative effects.
## Projections use PROJ_CLIMATE = "obs_ar6" (observed 2010-2019 baseline,
## warming rescaled to IPCC AR6; see 12_climate_ar6_scale.R).
##
## Sample (argument): Stationary (default) or Full, the two samples of 3-9. The
## evaluation points are those of 3-9 for both, so only the coefficients differ.
##
## Usage: Rscript 3-11_ife_balanced_preview.R [Stationary|Full]
## Out: output/ife_balanced_preview[_full]_{samples,me,proj,cum}.csv ; cum holds
##      the cumulative coefficient sum_j beta_j of every climate term
## ========================================================================== ##

## ========================================================================== ##
## 1. Data and estimators (from 3-9) -------------------------------------------
## ========================================================================== ##
src <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-9_lag5_sample_robustness.R"
ex  <- parse(src, keep.source = TRUE)
stop_line   <- grep("^## 3\\. Impulse", readLines(src))
commandArgs <- function(...) c("Interactive", "1e-5", "5")     # 3-9 settings
for (e in seq_along(ex)) if (getSrcref(ex[e])[[1]][1] < stop_line) eval(ex[[e]], globalenv())
rm(commandArgs)

PROJ_CLIMATE <- "obs_ar6"
MIN_SHARE    <- 0.75
SAMPLE       <- if (length(commandArgs(TRUE)) >= 1) commandArgs(TRUE)[1] else "Stationary"
stopifnot(SAMPLE %in% names(samples))
OUT_TAG      <- if (SAMPLE == "Full") "_full" else ""

## 3-9 restricts the outcome to observations with 5 lags available; the L = 0
## model uses all available observations
base <- samples[[SAMPLE]]
raw  <- if (SAMPLE == "Full") {
    read_dta("data/GDP_reg_panelData_full_sample.dta") %>%
        mutate(iso = as.character(iso)) %>%
        filter(iso != "KIR") %>%
        rename(logD_gdp = logd_gdp)
} else {
    read_csv("data/GDP_reg_panelData_V2.csv", show_col_types = FALSE)
}
raw <- raw %>% arrange(iso, year)
stopifnot(identical(raw$iso, base$iso), identical(raw$year, base$year))
base_nat <- base
base_nat$logD_gdp <- raw$logD_gdp

set_model <- function(sp, LL) {
    regs  <<- regs_for(sp)
    L     <<- LL
    terms <<- c(regs, if (LL > 0) as.vector(outer(paste0("l", 1:LL, "_"), regs, paste0)))
}

## observations of the LL-lag model in a window (logD_gdp NA elsewhere)
window_sample <- function(LL, win) {
    d <- if (LL == 0 && win == "All years") base_nat else base
    if (win == "1971-2019") d$logD_gdp[d$year < WIN_START] <- NA
    lag_terms <- if (LL > 0) as.vector(outer(paste0("l", 1:LL, "_"), regs, paste0))
    d$logD_gdp[!complete.cases(d[, c("logD_gdp", regs, lag_terms)])] <- NA
    d
}

## estimation sample; restrict = TRUE keeps the years with data, and the
## countries observed in >= MIN_SHARE of the years with data of the ref-lag
## sample (ref = LL: the model's own sample), and rebuilds the country trend
## columns
make_sample <- function(LL, win, restrict, ref = LL) {
    d <- window_sample(LL, win)
    if (!restrict) return(d)
    yk <- sort(unique(d$year[!is.na(d$logD_gdp)]))
    r  <- window_sample(ref, win)
    ok <- !is.na(r$logD_gdp)
    sh <- tapply(ok, r$iso, sum) / n_distinct(r$year[ok])
    ck <- names(sh)[sh >= MIN_SHARE]
    d  <- d %>%
        filter(iso %in% ck, year %in% yk) %>%
        select(-starts_with("T1_"), -starts_with("T2_")) %>%
        arrange(iso, year)
    T1 <- diag(length(ck)) %x% matrix(yk - min(base$year) + 1, ncol = 1)
    T2 <- T1^2
    colnames(T1) <- paste0("T1_", seq_along(ck))
    colnames(T2) <- paste0("T2_", seq_along(ck))
    bind_cols(d, as_tibble(T1), as_tibble(T2))
}

## ========================================================================== ##
## 2. Evaluation ---------------------------------------------------------------
## ========================================================================== ##
grad_T <- function(Tv, Pv) c(tmp = 1, tmp2 = 2*Tv, pre = 0, pre2 = 0, tmp_pre = Pv,
                             tmp2_pre = 2*Tv*Pv, pre2_tmp = Pv^2, tmp2_pre2 = 2*Tv*Pv^2)
cum_w <- function(g) {
    w <- setNames(numeric(length(terms)), terms)
    for (v in regs) w[c(v, if (L > 0) paste0("l", 1:L, "_", v))] <- g[[v]]
    w
}
lin <- function(f, w) c(est = sum(w * f$b), se = sqrt(drop(t(w) %*% f$vcov %*% w)))
g_w <- Reduce(`+`, Map(function(Tv, Pv, w) w * grad_T(Tv, Pv), wset$Tbar, wset$Pbar, wset$w))
B_of <- function(b) {
    B <- matrix(0, L + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- b[regs]
    if (L > 0) for (j in 1:L) B[j + 1, ] <- b[paste0("l", j, "_", regs)]
    B
}
inp <- lapply(setNames(SSPS, SSPS), load_projection_inputs, root_dir = root_dir)

## ========================================================================== ##
## 3. Fit and evaluate ---------------------------------------------------------
## ========================================================================== ##
## ref_L: lag length whose sample selects the countries of a restricted panel
cfg <- bind_rows(
    expand_grid(L = c(0, 5), window = c("All years", "1971-2019"),
                restricted = c(FALSE, TRUE), estimator = c("IFE", "AFE"),
                spec = c("Interactive", "Direct")) %>% mutate(ref_L = L),
    ## main sample, L = 5 on the countries of the L = 0 model
    expand_grid(L = 5, window = "All years", restricted = TRUE,
                estimator = c("IFE", "AFE"), spec = c("Interactive", "Direct"),
                ref_L = 0))
res <- mclapply(seq_len(nrow(cfg)), function(r) {
    cf <- cfg[r, ]
    set_model(cf$spec, cf$L)
    d <- make_sample(cf$L, cf$window, cf$restricted, cf$ref_L)
    f <- if (cf$estimator == "IFE") run_ife(d) else run_afe(d)
    pts <- c(setNames(as.list(Tq), sprintf("T %.1fC", Tq)), list(`GDP-weighted` = NA))
    me <- imap_dfr(pts, function(Tv, nm) {
        x <- lin(f, cum_w(if (nm == "GDP-weighted") g_w else grad_T(Tv, Pm)))
        tibble(point = nm, est = x[["est"]], se = x[["se"]])
    })
    pr <- map_dfr(SSPS, function(s) tibble(ssp = s, impact = tail(global_delta(
        eta_matrix(inp[[s]]$cl, B_of(f$b), regs), inp[[s]]$G, inp[[s]]$POP, inp[[s]]$gp0), 1)))
    cm <- map_dfr(regs, function(v) {
        x <- lin(f, setNames(as.numeric(terms %in% c(v, if (L > 0) paste0("l", 1:L, "_", v))), terms))
        tibble(term = v, estimate = x[["est"]], std.error = x[["se"]],
               p.value = 2 * pnorm(-abs(x[["est"]] / x[["se"]])))
    })
    list(sample = bind_cols(cf, tibble(nobs = f$nobs, countries = f$countries,
                                       years = paste(f$years, collapse = "-"),
                                       cells = n_distinct(d$iso) * n_distinct(d$year),
                                       factors = if (is.null(f$fac_top)) NA_character_ else
                                           paste(sprintf("%s %.0f%%", f$fac_top$top_iso,
                                                         100 * f$fac_top$top_share), collapse = ", "))),
         me = bind_cols(cf, me), proj = bind_cols(cf, pr),
         cum = bind_cols(cf, cm, tibble(nobs = f$nobs, countries = f$countries,
                                        years = paste(f$years, collapse = "-"))))
}, mc.cores = 16)
stopifnot(!vapply(res, inherits, logical(1), "try-error"))

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
out_stem <- file.path(out_dir, paste0("ife_balanced_preview", OUT_TAG))
write_csv(map_dfr(res, "sample"), paste0(out_stem, "_samples.csv"))
write_csv(map_dfr(res, "me"),     paste0(out_stem, "_me.csv"))
write_csv(map_dfr(res, "proj"),   paste0(out_stem, "_proj.csv"))
write_csv(map_dfr(res, "cum"),    paste0(out_stem, "_cum.csv"))
cat(sprintf("Wrote output/ife_balanced_preview%s_{samples,me,proj,cum}.csv\n", OUT_TAG))
