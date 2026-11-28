## ========================================================================== ##
## Bootstrap uncertainty for the BETWEEN-MODEL interactive contribution --------
##
##     IE^between_t = delta^M8_t - delta^M4_t
##
## the difference between the two separately estimated models plotted in
## 8_plot_global_path.R: M = 8 adds the four T x P interactions to the M = 4
## direct terms. Contrast 9-2, which measures the WITHIN-model contribution by
## zeroing the interaction coefficients inside the M = 8 fit -- a counterfactual
## built from coefficients never estimated without the interactions, which
## compounds into +1000% territory for a noticeable share of draws (9-3). Here
## both pathways come from coherent fits, so neither explodes.
##
## Main sample: the 112 countries observed in at least 75% of the 58 years from
## 1962 to 2019, every observation with L lags of climate available, L = 0 and
## L = 5, plain lags; the models of tab_cumulative_main (3-14_main_fits.R).
## Climate: observed 2010-2019 baseline and CMIP6 trends rescaled to IPCC AR6
## warming (PROJ_CLIMATE = "obs_ar6"), as in 8_plot_global_path.R.
##
## THE TWO PATHWAYS MUST BE DRAWN AS A PAIR. Both models are fitted to the same
## panel, so b_hat^M8 and b_hat^M4 are strongly dependent; drawing each from its
## own marginal N(b_hat, V_hat) and differencing inflates the 90% band on the
## difference several times over (the 'indep infl' columns of section 5). Both
## estimators therefore draw from the joint analytic covariance of
## 3-16_joint_covariance_main.R, which stacks the two models' per-country scores
## into one clustered sandwich and recovers the cross-model block. The figures
## use these draws for AFE and IFE alike.
##
## AFE can also be refit cheaply, so section 4 repeats it with country
## resampling: both models refit on the SAME resampled panel, which carries the
## pairing with no distributional assumption (Bai (2009) cannot be refit 1,000
## times). Agreement of the two AFE routes (section 5) is the evidence that the
## analytic route can be trusted.
##
## Scenarios: SSP585 for both estimators and every L; IFE at L = 5 also for the
## other SSPs, with the same coefficient draws.
##
## In : output/main_fits.rds (3-14), output/joint_covariance_main.rds (3-16),
##      output/global_damage_path.csv , global_damage_fan_quantiles.csv
##      (8_plot_global_path.R; check only)
## Out: figures/fig_IE_between_model_fan_SSP5.png      (SSP585, L = 0 and L = 5)
##      figures/fig_IE_between_model_fan_all_SSPs.png  (IFE, L = 5, all SSPs)
##      output/IE_between_model_path_quantiles.csv   (M8, M4 and IE, long; by
##                                                    ssp and `method`)
##      output/IE_between_model_draws_2100.csv
##      output/fig_IE_between_model_fan_{SSP5,all_SSPs}_data.rds  (redraw
##                                                    bundles for the figures)
##      output/fig_IE_between_model_fan_{SSP5,all_SSPs}_data.csv
##      output/IE_between_model_uncertainty.txt
## ========================================================================== ##

## ========================================================================== ##
## 0. Setup: main sample (from 3-12) and inputs --------------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

source(file.path(root_dir, "Revision_2026Aug", "_fig_theme.R"))
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")

PROJ_CLIMATE <- "obs_ar6"
SEED  <- 20260814
NDRAW <- 1000
SSP   <- "SSP585"
SSPS  <- c("SSP126", "SSP245", "SSP370", "SSP585")
SSP_LABEL <- c(SSP126 = "SSP1-2.6", SSP245 = "SSP2-4.5", SSP370 = "SSP3-7.0", SSP585 = "SSP5-8.5")
LAGS  <- c(0, 5)
L_SSP <- 5                # all-SSP figure: IFE at this lag length
YEARS <- PROJ_YEARS
SPECS <- c(M8 = "Interactive", M4 = "Direct")
RG    <- list(M8 = REGS_INTERACT, M4 = REGS_DIRECT)
MEAT  <- "V_clu"          # "V_clu" clustered (default) or "V_bai" Bai's form
MEAT_LAB <- c(V_clu = "clustered by country", V_bai = "Bai's heteroskedastic form")

M_RES <- "Country resampling"
M_ANA <- "Joint analytic covariance"

COL     <- c(AFE = "#2a78d6", IFE = "#eb6834")
SURFACE <- "white"

fits    <- readRDS(file.path(out_dir, "main_fits.rds"))
inp_all <- lapply(setNames(SSPS, SSPS), load_projection_inputs,
                  root_dir = root_dir, climate = PROJ_CLIMATE)
inp     <- inp_all[[SSP]]

jv_file <- file.path(out_dir, "joint_covariance_main.rds")
if (!file.exists(jv_file))
    stop("run 3-16_joint_covariance_main.R first: ", jv_file, " not found")
JV <- readRDS(jv_file)

N_CTRY  <- length(CNTRY)
SMP_LAB <- sprintf(paste("Main sample: the %d countries observed in at least 75%% of the",
                         "58 years 1962-2019, all years with L lags available."), N_CTRY)
CLIM_LAB <- "Climate: observed 2010-2019 baseline + CMIP6 trends rescaled to IPCC AR6 warming."

cat(sprintf("Estimation: %d countries | projection: %d countries | draws: %d | meat: %s\n",
            N_CTRY, nrow(inp$cl), NDRAW, MEAT))

## ========================================================================== ##
## 1. Draw coefficients and map b -> beta_j ------------------------------------
## ========================================================================== ##
draw_mvn <- function(mu, V, n) {
    V <- (V + t(V)) / 2
    ev <- eigen(V, symmetric = TRUE)
    ev$values[ev$values < 0] <- 0                  # PSD repair
    A <- ev$vectors %*% diag(sqrt(ev$values), length(ev$values))
    out <- matrix(mu, n, length(mu), byrow = TRUE) +
        matrix(rnorm(n * length(mu)), n) %*% t(A)
    colnames(out) <- names(mu)
    out
}

## climate terms of a model with L plain lags
lag_terms <- function(rr, L) c(rr, if (L >= 1)
    as.vector(outer(paste0("l", seq_len(L), "_"), rr, paste0)))

## (L + 1) x M beta matrix from the plain-lag coefficient vector
B_of <- function(b, rr, L) {
    B <- matrix(0, L + 1, length(rr), dimnames = list(NULL, rr))
    B[1, ] <- b[rr]
    if (L > 0) for (j in 1:L) B[j + 1, ] <- b[paste0("l", j, "_", rr)]
    B
}

## ========================================================================== ##
## 2. The two pathways and their difference ------------------------------------
## ========================================================================== ##
## ip: projection inputs of one SSP (default SSP)
gdelta <- function(B, rr, ip = inp) global_delta(eta_matrix(ip$cl, B, rr),
                                                 ip$G, ip$POP, ip$gp0)

ie_between <- function(b8, b4, L, ip = inp) {
    d8 <- gdelta(B_of(b8, RG$M8, L), RG$M8, ip)
    d4 <- gdelta(B_of(b4, RG$M4, L), RG$M4, ip)
    list(M8 = d8, M4 = d4, IE = d8 - d4)
}

fit_of   <- function(m, est, L) fits[[sprintf("%s | L=%d | %s", SPECS[[m]], L, est)]]
point_of <- function(est, L, ip = inp)
    ie_between(fit_of("M8", est, L)$b, fit_of("M4", est, L)$b, L, ip)

## the point paths must be those of 8_plot_global_path.R: both models under
## SSP, and the M = 8 path of its fan chart under every SSP
gp <- read_csv(file.path(out_dir, "global_damage_path.csv"), show_col_types = FALSE)
for (est in c("AFE", "IFE")) for (L in LAGS) {
    pt <- point_of(est, L)
    for (m in names(SPECS))
        stopifnot(isTRUE(all.equal(unname(pt[[m]]),
                                   gp$delta[gp$spec == SPECS[[m]] & gp$estimator == est &
                                                gp$L == L])))
}
gq <- read_csv(file.path(out_dir, "global_damage_fan_quantiles.csv"), show_col_types = FALSE)
for (scen in SSPS)
    stopifnot(isTRUE(all.equal(unname(point_of("IFE", L_SSP, inp_all[[scen]])$M8),
                               gq$point[gq$ssp == scen & gq$estimator == "IFE" &
                                            gq$L == L_SSP])))

qs <- c(.025, .05, .10, .25, .50, .75, .90, .95, .975)
summarise_draws <- function(M, pt, est, method, L, ssp = SSP) {
    list(
        q = imap_dfr(M, function(X, nm) {
            Q <- apply(X, 2, quantile, probs = qs)
            tibble(ssp = ssp, estimator = est, method = method, L = L,
                   component = nm, year = YEARS, point = unname(pt[[nm]]),
                   q025 = Q["2.5%", ],  q05 = Q["5%", ],  q10 = Q["10%", ],
                   q25  = Q["25%", ],   q50 = Q["50%", ], q75 = Q["75%", ],
                   q90  = Q["90%", ],   q95 = Q["95%", ], q975 = Q["97.5%", ])
        }),
        d = tibble(ssp = ssp, estimator = est, method = method, L = L,
                   draw = seq_len(nrow(M$IE)),
                   M8_2100 = M$M8[, PROJ_HORIZ], M4_2100 = M$M4[, PROJ_HORIZ],
                   IE_2100 = M$IE[, PROJ_HORIZ]))
}

## draws x years matrices of M8, M4 and IE from a list of ie_between() results
stack_paths <- function(pb) map(set_names(c("M8", "M4", "IE")),
                                function(nm) do.call(rbind, map(pb, nm)))

## ========================================================================== ##
## 3. AFE and IFE: draws from the joint analytic covariance --------------------
## ========================================================================== ##
## One multivariate normal over the STACKED (b^M8, b^M4), so every draw carries
## the estimated cross-model correlation. The seed is reset per model, so the
## two meats, and all scenarios, share their standard-normal draws.
draw_joint <- function(est, L, meat = MEAT) {
    j  <- JV[[sprintf("L=%d | %s", L, est)]]
    ## the joint covariance belongs to the main fits
    stopifnot(max(abs(j$c8 - fit_of("M8", est, L)$b[names(j$c8)])) < 1e-10,
              max(abs(j$c4 - fit_of("M4", est, L)$b[names(j$c4)])) < 1e-10)
    mu <- c(setNames(j$c8, paste0("M8.", names(j$c8))),
            setNames(j$c4, paste0("M4.", names(j$c4))))
    V  <- j[[meat]]
    stopifnot(identical(names(mu), colnames(V)))
    set.seed(SEED)
    D  <- draw_mvn(mu, V, NDRAW)
    i8 <- grep("^M8\\.", colnames(D)); i4 <- grep("^M4\\.", colnames(D))
    C8 <- D[, i8, drop = FALSE]; colnames(C8) <- sub("^M8\\.", "", colnames(D)[i8])
    C4 <- D[, i4, drop = FALSE]; colnames(C4) <- sub("^M4\\.", "", colnames(D)[i4])
    list(C8 = C8, C4 = C4)
}

run_analytic <- function(est, L, meat = MEAT, ip = inp) {
    D <- draw_joint(est, L, meat)
    stack_paths(mclapply(seq_len(NDRAW), function(b)
        ie_between(D$C8[b, ], D$C4[b, ], L, ip), mc.cores = 16))
}

## SSP: both estimators, every L; the other SSPs: IFE at L_SSP
ana_jobs <- bind_rows(expand_grid(ssp = SSP, est = c("AFE", "IFE"), L = LAGS),
                      tibble(ssp = setdiff(SSPS, SSP), est = "IFE", L = L_SSP))

fq <- list(); dr <- list()

for (r in seq_len(nrow(ana_jobs))) {
    scen <- ana_jobs$ssp[r]; est <- ana_jobs$est[r]; L <- ana_jobs$L[r]
    M  <- run_analytic(est, L, ip = inp_all[[scen]])
    pt <- point_of(est, L, inp_all[[scen]])
    s  <- summarise_draws(M, pt, est, M_ANA, L, scen)
    fq[[sprintf("%s|%s|%d|ana", scen, est, L)]] <- s$q
    dr[[sprintf("%s|%s|%d|ana", scen, est, L)]] <- s$d
    cat(sprintf("  %s  %s  L=%d  analytic   %4d draws               IE %+6.3f  [%+6.3f, %+6.3f]\n",
                scen, est, L, NDRAW, tail(pt$IE, 1),
                quantile(M$IE[, PROJ_HORIZ], .05),
                quantile(M$IE[, PROJ_HORIZ], .95)))
}

## ========================================================================== ##
## 4. AFE check: country resampling, both models refit on one panel ------------
## ========================================================================== ##
## as run_afe of 3-9; a coefficient fixest drops as collinear comes back NA
afe_fit <- function(dat, allregs) {
    f <- as.formula(paste("logD_gdp ~", paste(allregs, collapse = " + "),
                          "| id[tt, tt2] + year"))
    coef(feols(f, data = dat, notes = FALSE, warn = FALSE, nthreads = 1))[allregs]
}

for (L in LAGS) {
    ar <- map(RG, lag_terms, L = L)
    ## the observations of the main fits; the same for both models
    dL <- make_sample(RG$M8, L)
    stopifnot(identical(is.na(dL$logD_gdp), is.na(make_sample(RG$M4, L)$logD_gdp)))
    dL <- as.data.frame(dL %>% filter(!is.na(logD_gdp)) %>%
                            select(all_of(c("iso", "year", "logD_gdp", "tt", "tt2", ar$M8))) %>%
                            mutate(id = iso))
    for (m in names(SPECS))
        stopifnot(max(abs(afe_fit(dL, ar[[m]]) - fit_of(m, "AFE", L)$b[ar[[m]]])) < 1e-8)
    blk   <- split(seq_len(nrow(dL)), factor(dL$iso, levels = unique(dL$iso)))
    n_iso <- length(blk)

    ## resampled countries drawn up front, so the refits can run in parallel
    set.seed(SEED)
    smp <- replicate(NDRAW, sample.int(n_iso, n_iso, replace = TRUE), simplify = FALSE)
    t0 <- Sys.time()
    pb <- mclapply(smp, function(s) {
        Db <- dL[unlist(blk[s], use.names = FALSE), ]
        Db$id <- rep(seq_along(s), times = lengths(blk[s]))
        cf <- map(ar, ~ afe_fit(Db, .x))
        if (anyNA(unlist(cf))) return(NULL)        # collinear resample
        ie_between(cf$M8, cf$M4, L)
    }, mc.cores = 16)
    stopifnot(!vapply(pb, inherits, logical(1), "try-error"))
    ok <- !vapply(pb, is.null, logical(1))
    M  <- stack_paths(pb[ok])

    pt <- point_of("AFE", L)
    s  <- summarise_draws(M, pt, "AFE", M_RES, L)
    fq[[sprintf("%s|AFE|%d|res", SSP, L)]] <- s$q
    dr[[sprintf("%s|AFE|%d|res", SSP, L)]] <- s$d
    cat(sprintf("  %s  AFE  L=%d  resampled  %4d draws (%d dropped, %.0f s)  IE %+6.3f  [%+6.3f, %+6.3f]\n",
                SSP, L, sum(ok), sum(!ok),
                as.numeric(difftime(Sys.time(), t0, units = "secs")),
                tail(pt$IE, 1), quantile(M$IE[, PROJ_HORIZ], .05),
                quantile(M$IE[, PROJ_HORIZ], .95)))
}

fq <- bind_rows(fq); dr <- bind_rows(dr)
write_csv(fq, file.path(out_dir, "IE_between_model_path_quantiles.csv"))
write_csv(dr, file.path(out_dir, "IE_between_model_draws_2100.csv"))

## ========================================================================== ##
## 5. Validation: the two routes agree where both are available ----------------
## ========================================================================== ##
## AFE is the only estimator that can be both refit and drawn analytically. If
## the analytic band matches the resampled one here, the analytic bands of the
## figures are credible. V_bai is reported alongside for IFE as a sensitivity
## on the meat (AFE has no Bai form). SSP585 only.
## everything below reads from disk, so the figures can be retuned without
## re-running sections 3 and 4
fq <- read_csv(file.path(out_dir, "IE_between_model_path_quantiles.csv"),
               show_col_types = FALSE)
dr <- read_csv(file.path(out_dir, "IE_between_model_draws_2100.csv"),
               show_col_types = FALSE)

w90 <- function(v) as.numeric(diff(quantile(v, c(.05, .95))))
## breaking the pairing while holding both marginals fixed isolates exactly what
## the cross-model covariance is worth; median over 20 permutations
infl <- function(est, L) {
    d <- dr %>% filter(ssp == SSP, estimator == est, L == !!L, method == M_ANA)
    median(replicate(20, w90(d$M8_2100 - sample(d$M4_2100)))) /
        w90(d$M8_2100 - d$M4_2100)
}
draws_of <- function(est, L, method) dr %>%
    filter(ssp == SSP, estimator == est, L == !!L, method == !!method) %>% pull(IE_2100)
set.seed(SEED)
val <- map_dfr(LAGS, function(L) {
    e_res <- draws_of("AFE", L, M_RES)
    a_ana <- draws_of("AFE", L, M_ANA)
    i_ana <- draws_of("IFE", L, M_ANA)
    i_bai <- run_analytic("IFE", L, "V_bai")$IE[, PROJ_HORIZ]
    tibble(L = L,
           `AFE resampled w90`  = w90(e_res),
           `AFE analytic w90`   = w90(a_ana),
           `AFE ratio`          = w90(a_ana) / w90(e_res),
           `IFE analytic w90`   = w90(i_ana),
           `IFE V_bai w90`      = w90(i_bai),
           `AFE indep infl`     = infl("AFE", L),
           `IFE indep infl`     = infl("IFE", L))
})
cat("\nvalidation (90% width of IE_2100):\n")
print(as.data.frame(val %>% mutate(across(where(is.numeric), ~round(.x, 3)))),
      row.names = FALSE)

## ========================================================================== ##
## 6. Pack everything the fan charts need --------------------------------------
## ========================================================================== ##
## Sections 3-5 take a few minutes. Everything a figure consumes is assembled
## here and written to disk as one bundle per figure, so the charts can be
## restyled, re-cropped or re-labelled later without touching the bootstraps.
## Section 7 then draws ONLY from those bundles, which is what keeps the pack
## honest: if anything were missing the figure would fail to build.
fq <- read_csv(file.path(out_dir, "IE_between_model_path_quantiles.csv"),
               show_col_types = FALSE)
dr <- read_csv(file.path(out_dir, "IE_between_model_draws_2100.csv"),
               show_col_types = FALSE)

## the figures: analytic draws only.
## p_mitigate travels with the band rows so the CSV alone carries every number
## the figure shows, labels included
pp <- dr %>% filter(method == M_ANA) %>% group_by(ssp, estimator, L) %>%
    summarise(p_mitigate = mean(IE_2100 > 0), .groups = "drop")
ana <- fq %>%
    filter(component == "IE", method == M_ANA) %>%
    left_join(pp, by = c("ssp", "estimator", "L"))

## nested bands, darkest in the middle: 50%, 80%, 95%
bands <- tribble(
    ~lo,    ~hi,    ~alpha,
    "q25",  "q75",  0.34,
    "q10",  "q90",  0.20,
    "q025", "q975", 0.11)

## shared by both figures; pack() adds the band, its labels and the rest
meta0 <- list(
    ndraw = NDRAW, meat = MEAT, col = COL, surface = SURFACE,
    x_breaks = c(2025, 2050, 2075, 2100), dpi = 300,
    title = "Between-model interactive contribution with bootstrap uncertainty",
    ylab = expression("IE"[t]^between ~ "=" ~ delta[t]^{"M=8"} - delta[t]^{"M=4"}),
    label_pos = "top",             # 2100 label: "top" or "bottom" left corner
    label_col = NULL,              # NULL: the estimator's colour
    label_box = FALSE)             # TRUE: plain text on a white box, as in
                                   # fig_global_damage_fan_all_SSPs.png
sub_bands <- paste0("Line = point estimate. ",
                    "Shading: 50% / 80% / 95%, darkest to lightest.\n")

## Titles and caption are composed HERE, not at draw time, because the caption
## quotes numbers from val (section 5) that are otherwise gone once the bundle
## is reloaded.
pack <- function(band, meta) {
    meta <- modifyList(meta0, meta)
    meta$n_clip <- sum(band$q025 < meta$ylim[1] | band$q975 > meta$ylim[2])
    label <- band %>% filter(year == max(year)) %>%
        mutate(txt = sprintf("2100: %+.2f pp\n95%% CI [%+.2f, %+.2f]\nP(IE > 0) = %.2f",
                             100 * point, 100 * q025, 100 * q975, p_mitigate))
    list(band = band, label = label, bands = bands, val = val, meta = meta)
}

fans <- list(
    ## SSP585, both estimators, L = 0 and L = 5; the AFE L = 5 tail (some draws
    ## make the M = 8 path explode) runs past the top and is clipped
    SSP5 = pack(
        ana %>% filter(ssp == SSP) %>%
            mutate(panel = factor(paste0("L = ", L), levels = paste0("L = ", LAGS))),
        list(ssp = SSP, lags = LAGS, ylim = c(-0.4, 0.6), width = 8.8, height = 5.8,
             outfile = file.path(fig_dir, "fig_IE_between_model_fan_SSP5.png"),
             subtitle = paste0(
                 SSP, ", main sample (", N_CTRY, " countries), ",
                 format(NDRAW, big.mark = ","), " draws.\n", sub_bands,
                 "AFE and IFE: draws from the joint analytic covariance of the two models, ",
                 MEAT_LAB[[MEAT]], "."))),
    ## IFE at L_SSP, every SSP, the same draws; no title or subtitle, the
    ## 2100 label in ink on a white box at the top left
    all_SSPs = pack(
        ana %>% filter(estimator == "IFE", L == L_SSP) %>%
            mutate(panel = factor(SSP_LABEL[ssp], levels = SSP_LABEL[SSPS])),
        list(ssp = SSPS, lags = L_SSP, ylim = c(-0.4, 0.2), width = 11, height = 3.5,
             outfile = file.path(fig_dir, "fig_IE_between_model_fan_all_SSPs.png"),
             title = NULL, ylab = "IE-effects",
             label_col = INK, label_box = TRUE))
)

for (nm in names(fans)) {
    f_rds <- file.path(out_dir, sprintf("fig_IE_between_model_fan_%s_data.rds", nm))
    saveRDS(fans[[nm]], f_rds)
    write_csv(fans[[nm]]$band, sub("\\.rds$", ".csv", f_rds))
    cat(sprintf("packed %d band rows -> output/%s (+ .csv); %d rows clipped\n",
                nrow(fans[[nm]]$band), basename(f_rds), fans[[nm]]$meta$n_clip))
}

## ========================================================================== ##
## 7. Fan charts: point estimate + bootstrap density bands ---------------------
## ========================================================================== ##
## Drawn from the packed bundles alone. To redraw without re-running sections
## 3-5, run just this section, or from a clean session:
##     source(file.path(root_dir, "Revision_2026Aug", "_fig_theme.R"))
##     fan <- readRDS(file.path(out_dir, "fig_IE_between_model_fan_SSP5_data.rds"))
##     ggsave(fan$meta$outfile, draw_fan(fan), width = fan$meta$width,
##            height = fan$meta$height, dpi = fan$meta$dpi, bg = fan$meta$surface)
draw_fan <- function(fan) {
    m <- fan$meta
    ## the 2100 label, left-aligned one year in from the left edge
    top <- !identical(m$label_pos, "bottom")
    x0  <- min(fan$band$year) + 1
    y0  <- if (top) Inf else -Inf
    lab_geom <- function(...) {
        if (isTRUE(m$label_box))
            geom_label(data = fan$label, x = x0, y = y0, hjust = 0,
                       vjust = if (top) 1.1 else -0.1, size = 3, lineheight = 0.95,
                       fill = "white", border.colour = NA,
                       label.padding = unit(3, "pt"), show.legend = FALSE, ...)
        else
            geom_text(data = fan$label, x = x0, y = y0, hjust = 0,
                      vjust = if (top) 1.25 else -0.4, size = 2.7, fontface = "bold",
                      lineheight = 0.95, show.legend = FALSE, ...)
    }
    p <- ggplot(fan$band, aes(year))
    for (i in seq_len(nrow(fan$bands))) {
        p <- p + geom_ribbon(
            aes(ymin = .data[[fan$bands$lo[i]]], ymax = .data[[fan$bands$hi[i]]],
                fill = estimator),
            alpha = fan$bands$alpha[i], colour = NA)
    }
    p +
        geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
        geom_line(aes(y = point, colour = estimator), linewidth = 0.85) +
        { if (is.null(m$label_col)) lab_geom(aes(label = txt, colour = estimator))
          else lab_geom(aes(label = txt), colour = m$label_col) } +
        facet_grid(estimator ~ panel) +
        scale_colour_manual(values = m$col, guide = "none") +
        scale_fill_manual(values = m$col, guide = "none") +
        scale_x_continuous(breaks = m$x_breaks) +
        scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
        coord_cartesian(ylim = m$ylim) +
        labs(title = m$title, subtitle = m$subtitle,
            x = NULL, y = m$ylab) +
        my_theme +
        theme(
            plot.background  = element_rect(fill = m$surface, colour = NA),
            panel.background = element_rect(fill = m$surface, colour = NA),
            panel.spacing    = unit(14, "pt"),
            strip.text       = element_text(colour = INK, size = 10,
                                            face = "bold",
                                            margin = margin(b = 4, t = 2)),
            plot.title       = element_text(hjust = 0, size = rel(1.30)),
            plot.subtitle    = element_text(size = rel(0.95), margin = margin(b = 4)),
            plot.caption     = element_text(size = rel(0.75), lineheight = 1.1))
}

for (nm in names(fans)) {
    fan <- readRDS(file.path(out_dir, sprintf("fig_IE_between_model_fan_%s_data.rds", nm)))
    p <- draw_fan(fan)
    if (interactive()) print(p)
    ggsave(fan$meta$outfile, p, width = fan$meta$width, height = fan$meta$height,
           dpi = fan$meta$dpi, bg = fan$meta$surface)
}

## ========================================================================== ##
## 8. Summary ------------------------------------------------------------------
## ========================================================================== ##
pts_2100 <- fq %>%
    filter(component == "IE", method == M_ANA, year == max(year)) %>%
    select(ssp, estimator, L, point)

tab_all <- dr %>%
    group_by(ssp, estimator, method, L) %>%
    summarise(draws = n(), median = median(IE_2100), sd = sd(IE_2100),
              q05 = quantile(IE_2100, .05), q95 = quantile(IE_2100, .95),
              q025 = quantile(IE_2100, .025), q975 = quantile(IE_2100, .975),
              p_mitigate = mean(IE_2100 > 0), .groups = "drop") %>%
    left_join(pts_2100, by = c("ssp", "estimator", "L")) %>%
    mutate(method = factor(method, levels = c(M_ANA, M_RES)),
           ssp = factor(ssp, levels = SSPS)) %>%
    arrange(ssp, method, estimator, L) %>%
    transmute(ssp, estimator, L, method, draws,
              `IE 2100 (pp)` = round(100 * point, 2),
              `median (pp)`  = round(100 * median, 2),
              `sd (pp)`      = round(100 * sd, 2),
              `90% CI lo`    = round(100 * q05, 2),
              `90% CI hi`    = round(100 * q95, 2),
              `95% CI lo`    = round(100 * q025, 2),
              `95% CI hi`    = round(100 * q975, 2),
              `P(IE > 0)`    = round(p_mitigate, 3))
tab     <- tab_all %>% filter(ssp == SSP) %>% select(-ssp)
tab_ssp <- tab_all %>% filter(estimator == "IFE", L == L_SSP, method == M_ANA) %>%
    select(-estimator, -L, -method)

options(width = 150)
sink(file.path(out_dir, "IE_between_model_uncertainty.txt"))
cat("BETWEEN-MODEL INTERACTIVE CONTRIBUTION: BOOTSTRAP UNCERTAINTY\n")
cat("=============================================================\n\n")
cat("Scenario:", SSP, "| draws:", NDRAW, "| projected countries:", nrow(inp$cl), "\n")
cat(SMP_LAB, "\n")
cat(CLIM_LAB, "\n\n")
cat("IE^between_t = delta^M8_t - delta^M4_t, the difference between the two\n")
cat("SEPARATELY ESTIMATED models plotted in 8_plot_global_path.R. Contrast 9-2,\n")
cat("which zeroes the interaction coefficients inside the M = 8 fit.\n")
cat("A POSITIVE value means the interactive model projects milder damages.\n\n")
cat("Both models are fitted to the same panel, so every draw keeps the two\n")
cat("PAIRED. AFE and IFE both draw from the stacked-score joint covariance of\n")
cat("3-16_joint_covariance_main.R (meat:", MEAT, "); these are the bands of the\n")
cat("figures. AFE is also refit on each resampled country panel, as a check.\n")
cat("Drawing the two models independently inflates the 90% band by the factor\n")
cat("in the 'indep infl' columns of the third table.\n")
cat("Units: percentage points of the 2100 GDP ratio.\n\n")
print(as.data.frame(tab), row.names = FALSE)

cat(sprintf("\n\n--- IFE, L = %d, every scenario (analytic draws, the same in each) ---\n\n",
            L_SSP))
print(as.data.frame(tab_ssp), row.names = FALSE)

cat(sprintf("\n\n--- Do the two paired routes agree? (%s, 90%% width of IE_2100) ---\n\n", SSP))
cat("AFE is the only estimator that can be both refit and drawn analytically,\n")
cat("so it is the only place the analytic route can be checked. 'AFE ratio' is\n")
cat("analytic / resampled: near 1 means the joint covariance reproduces what\n")
cat("actually refitting the models gives, which is the evidence that the\n")
cat("analytic bands of the figures can be trusted.\n")
if (all(val$`AFE ratio` < 1))
    cat("The ratio comes in below 1: the analytic route imposes normality on b_hat\n",
        "while resampling picks up its heavier tails, so read the analytic bands\n",
        "as, if anything, too narrow.\n", sep = "")
cat("The IFE V_bai column re-runs the analytic route with Bai's heteroskedastic\n")
cat("meat instead of the clustered one, as a sensitivity on that choice.\n")
cat("'indep infl' is what the 90% width of the analytic draws becomes if the M4\n")
cat("draws are shuffled against the M8 draws, i.e. if the pairing is thrown away.\n\n")
print(as.data.frame(val %>% mutate(across(where(is.numeric), ~round(.x, 3)))),
      row.names = FALSE)
sink()

cat("\nWrote figures/fig_IE_between_model_fan_{SSP5,all_SSPs}.png,\n",
    "output/IE_between_model_{path_quantiles,draws_2100}.csv and",
    "IE_between_model_uncertainty.txt\n\n")
print(as.data.frame(tab), row.names = FALSE)
cat("\n")
print(as.data.frame(tab_ssp), row.names = FALSE)
