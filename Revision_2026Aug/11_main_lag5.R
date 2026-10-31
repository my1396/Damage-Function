## ========================================================================== ##
## Main results: (5, 5, 5) model, IFE main and AFE robustness ------------------
##
## Lag length 5 for every climate term (lag selection by stabilization,
## 3-7_lag_stabilization.R), stationary sample, every observation with 5 lags
## available in 1971-2019 (5,510 obs). IFE: corrected Bai (2009) estimator,
## 4 factors, tolerance 1e-5. AFE: two-way FE + country quadratic trends.
## Both specifications: Interactive (M8) and Direct (M4).
##
## Coefficients and their JOINT covariance (both specifications, same
## observations) come from 3-10_IE_lag5_uncertainty.R:
##     output/IE_lag5_fits_lag5_tol1e-05.rds
## Uncertainty: 1,000 joint draws of (c_M8, c_M4) ~ N(c_hat, V_hat), with Bai's
## covariance for IFE (as elsewhere) and the country-clustered one for AFE. The
## same draw gives the Interactive path, the Direct path and their difference.
##
## Reports, for SSP126 / 245 / 370 / 585:
##   1. global 2100 GDP impact, Interactive and Direct, and the contemporaneous
##      (L = 0) models on the same observations for comparison;
##   2. the between-model interactive contribution IE = delta^M8 - delta^M4;
##   3. country-level sign categories (Direct, IE, Interactive) at 2100;
##   4. figures: global paths, 2100 impact vs warming, IE, country categories.
##
## Usage: Rscript 11_main_lag5.R [L] [climate] [impute]
##   L = 5 by default; L = 1 for the (1,1,1) comparison, estimated on the same
##   observations by 3-10 ... lag5 1e-5 1
##   climate = raw (default) | obs | obs_ar6, the climate inputs of the
##   projections (PROJ_CLIMATE in _projection_common.R); non-default settings
##   add _<climate> to the output stem
##   impute = corrected (default) | original, the IFE fill of missing cells in
##   3-10 (fits ..._origimpute.rds); original adds _origimpute to the stem
## Out: output/main_lag<L>[_<climate>]_{global,paths,country}.csv , .txt
##      figures/fig_main_lag<L>[_<climate>]_{paths,impact_2100,IE_2100,country_categories}.png
## ========================================================================== ##

suppressMessages(library(tidyverse))
library(parallel)

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source(file.path(root_dir, "Revision_2026Aug", "_projection_common.R"))
source("/Users/menghan/Library/CloudStorage/OneDrive-Norduniversitet/_shared-resources/scripts/_fig_theme.R")
cat_env <- new.env()
sys.source(file.path(root_dir, "Revision_2026Aug", "_fig_theme.R"), envir = cat_env)
CAT_LEVELS <- cat_env$CAT_LEVELS; FLIP_COL <- cat_env$FLIP_COL
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")

## lag length from the command line (default 5), e.g.  Rscript 11_main_lag5.R 1
args      <- commandArgs(trailingOnly = TRUE)
LAG       <- if (length(args) >= 1) as.integer(args[1]) else 5
PROJ_CLIMATE <- if (length(args) >= 2) args[2] else "raw"
IFE_IMPUTE   <- if (length(args) >= 3) args[3] else "corrected"
CLIM_LAB  <- c(raw = "Climate: raw CMIP6 multi-model trends.",
               obs = "Climate: observed 2010-2019 baseline + raw CMIP6 trends.",
               obs_ar6 = "Climate: observed 2010-2019 baseline + CMIP6 trends rescaled to IPCC AR6 warming.")[[PROJ_CLIMATE]]
FIT_FILE  <- file.path(out_dir, sprintf("IE_lag5_fits_lag5%s_tol1e-05%s.rds",
                                        if (LAG != 5) paste0("_L", LAG) else "",
                                        if (IFE_IMPUTE == "original") "_origimpute" else ""))
STEM      <- paste0("main_lag", LAG,                       # output / figure stem
                    if (PROJ_CLIMATE != "raw") paste0("_", PROJ_CLIMATE) else "",
                    if (IFE_IMPUTE == "original") "_origimpute" else "")
LAG_LAB   <- if (LAG == 1) "1 lag" else paste(LAG, "lags")
MOD_LAB   <- paste0(LAG, "-lag model")
NDRAW     <- 1000
SEED      <- 20260814
SSPS      <- c("SSP126", "SSP245", "SSP370", "SSP585")
SSP_LABEL <- c(SSP126 = "SSP1-2.6", SSP245 = "SSP2-4.5", SSP370 = "SSP3-7.0", SSP585 = "SSP5-8.5")
MEAT      <- c(IFE = "V_bai", AFE = "V_clu")
COL       <- c(IFE = "#eb6834", AFE = "#2a78d6")
SPEC_OF   <- c(M8 = "Interactive", M4 = "Direct")

Fit <- readRDS(FIT_FILE)
L  <- Fit$L
RG <- Fit$RG
stopifnot(Fit$sample == "lag5", Fit$tol <= 1e-5, Fit$L == LAG)

## ========================================================================== ##
## 1. Helpers ------------------------------------------------------------------
## ========================================================================== ##
draw_joint <- function(b, V, n) {
    V <- (V + t(V)) / 2
    ev <- eigen(V, symmetric = TRUE); ev$values[ev$values < 0] <- 0
    A <- ev$vectors %*% diag(sqrt(ev$values), length(ev$values))
    D <- matrix(b, n, length(b), byrow = TRUE) + matrix(rnorm(n * length(b)), n) %*% t(A)
    colnames(D) <- names(b); D
}

## (LL + 1) x M beta matrix of model m from the stacked coefficient vector
B_of <- function(bb, m, LL) {
    regs <- RG[[m]]
    B <- matrix(0, LL + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- bb[paste0(m, ".", regs)]
    if (LL >= 1) for (j in 1:LL) B[j + 1, ] <- bb[paste0(m, ".l", j, "_", regs)]
    B
}

summ_2100 <- function(x, pt) tibble(point = pt, median = median(x),
                                    q05 = quantile(x, .05), q95 = quantile(x, .95),
                                    p_loss = mean(x < 0), p_worse_than_50pct = mean(x < -0.5),
                                    p_pos = mean(x > 0))

warm <- map_dfr(SSPS, function(ssp) {
    inp <- load_projection_inputs(ssp, root_dir)
    w <- inp$POP[, 1] / sum(inp$POP[, 1])
    tibble(ssp = ssp, dT = sum(w * inp$cl$tmp_trend * PROJ_HORIZ))
}) %>% mutate(ssp_lab = factor(sprintf("%s\n+%.1f °C", SSP_LABEL[ssp], dT),
                               levels = sprintf("%s\n+%.1f °C", SSP_LABEL[ssp], dT)))

## ========================================================================== ##
## 2. Projections: estimator x lag set x scenario ------------------------------
## ========================================================================== ##
jobs <- expand_grid(est = c("IFE", "AFE"), lagset = c(LAG_LAB, "Contemporaneous"), ssp = SSPS)
res <- mclapply(seq_len(nrow(jobs)), function(r) {
    est <- jobs$est[r]; ssp <- jobs$ssp[r]
    five <- jobs$lagset[r] == LAG_LAB
    jv  <- if (five) Fit$JV[[est]] else Fit$JV0[[est]]
    LL  <- if (five) L else 0
    inp <- load_projection_inputs(ssp, root_dir)
    path <- function(bb, m) global_delta(eta_matrix(inp$cl, B_of(bb, m, LL), RG[[m]]),
                                         inp$G, inp$POP, inp$gp0)
    set.seed(SEED)
    D  <- draw_joint(jv$b, jv[[MEAT[[est]]]], NDRAW)
    P8 <- t(apply(D, 1, path, m = "M8")); P4 <- t(apply(D, 1, path, m = "M4"))
    pt8 <- path(jv$b, "M8"); pt4 <- path(jv$b, "M4")
    H  <- PROJ_HORIZ
    glob <- bind_rows(
        summ_2100(P8[, H], pt8[H]) %>% mutate(model = "Interactive"),
        summ_2100(P4[, H], pt4[H]) %>% mutate(model = "Direct"),
        summ_2100(P8[, H] - P4[, H], pt8[H] - pt4[H]) %>% mutate(model = "IE (Interactive - Direct)")) %>%
        mutate(estimator = est, lagset = jobs$lagset[r], ssp = ssp, .before = 1)

    paths <- NULL; country <- NULL
    if (five) {
        q <- function(P, pt, m) tibble(year = PROJ_YEARS, point = pt,
                                       q05 = apply(P, 2, quantile, .05),
                                       q50 = apply(P, 2, quantile, .50),
                                       q95 = apply(P, 2, quantile, .95), model = m)
        paths <- bind_rows(q(P8, pt8, "Interactive"), q(P4, pt4, "Direct")) %>%
            mutate(estimator = est, ssp = ssp, .before = 1)
        cd <- function(m) country_delta(eta_matrix(inp$cl, B_of(jv$b, m, LL), RG[[m]]), inp$G)[, H]
        country <- tibble(estimator = est, ssp = ssp, ISO_C3 = inp$cl$ISO_C3,
                          delta_int = cd("M8"), delta_dir = cd("M4")) %>%
            mutate(IE = delta_int - delta_dir)
    }
    list(glob = glob, paths = paths, country = country)
}, mc.cores = min(16, nrow(jobs)))
stopifnot(!vapply(res, inherits, logical(1), "try-error"))
glob    <- map_dfr(res, "glob")
paths   <- map_dfr(res, "paths")
country <- map_dfr(res, "country")

## country sign categories, as in 8-2 (Dir = Direct, All = Interactive)
sgn <- function(x) if_else(x >= 0, "positive", "negative")
country <- country %>%
    mutate(category = if_else(sign(delta_dir) != sign(delta_int), "flip",
                              paste(sgn(delta_dir), sgn(IE), sgn(delta_int), sep = "_")))
cat_share <- country %>% count(estimator, ssp, category) %>%
    group_by(estimator, ssp) %>% mutate(share = n / sum(n)) %>% ungroup()
cat_summary <- country %>% group_by(estimator, ssp) %>%
    summarise(countries = n(), share_IE_pos = mean(IE > 0),
              share_int_neg = mean(delta_int < 0), share_dir_neg = mean(delta_dir < 0),
              share_flip = mean(sign(delta_int) != sign(delta_dir)),
              median_int = median(delta_int), median_dir = median(delta_dir),
              median_IE = median(IE), .groups = "drop")

## ========================================================================== ##
## 3. Figures ------------------------------------------------------------------
## ========================================================================== ##
base_theme <- my_theme + theme(plot.background = element_rect(fill = "white", colour = NA))
pct <- scales::percent_format(accuracy = 1)

## 3a. global paths, 5 lags
YP <- c(-1, 0.6)
pp <- paths %>% left_join(warm, by = "ssp") %>%
    mutate(model = factor(model, levels = c("Direct", "Interactive")),
           estimator = factor(estimator, levels = c("IFE", "AFE")))
clip_p <- pp %>% filter(q05 < YP[1] | q95 > YP[2]) %>% distinct(estimator, model, ssp)
p1 <- ggplot(pp, aes(year, colour = estimator, fill = estimator)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_ribbon(aes(ymin = q05, ymax = q95), alpha = 0.16, colour = NA) +
    geom_line(aes(y = point), linewidth = 0.85) +
    facet_grid(model ~ ssp_lab) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_fill_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = c(2025, 2050, 2075, 2100)) +
    scale_y_continuous(labels = pct) +
    coord_cartesian(ylim = YP) +
    labs(title = paste0("Global GDP impact of climate change, ", MOD_LAB),
         subtitle = "Line = point estimate, band = 90% interval (1,000 coefficient draws). IFE is the main estimator, AFE the robustness check.",
         x = NULL, y = "GDP per capita relative to no climate change",
         caption = paste0("Stationary sample, 1971-2019 (observations with 5 lags available), ", LAG_LAB, " of every climate term. Warming = population-weighted change ",
                          "in country temperature, 2021-2100.\n", CLIM_LAB,
                          if (nrow(clip_p)) sprintf("\nVertical range clipped at %+.0f%% / %+.0f%% for: %s.",
                                                    100 * YP[1], 100 * YP[2],
                                                    paste(sprintf("%s %s %s", SSP_LABEL[clip_p$ssp], clip_p$estimator,
                                                                  clip_p$model), collapse = ", ")) else "")) +
    base_theme
ggsave(file.path(fig_dir, paste0("fig_", STEM, "_paths.png")), p1, width = 10, height = 6.2, dpi = 300, bg = "white")

## 3b. 2100 impact against warming: 5 lags (filled) vs contemporaneous (open)
YI <- c(-1, 1)
gi <- glob %>% filter(model != "IE (Interactive - Direct)") %>% left_join(warm, by = "ssp") %>%
    mutate(model = factor(model, levels = c("Direct", "Interactive")),
           estimator = factor(estimator, levels = c("IFE", "AFE")),
           lagset = factor(lagset, levels = c(LAG_LAB, "Contemporaneous")),
           grp = interaction(estimator, lagset),
           off = setNames(c(-0.27, -0.09, 0.09, 0.27),
                          c(paste0("IFE.", LAG_LAB), "IFE.Contemporaneous",
                            paste0("AFE.", LAG_LAB), "AFE.Contemporaneous"))[as.character(grp)],
           x = dT + off, hi_clip = q95 > YI[2])
p2 <- ggplot(gi, aes(x, point, colour = estimator, shape = lagset)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_linerange(aes(ymin = pmax(q05, YI[1]), ymax = pmin(q95, YI[2])), linewidth = 0.6) +
    geom_point(size = 2.6, fill = "white", stroke = 1.1) +
    geom_text(data = gi %>% filter(hi_clip), aes(y = YI[2], label = sprintf("↑%+.0f%%", 100 * q95)),
              vjust = -0.4, size = 2.4, colour = INK_SOFT, show.legend = FALSE) +
    facet_wrap(~ model, nrow = 1) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_shape_manual(values = setNames(c(16, 21), c(LAG_LAB, "Contemporaneous")), name = NULL) +
    scale_x_continuous(breaks = warm$dT, labels = SSP_LABEL[warm$ssp], expand = expansion(add = 0.6)) +
    scale_y_continuous(labels = pct) +
    coord_cartesian(ylim = c(YI[1], YI[2] + 0.12), clip = "off") +
    labs(title = paste0("Global GDP impact in 2100: ", MOD_LAB, " vs contemporaneous model"),
         subtitle = "Point estimate with 90% interval; scenarios placed at their warming. Same observations for both lag structures.",
         x = NULL, y = "GDP per capita in 2100 relative to no climate change",
         caption = paste("Arrows give the upper end of intervals beyond the plotted range.", CLIM_LAB)) +
    base_theme + theme(axis.text.x = element_text(size = rel(0.8)))
ggsave(file.path(fig_dir, paste0("fig_", STEM, "_impact_2100.png")), p2, width = 10, height = 4.8, dpi = 300, bg = "white")

## 3c. between-model interactive contribution at 2100, 5 lags
YE <- c(-0.5, 0.5)
ge <- glob %>% filter(model == "IE (Interactive - Direct)", lagset == LAG_LAB) %>%
    left_join(warm, by = "ssp") %>%
    mutate(estimator = factor(estimator, levels = c("IFE", "AFE")),
           side = if_else(estimator == "IFE", -1, 1), x = dT + side * 0.14,
           x_lab = x + side * 0.06, hjust = if_else(side < 0, 1, 0),
           lo_clip = q05 < YE[1], hi_clip = q95 > YE[2])
p3 <- ggplot(ge, aes(x, point, colour = estimator)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_linerange(aes(ymin = pmax(q05, YE[1]), ymax = pmin(q95, YE[2])), linewidth = 0.7) +
    geom_point(size = 2.6) +
    ## P(IE > 0) beside the top of each interval; a clipped interval also gives its upper end
    geom_text(aes(x = x_lab, y = pmin(q95, YE[2]), hjust = hjust,
                  label = if_else(hi_clip, sprintf("%.2f (↑%+.0f%%)", p_pos, 100 * q95),
                                  sprintf("%.2f", p_pos))),
              vjust = 0.2, size = 2.7, colour = INK_SOFT, show.legend = FALSE) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = warm$dT, labels = SSP_LABEL[warm$ssp], expand = expansion(add = 0.6)) +
    scale_y_continuous(labels = pct) +
    coord_cartesian(ylim = c(YE[1], YE[2] + 0.06), clip = "off") +
    labs(title = paste0("Interactive contribution in 2100, ", MOD_LAB),
         subtitle = expression("IE = " * delta^Interactive - delta^Direct *
                               ", drawn jointly. Positive = interactions mitigate. Numbers: P(IE > 0)."),
         x = NULL, y = "IE, share of 2100 GDP",
         caption = "Point estimate with 90% interval. (↑x%): upper end of an interval beyond the plotted range.") +
    base_theme
ggsave(file.path(fig_dir, paste0("fig_", STEM, "_IE_2100.png")), p3, width = 8, height = 4.6, dpi = 300, bg = "white")

## 3d. country sign categories
leg <- bind_rows(CAT_LEVELS %>% transmute(category, colour, label = sprintf("Group %d: (%s)", group, triple)),
                 tibble(category = "flip", colour = FLIP_COL, label = "Sign reversal"))
stopifnot(all(setdiff(cat_share$category, "flip") %in% CAT_LEVELS$category))
g4 <- cat_share %>% left_join(leg, by = "category") %>%
    mutate(label = factor(label, levels = leg$label),
           estimator = factor(estimator, levels = c("IFE", "AFE")),
           ssp_y = factor(SSP_LABEL[ssp], levels = rev(SSP_LABEL[SSPS])))
p4 <- ggplot(g4, aes(share, ssp_y, fill = label)) +
    geom_col(width = 0.7, colour = "white", linewidth = 0.6, position = position_stack(reverse = TRUE)) +
    geom_text(data = g4 %>% filter(share >= 0.08), aes(label = sprintf("%.0f%%", 100 * share)),
              position = position_stack(vjust = 0.5, reverse = TRUE),
              colour = "white", size = 3, fontface = "bold") +
    facet_wrap(~ estimator, nrow = 1) +
    scale_fill_manual(values = setNames(leg$colour, leg$label), name = NULL, drop = TRUE) +
    scale_x_continuous(labels = pct, expand = expansion(mult = c(0, 0.01))) +
    labs(title = paste0("Country-level categories in 2100, ", MOD_LAB),
         subtitle = expression("Share of countries by sign of (" * delta^Direct * ", IE, " * delta^Interactive * ")"),
         x = "Share of countries", y = NULL,
         caption = "Group 1 (-, +, -): damaged under both specifications, interactions mitigate.") +
    base_theme + theme(panel.grid.major.y = element_blank(), panel.spacing = unit(28, "pt"),
                       plot.margin = margin(5.5, 16, 5.5, 5.5))
ggsave(file.path(fig_dir, paste0("fig_", STEM, "_country_categories.png")), p4, width = 10, height = 3.8, dpi = 300, bg = "white")

## ========================================================================== ##
## 4. Export -------------------------------------------------------------------
## ========================================================================== ##
write_csv(glob,    file.path(out_dir, paste0(STEM, "_global.csv")))
write_csv(paths,   file.path(out_dir, paste0(STEM, "_paths.csv")))
write_csv(country, file.path(out_dir, paste0(STEM, "_country.csv")))

fmt <- function(p, a, b) sprintf("%+.1f [%+.1f, %+.1f]", 100 * p, 100 * a, 100 * b)
sink(file.path(out_dir, paste0(STEM, ".txt")))
cat(sprintf("MAIN RESULTS: %s (IFE main, AFE robustness)\n", toupper(MOD_LAB)))
cat("=====================================================\n\n")
cat(sprintf("Stationary sample, %d-%d, %d obs, %d countries; IFE tol %g; %d joint draws.\n",
            Fit$years[1], Fit$years[2], Fit$nobs, Fit$countries, Fit$tol, NDRAW))
cat(CLIM_LAB, "\n\n")
cat("--- Global 2100 impact, % (point [90% interval]) ---\n")
print(as.data.frame(glob %>% mutate(cell = fmt(point, q05, q95)) %>%
    select(estimator, lagset, ssp, model, cell) %>%
    pivot_wider(names_from = model, values_from = cell)), row.names = FALSE)
cat("\n--- P(loss), P(loss > 50%), P(IE > 0) ---\n")
print(as.data.frame(glob %>% transmute(estimator, lagset, ssp, model,
                                       p_loss = round(p_loss, 3), p50 = round(p_worse_than_50pct, 3),
                                       p_pos = round(p_pos, 3))), row.names = FALSE)
cat(sprintf("\n--- Country level, %s, 2100 ---\n", LAG_LAB))
print(as.data.frame(cat_summary %>% mutate(across(starts_with("share"), ~round(100 * .x, 1)),
                                           across(starts_with("median"), ~round(100 * .x, 1)))),
      row.names = FALSE)
cat("\n--- Category shares (%) ---\n")
print(as.data.frame(cat_share %>% mutate(share = round(100 * share, 1)) %>% select(-n) %>%
                        pivot_wider(names_from = category, values_from = share, values_fill = 0)),
      row.names = FALSE)
sink()
cat(readLines(file.path(out_dir, paste0(STEM, ".txt"))), sep = "\n")
