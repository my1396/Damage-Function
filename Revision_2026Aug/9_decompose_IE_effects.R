## ========================================================================== ##
## Within-model decomposition of the M = 8 projection --------------------------
##
## Decomposing the M = 8 projection into DIRECT and INTERACTIVE contributions.
## Within model comparison:
##   direct terms      : T, T^2, P, P^2                  (REGS_DIRECT)
##   interactive terms : TP, T^2P, TP^2, T^2P^2          (the other four)
##
## The growth-rate impact is exactly additive, because eta is linear in beta:
##     eta^All_t = eta^Dir_t + eta^IE_t
## The GDP path is NOT, because damages compound. Following eq. (13) of the
## paper, the interactive contribution is therefore defined as the difference
## of two compounded pathways:
##     IE-effects_t = delta^All_t - delta^Dir_t
## where delta^Dir uses the same estimated coefficients but zeroes the four
## interaction terms, on every lag (identical to the paper's x^Dir
## construction).
##
## A POSITIVE IE-effect means interactions MITIGATE damages.
##
## Main sample: the 112 countries observed in at least 75% of the 58 years from
## 1962 to 2019, every observation with L lags of climate available, L = 0 and
## L = 5, plain lags; the M = 8 models of tab_cumulative_main
## (3-14_main_fits.R). Climate: observed 2010-2019 baseline and CMIP6 trends
## rescaled to IPCC AR6 warming (PROJ_CLIMATE = "obs_ar6"), as in
## 8_plot_global_path.R, whose M = 8 path delta^All must reproduce.
##
## In : output/main_fits.rds (3-14), output/global_damage_path.csv
##      (8_plot_global_path.R; check only)
## Out: figures/fig_IE_decomposition.png
##      output/IE_decomposition.csv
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
SSP     <- "SSP585"
SSP_LABEL <- c(SSP126 = "SSP1-2.6", SSP245 = "SSP2-4.5", SSP370 = "SSP3-7.0", SSP585 = "SSP5-8.5")
YEARS   <- PROJ_YEARS
LAGS    <- c(0, 5)
regs    <- REGS_INTERACT
ie_regs <- setdiff(REGS_INTERACT, REGS_DIRECT)   # the four interaction terms

COL_ALL <- "#2a78d6"
COL_DIR <- "#52514e"
FILL_IE <- "#2a78d6"
SURFACE <- "white"

fits <- readRDS(file.path(out_dir, "main_fits.rds"))
inp  <- load_projection_inputs(SSP, root_dir, climate = PROJ_CLIMATE)
POPW <- sweep(inp$POP, 2, colSums(inp$POP), "/")

## (L + 1) x M beta matrix from the plain-lag coefficient vector
B_of <- function(b, L) {
    B <- matrix(0, L + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- b[regs]
    if (L > 0) for (j in 1:L) B[j + 1, ] <- b[paste0("l", j, "_", regs)]
    B
}

## ========================================================================== ##
## 1. Decompose into delta^Dir and IE-effects ----------------------------------
## ========================================================================== ##
decompose <- function(est, L) {
    B <- B_of(fits[[sprintf("Interactive | L=%d | %s", L, est)]]$b, L)
    Ball <- B
    Bdir <- B; Bdir[, ie_regs] <- 0         # zero the interaction coefficients
    eta_all <- eta_matrix(inp$cl, Ball, regs)
    eta_dir <- eta_matrix(inp$cl, Bdir, regs)
    eta_ie  <- eta_all - eta_dir            # exact: eta is linear in beta

    d_all <- global_delta(eta_all, inp$G, inp$POP, inp$gp0)
    d_dir <- global_delta(eta_dir, inp$G, inp$POP, inp$gp0)

    tibble(year = YEARS, estimator = est, L = L,
           delta_all = d_all, delta_dir = d_dir,
           IE_effect = d_all - d_dir,
           eta_all = colSums(eta_all * POPW),
           eta_dir = colSums(eta_dir * POPW),
           eta_ie  = colSums(eta_ie  * POPW))
}

dec <- expand_grid(est = c("AFE", "IFE"), L = LAGS) %>%
    pmap_dfr(function(est, L) decompose(est, L)) %>%
    mutate(panel = factor(paste0("L = ", L), levels = paste0("L = ", LAGS)),
           IE_share = IE_effect / abs(delta_dir))

## delta^All is the M = 8 path of 8_plot_global_path.R
gp <- read_csv(file.path(out_dir, "global_damage_path.csv"), show_col_types = FALSE)
for (est in c("AFE", "IFE")) for (L in LAGS)
    stopifnot(isTRUE(all.equal(
        unname(dec$delta_all[dec$estimator == est & dec$L == L]),
        gp$delta[gp$spec == "Interactive" & gp$estimator == est & gp$L == L])))

write_csv(dec, file.path(out_dir, "IE_decomposition.csv"))

## ========================================================================== ##
## 2. Plot: delta^All vs delta^Dir, gap = IE-effects ---------------------------
## ========================================================================== ##
dec <- read_csv(file.path(out_dir, "IE_decomposition.csv"), show_col_types = FALSE) %>%
    mutate(panel = factor(panel, levels = paste0("L = ", LAGS)))
ends <- dec %>% group_by(estimator, panel) %>% filter(year == max(year)) %>% ungroup()

p <- ggplot(dec, aes(year)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_ribbon(aes(ymin = delta_dir, ymax = delta_all),
        fill = FILL_IE, alpha = 0.16
    ) +
    geom_line(aes(y = delta_dir, colour = "Direct terms only"), linewidth = 0.7) +
    geom_line(aes(y = delta_all, colour = "All terms"), linewidth = 0.7) +
    ## top-left of each panel, clear of both paths (they start at 0 in 2021)
    geom_text(
        data = ends,
        aes(label = sprintf("IE in 2100: %+.2f pp", 100 * IE_effect)),
        x = -Inf, y = Inf, hjust = -0.08, vjust = 1.6, size = 2.9, fontface = "bold",
        colour = COL_ALL
    ) +
    facet_grid(estimator ~ panel) +
    scale_colour_manual(
        values = c(
            "All terms" = COL_ALL,
            "Direct terms only" = COL_DIR
        ),
        breaks = c("All terms", "Direct terms only")
    ) +
    scale_x_continuous(breaks = c(2025, 2050, 2075, 2100)) +
    scale_y_continuous(
        labels = scales::percent_format(accuracy = 1),
        expand = expansion(mult = c(0.06, 0.10))
    ) +
    labs(
        title = "Direct and interactive contributions to projected GDP impact",
        subtitle = paste0(
            SSP_LABEL[[SSP]], ", M = 8 specification, population-weighted. ",
            "Shaded gap = interactive contribution.\n",
            "Main sample: the ", length(CNTRY), " countries observed in at least 75% of ",
            "the 58 years from 1962 to 2019."
        ),
        x = NULL,
        y = expression(delta[t] ~ "= GDP(CC) / GDP(no CC) - 1"),
        caption = expression(
            atop(
                '"Direct terms only" applies the same estimated coefficients with the four interaction terms set to zero ' ~ x^Dir ~ ".",
                "IE-effects =" ~ delta^All - delta^Dir ~
                    ". A POSITIVE value means interactions MITIGATE damages."
            )
        )
    ) +
    my_theme +
    theme(
        plot.background  = element_rect(fill = SURFACE, colour = NA),
        panel.background = element_rect(fill = SURFACE, colour = NA),
        plot.title       = element_text(hjust = 0),
        panel.spacing = unit(14, "pt"),
        strip.text = element_text(
            colour = INK, face = "bold",
            margin = margin(b = 4, t = 2)
        ),
        plot.caption = element_text(
            colour = INK_MUTED, size = 8, hjust = 0,
            margin = margin(t = 10),
            lineheight = 0.6
        ),
        legend.title = element_blank(),
        legend.key.width = unit(18, "pt"),
        legend.box.margin = margin(b = -5),
        legend.margin = margin(b = -5)
    )
if (interactive()) print(p)
ggsave(file.path(fig_dir, "fig_IE_decomposition.png"), p,
       width = 8.8, height = 5.8, dpi = 300, bg = SURFACE)

## ========================================================================== ##
## 3. Summary ------------------------------------------------------------------
## ========================================================================== ##
cat("Wrote figures/fig_IE_decomposition.png and output/IE_decomposition.csv\n\n")
cat(sprintf("=== GDP impact at 2100 (%s): total, direct-only, and interactive contribution ===\n",
            SSP))
print(as.data.frame(
    dec %>% filter(year == 2100) %>%
        transmute(estimator, L,
                  `delta_All(%)`  = round(100 * delta_all, 2),
                  `delta_Dir(%)`  = round(100 * delta_dir, 2),
                  `IE (pp)`       = round(100 * IE_effect, 2),
                  `IE as % of Dir` = round(100 * IE_share, 2))),
    row.names = FALSE)

cat("\n=== growth-rate impact in 2100 (exact additive split, pop-weighted) ===\n")
print(as.data.frame(
    dec %>% filter(year == 2100) %>%
        transmute(estimator, L,
                  eta_All = round(eta_all, 5),
                  eta_Dir = round(eta_dir, 5),
                  eta_IE  = round(eta_ie, 5),
                  `IE share of eta (%)` = round(100 * eta_ie / eta_all, 2))),
    row.names = FALSE)
