## ========================================================================== ##
## Lag-length diagnostics: does the lag structure converge? --------------------
##
## Fig 1  cumulative marginal effect dy/dT against lag length L = 0..10
##        (y = growth of GDP pc), at median precipitation and
##          fig_lag_marginal_effect.png    the median and 90th percentile
##                                         temperature (hot)
##          fig_lag_marginal_effect_cold-med-hot.png
##                                         also the 10th percentile (cold)
##          fig_lag_marginal_effect_cold-med-hot_interactive.png
##                                         the same, Interactive specification
##                                         only
##          fig_lag_marginal_effect_gdpw-cold-med-hot_interactive.png
##                                         four panels: the GDP-weighted
##                                         effect (3-8) and the three points,
##                                         Interactive, pp per degree C
##        Main sample: the 112 countries observed in at least 75% of the 58
##        years from 1962 to 2019, every model on the observations with 10
##        lags available (3-12_lag_stabilization_main.R).
## Fig 2  projected 2100 GDP impact relative to L = 0, against L (stationary
##        sample, 5_projection_lagged.R)
##
## If the curves flatten, the distributed lag has been fully captured. If they
## are still moving at the selected L, the dynamics are not pinned down by the
## data.
##
## In : output/lag_stabilization_main_me.csv , lag_stabilization_main.csv
##      (3-12_lag_stabilization_main.R)
##      output/projection_lagged_global.csv  (5_projection_lagged.R)
## Out: figures/fig_lag_marginal_effect{,_cold-med-hot,_cold-med-hot_interactive}.png
##      figures/fig_lag_marginal_effect_gdpw-cold-med-hot_interactive.png
##      figures/fig_lag_projection_ratio.png
##      + matching *_data.csv table views in output/
## ========================================================================== ##

suppressMessages(library(tidyverse))

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source("/Users/menghan/Documents/_shared-resources/scripts/_fig_theme.R")
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

## palette: categorical slots 1 & 2, validated for CVD + contrast
COL     <- c(AFE = "#2a78d6", IFE = "#eb6834")
SURFACE <- "white"

## ========================================================================== ##
## 1. Fig 1: cumulative marginal effect vs L -----------------------------------
## ========================================================================== ##
me <- read_csv(file.path(out_dir, "lag_stabilization_main_me.csv"), show_col_types = FALSE) %>%
    rename(L = n) %>%
    mutate(lo = dg_dT - 1.96 * se,
           hi = dg_dT + 1.96 * se,
           spec = factor(spec, levels = c("Direct", "Interactive")))

## panel labels carry the evaluation temperatures; rows from cold to hot
T_med  <- me$T_val[me$T_pct == "50%"][1]
pt_lab <- me %>%
    distinct(T_pct, T_val) %>%
    arrange(T_val) %>%
    mutate(pct = sub("%", "th pct", T_pct),
           lab = case_when(T_pct == "50%" ~ sprintf("Median T (%.1f °C)", T_val),
                           T_val < T_med  ~ sprintf("Cold, %s (%.1f °C)", pct, T_val),
                           TRUE           ~ sprintf("Hot, %s (%.1f °C)", pct, T_val)))
me <- me %>% mutate(panel = factor(pt_lab$lab[match(T_pct, pt_lab$T_pct)], levels = pt_lab$lab))
L_MAX <- max(me$L)
n_cty <- read_csv(file.path(out_dir, "lag_stabilization_main.csv"),
                  show_col_types = FALSE)$countries[1]

## one row per temperature point in pcts, one column per specification in specs
plot_me <- function(pcts, specs = c("Direct", "Interactive")) {
    d <- me %>%
        filter(T_pct %in% pcts, spec %in% specs) %>%
        mutate(panel = droplevels(panel))
    one <- length(specs) == 1                         # single column: spec in the subtitle
    sub_txt <- if (one) {
        paste0(specs, " specification, main sample (", n_cty, " countries),\n",
               "common sample with ", L_MAX, " lags available. ",
               sprintf("Median precipitation (%.2f).\n", d$P_val[1]),
               "Sum of distributed-lag coefficients; shaded band is the 95% interval.")
    } else {
        paste0("Sum of distributed-lag coefficients, main sample (", n_cty,
               " countries), common sample with ", L_MAX, " lags available.\n",
               sprintf("Median precipitation (%.2f). Shaded band is the 95%% interval.",
                       d$P_val[1]))
    }
    ## end labels, pushed apart when the two estimators end close together
    gap <- 0.07 * diff(range(c(d$lo, d$hi)))
    lab <- d %>%
        filter(L == L_MAX) %>%
        group_by(spec, panel) %>%
        mutate(y_lab = if (diff(range(dg_dT)) < gap) mean(dg_dT) + gap * (rank(dg_dT) - 1.5)
                       else dg_dT) %>%
        ungroup()
    ggplot(d, aes(L, dg_dT, colour = estimator, fill = estimator)) +
        geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
        geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.13, colour = NA) +
        geom_line(linewidth = 0.7) +
        geom_point(size = 2.2, stroke = 0.9, shape = 21, colour = SURFACE) +
        geom_text(data = lab, aes(y = y_lab, label = estimator), hjust = -0.25, size = 3.1,
                  fontface = "bold", show.legend = FALSE) +
        facet_grid(if (one) panel ~ . else panel ~ spec) +
        scale_colour_manual(values = COL, name = NULL) +
        scale_fill_manual(values = COL, name = NULL) +
        scale_x_continuous(breaks = 0:L_MAX, expand = expansion(mult = c(0.04, 0.10))) +
        labs(title = paste0("Cumulative effect of temperature on GDP per-capita growth (y),",
                            if (one) "\n" else " ", "by lag length"),
             subtitle = sub_txt,
             x = "Lag length L (years)",
             y = expression(partialdiff * y / partialdiff * T)) +
        my_theme +
        theme(legend.position = "none",               # redundant with the text labels
              plot.background = element_rect(fill = SURFACE, colour = NA))
}

ggsave(file.path(fig_dir, "fig_lag_marginal_effect.png"), plot_me(c("50%", "90%")),
       width = 9, height = 5.8, dpi = 300, bg = SURFACE)
ggsave(file.path(fig_dir, "fig_lag_marginal_effect_cold-med-hot.png"),
       plot_me(c("10%", "50%", "90%")),
       width = 9, height = 8.2, dpi = 300, bg = SURFACE)
ggsave(file.path(fig_dir, "fig_lag_marginal_effect_cold-med-hot_interactive.png"),
       plot_me(c("10%", "50%", "90%"), "Interactive"),
       width = 6.2, height = 8.2, dpi = 300, bg = SURFACE)

## ========================================================================== ##
## 2. Fig 1, four panels: GDP-weighted and cold / median / hot -----------------
## ========================================================================== ##
## Interactive specification: the GDP-weighted effect of
## fig_dl_cumulative_effect_main.png (3-8_plot_dl_cumulative.R) beside the three
## temperature points, in pp per degree C on one y scale. Dashed line: the
## selected lag length L_SEL.
L_SEL   <- 5
GW_LAB  <- "GDP-weighted average"
gw <- read_csv(file.path(out_dir, "lag_stabilization_main.csv"), show_col_types = FALSE) %>%
    filter(method == "DL", spec == "Interactive") %>%
    transmute(estimator, L = n, dg_dT = me_w, se, panel = GW_LAB)
d4 <- me %>%
    filter(spec == "Interactive") %>%
    transmute(estimator, L, dg_dT, se, panel = as.character(panel)) %>%
    bind_rows(gw) %>%
    mutate(across(c(dg_dT, se), ~ 100 * .x),          # percentage points
           lo = dg_dT - 1.96 * se, hi = dg_dT + 1.96 * se,
           panel = factor(panel, levels = c(GW_LAB, levels(me$panel))))
## panel labels (a), (b), ... in reading order
levels(d4$panel) <- sprintf("(%s) %s", letters[seq_len(nlevels(d4$panel))], levels(d4$panel))

## end labels, pushed apart when the two estimators end close together
gap4 <- 0.07 * diff(range(c(d4$lo, d4$hi)))
lab4 <- d4 %>%
    filter(L == L_MAX) %>%
    group_by(panel) %>%
    mutate(y_lab = if (diff(range(dg_dT)) < gap4) mean(dg_dT) + gap4 * (rank(dg_dT) - 1.5)
                   else dg_dT) %>%
    ungroup()

p4 <- ggplot(d4, aes(L, dg_dT, colour = estimator, fill = estimator)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_vline(xintercept = L_SEL, colour = INK_MUTED, linewidth = 0.3, linetype = "22") +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.13, colour = NA) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 2, stroke = 0.8, shape = 21, colour = SURFACE) +
    geom_text(data = lab4, aes(y = y_lab, label = estimator), hjust = -0.25, size = 3.1,
              fontface = "bold", show.legend = FALSE) +
    facet_wrap(~ panel, ncol = 2) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_fill_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = 0:L_MAX, expand = expansion(mult = c(0.04, 0.10))) +
    scale_y_continuous(labels = scales::number_format(accuracy = 0.01)) +
    labs(
         x = "Lag length L (years)",
         y = "Change in GDPpc growth (pp per °C)",
         caption = paste0(sprintf("Temperature points at median precipitation (%.2f m/yr). ",
                                  me$P_val[1]),
                          "GDP-weighted: each country's 2010-2019 climate, ",
                          "weights = mean GDP 2015-2019.")) +
    my_theme +
    theme(legend.position = "none",                   # redundant with the text labels
          plot.title = element_text(hjust = 0),
          strip.text = element_text(hjust = 0),
          plot.caption = element_text(hjust = 0),
          plot.background = element_rect(fill = SURFACE, colour = NA))
ggsave(file.path(fig_dir, "fig_lag_marginal_effect_gdpw-cold-med-hot_interactive.png"), p4,
       width = 9, height = 6.8, dpi = 300, bg = SURFACE)

## ========================================================================== ##
## 3. Fig 2: projection ratio vs L ---------------------------------------------
## ========================================================================== ##
gl <- read_csv(file.path(out_dir, "projection_lagged_global.csv"),
               show_col_types = FALSE) %>%
    filter(ssp == "SSP585") %>%
    mutate(spec = factor(spec, levels = c("Direct", "Interactive")))

lab2 <- gl %>% group_by(spec, estimator) %>% filter(L == max(L)) %>% ungroup()

p2 <- ggplot(gl, aes(L, ratio_bhm_vs_L0, colour = estimator)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = 0,
             fill = "#e34948", alpha = 0.07) +
    geom_hline(yintercept = 1, colour = INK_MUTED, linewidth = 0.3, linetype = "22") +
    geom_hline(yintercept = 0, colour = "#e34948", linewidth = 0.3) +
    geom_line(linewidth = 0.7) +
    geom_point(aes(fill = estimator), size = 2.2, stroke = 0.9,
               shape = 21, colour = SURFACE) +
    geom_text(data = lab2, aes(label = estimator), hjust = -0.25, size = 3.1,
              fontface = "bold", show.legend = FALSE) +
    facet_wrap(~spec) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_fill_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = 0:5, expand = expansion(mult = c(0.04, 0.16))) +
    scale_y_continuous(labels = scales::number_format(accuracy = 0.01)) +
    labs(title = "Projected 2100 GDP impact relative to the contemporaneous model",
         subtitle = "SSP585, population-weighted; dashed line = no change from L = 0",
         x = "Lag length L (years)",
         y = expression(delta[2100]~"/"~delta[2100]~"at L = 0"),
         caption = paste0("Values below 1 mean the lag structure reduces projected damages; ",
                          "above 1 means it increases them.\n",
                          "Shaded region below 0: the projected impact has changed SIGN ",
                          "(climate change becomes beneficial) -- these\nestimates are not ",
                          "credible and indicate the lag polynomial is no longer identified. ",
                          "Ratios rather than\nlevels are plotted so the comparison does not ",
                          "depend on the aggregation choice.")) +
    my_theme +
    theme(plot.background = element_rect(fill = SURFACE, colour = NA))
ggsave(file.path(fig_dir, "fig_lag_projection_ratio.png"), p2,
       width = 8.2, height = 4.2, dpi = 300, bg = SURFACE)

## ========================================================================== ##
## 4. Table views and console summary ------------------------------------------
## ========================================================================== ##
## table view (accessibility: never color-alone)
tbl <- me %>%
    select(spec, estimator, T_pct, T_val, P_val, L, dg_dT, se) %>%
    arrange(spec, estimator, T_val, L)
write_csv(tbl, file.path(out_dir, "fig_lag_marginal_effect_data.csv"))
write_csv(d4 %>% select(panel, estimator, L, dg_dT_pp = dg_dT, se_pp = se, lo, hi) %>%
              arrange(panel, estimator, L),
          file.path(out_dir, "fig_lag_marginal_effect_gdpw-cold-med-hot_interactive_data.csv"))
write_csv(gl %>% select(spec, estimator, L, delta_bhm, ratio_bhm_vs_L0),
          file.path(out_dir, "fig_lag_projection_ratio_data.csv"))

cat("Wrote:\n  figures/fig_lag_marginal_effect{,_cold-med-hot,_cold-med-hot_interactive}.png\n",
    " figures/fig_lag_marginal_effect_gdpw-cold-med-hot_interactive.png\n",
    " figures/fig_lag_projection_ratio.png\n",
    " + matching *_data.csv table views\n")

## quick console summary of convergence
cat("\n--- cumulative dg/dT by temperature point, pp per degree C ---\n")
print(as.data.frame(
    me %>% select(T_pct, spec, estimator, L, dg_dT) %>%
        mutate(dg_dT = round(100 * dg_dT, 2)) %>%
        pivot_wider(names_from = L, values_from = dg_dT, names_prefix = "L")), row.names = FALSE)

cat("\n--- projection ratio vs L=0 (SSP585, pop-weighted) ---\n")
print(as.data.frame(
    gl %>% select(spec, estimator, L, ratio_bhm_vs_L0) %>%
        pivot_wider(names_from = L, values_from = ratio_bhm_vs_L0, names_prefix = "L") %>%
        mutate(across(where(is.numeric), ~round(.x, 3)))), row.names = FALSE)
