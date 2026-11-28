## ========================================================================== ##
## Fig 1: cumulative marginal effect of temperature against lag length ---------
##
## Cumulative marginal effect dy/dT against lag length L = 0..10 (y = growth of
## GDP per capita), Interactive specification, AFE and IFE, in four panels:
## (a) the GDP-weighted average effect, and the effect at the (b) 10th, (c)
## 50th and (d) 90th percentile temperature, at median precipitation.
## The dashed line marks L = 5, the lag length of the main specification.
##
## If the curves flatten, the distributed lag has been fully captured. If they
## are still moving at the selected L, the dynamics are not pinned down by the
## data.
##
## In : output/lag_stabilization_main_me.csv , lag_stabilization_main.csv
## Out: figures/fig_lag_marginal_effect_gdpw-cold-med-hot_interactive.png
##      output/fig_lag_marginal_effect_gdpw-cold-med-hot_interactive_data.csv
##
## Usage: Rscript code/04_fig_lag_marginal_effect.R
## ========================================================================== ##

suppressMessages(library(tidyverse))

source("../src/_setup.R")
source(file.path(src_dir, "_fig_theme.R"))

## palette: categorical slots 1 & 2, validated for CVD + contrast
COL     <- c(AFE = "#2a78d6", IFE = "#eb6834")
SURFACE <- "white"

## ========================================================================== ##
## 1. Cumulative marginal effect at the temperature points ---------------------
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

## ========================================================================== ##
## 2. Fig 1, four panels: GDP-weighted and cold / median / hot -----------------
## ========================================================================== ##
## Interactive specification: the GDP-weighted effect beside the three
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
## 3. Table view and console summary -------------------------------------------
## ========================================================================== ##
## table view (accessibility: never color-alone)
write_csv(d4 %>% select(panel, estimator, L, dg_dT_pp = dg_dT, se_pp = se, lo, hi) %>%
              arrange(panel, estimator, L),
          file.path(out_dir, "fig_lag_marginal_effect_gdpw-cold-med-hot_interactive_data.csv"))

cat("Wrote:\n  figures/fig_lag_marginal_effect_gdpw-cold-med-hot_interactive.png\n",
    " + matching *_data.csv table view\n")

## quick console summary of convergence
cat("\n--- cumulative dg/dT by temperature point, pp per degree C ---\n")
print(as.data.frame(
    me %>% select(T_pct, spec, estimator, L, dg_dT) %>%
        mutate(dg_dT = round(100 * dg_dT, 2)) %>%
        pivot_wider(names_from = L, values_from = dg_dT, names_prefix = "L")), row.names = FALSE)
