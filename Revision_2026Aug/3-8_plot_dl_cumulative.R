## ========================================================================== ##
## Cumulative effect against the number of lags, distributed lag models --------
##
## GDP-weighted cumulative marginal effect of temperature on growth,
##     ME_w(n) = sum_i w_i sum_{k=0}^{n} d g / d T_{t-k} |_(Tbar_i, Pbar_i),
## for distributed lag models with n = 0..10 lags of every climate term, from
## 3-7_lag_stabilization.R, all estimated on the common sample with 10 lags
## available, so the curves reflect the lag length only, not a sample that
## shrinks as lags are added. Colours: AFE / IFE as in the other revision figures.
##
## Two figures:
##   fig_dl_cumulative_effect.png         AFE and IFE, Direct and Interactive
##                                        (robustness)
##   fig_dl_cumulative_effect_main.png    IFE, Interactive only (main text)
##
## In : output/lag_stabilization_common.csv
## Out: figures/fig_dl_cumulative_effect.png , figures/fig_dl_cumulative_effect_main.png
## ========================================================================== ##

suppressMessages(library(tidyverse))

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source("/Users/menghan/Library/CloudStorage/OneDrive-Norduniversitet/_shared-resources/scripts/_fig_theme.R")
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")

COL   <- c(AFE = "#2a78d6", IFE = "#eb6834")
L_SEL <- 5                                  # Burke et al. (2026) baseline
Z90   <- qnorm(0.95)

dl <- read_csv(file.path(out_dir, "lag_stabilization_common.csv"), show_col_types = FALSE) %>%
    filter(method == "DL") %>%
    mutate(spec = factor(spec, levels = c("Direct", "Interactive")),
           lo = me_w - Z90 * se, hi = me_w + Z90 * se)

p <- ggplot(dl, aes(n, me_w, colour = estimator, fill = estimator)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_vline(xintercept = L_SEL, colour = INK_MUTED, linewidth = 0.3, linetype = "22") +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.14, colour = NA) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.9) +
    facet_wrap(~ spec, nrow = 1) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_fill_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = 0:10) +
    labs(title = "Cumulative effect of temperature on growth by number of lags",
         subtitle = "Distributed lag models on a common sample (10 lags available), GDP-weighted at each country's\n2010-2019 climate. Band = 90% CI.",
         x = "Number of lags (n)",
         y = "Cumulative change in growth per °C",
         caption = paste0("Dashed line: n = 5, the baseline of Burke et al. (2026). Stationary sample; ",
                          "GDP weights = mean GDP 2015-2019. IFE: 4 factors, tolerance 1e-5.")) +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(fig_dir, "fig_dl_cumulative_effect.png"), p,
       width = 9, height = 4.6, dpi = 300, bg = "white")
cat("Wrote figures/fig_dl_cumulative_effect.png\n")

## ========================================================================== ##
## Main-text figure: IFE, Interactive specification ----------------------------
## ========================================================================== ##
Z95 <- qnorm(0.975)
mt <- dl %>%
    filter(estimator == "IFE", spec == "Interactive") %>%
    mutate(across(c(me_w, se), ~ 100 * .x),            # percentage points
           lo95 = me_w - Z95 * se, hi95 = me_w + Z95 * se,
           lo90 = me_w - Z90 * se, hi90 = me_w + Z90 * se)
sel <- mt %>% filter(n == L_SEL)

p_main <- ggplot(mt, aes(n, me_w)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_vline(xintercept = L_SEL, colour = INK_MUTED, linewidth = 0.3, linetype = "22") +
    geom_ribbon(aes(ymin = lo95, ymax = hi95), fill = COL[["IFE"]], alpha = 0.12) +
    geom_ribbon(aes(ymin = lo90, ymax = hi90), fill = COL[["IFE"]], alpha = 0.20) +
    geom_line(colour = COL[["IFE"]], linewidth = 0.9) +
    geom_point(colour = COL[["IFE"]], size = 2.2) +
    geom_point(data = sel, colour = "white", fill = COL[["IFE"]], shape = 21,
               size = 4, stroke = 1.2) +
    annotate("text", x = L_SEL + 0.15, y = 0.32, hjust = 0, vjust = 1,
             size = 3.4, colour = INK_SOFT,
             label = sprintf("Selected: n = %d\n%+.2f pp, 95%% CI [%+.2f, %+.2f]",
                             L_SEL, sel$me_w, sel$lo95, sel$hi95)) +
    expand_limits(y = 0.32) +
    scale_x_continuous(breaks = 0:10) +
    labs(title = "Cumulative effect of temperature on GDP per capita growth by number of lags",
         subtitle = "IFE, interactive specification. GDP-weighted; shaded bands are 90% (dark) and 95% (light) intervals.",
         x = "Number of lags (n)",
         y = "Cumulative change in growth (pp per °C)") +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(fig_dir, "fig_dl_cumulative_effect_main.png"), p_main,
       width = 8.2, height = 4.6, dpi = 300, bg = "white")
cat("Wrote figures/fig_dl_cumulative_effect_main.png\n")
