## ========================================================================== ##
## Cumulative effect against the number of lags, distributed lag models --------
##
## GDP-weighted cumulative marginal effect of temperature on growth,
##     ME_w(n) = sum_i w_i sum_{k=0}^{n} d g / d T_{t-k} |_(Tbar_i, Pbar_i),
## for distributed lag models with n = 0..10 lags of every climate term, from
## 3-12_lag_stabilization_main.R: the main sample (the 112 countries observed
## in at least 75% of the 58 years from 1962 to 2019), every model on the same
## observations (10 lags available), so the curves reflect the lag length
## only. Colours: AFE / IFE as in the other revision figures. (The earlier
## stationary-sample version is 3-7_lag_stabilization.R common.)
##
## Two figures:
##   fig_dl_cumulative_effect.png         AFE and IFE, Direct and Interactive
##                                        (robustness)
##   fig_dl_cumulative_effect_main.png    IFE, Interactive only (main text)
##
## In : output/lag_stabilization_main.csv
## Out: figures/fig_dl_cumulative_effect.png ,
##      figures/fig_dl_cumulative_effect_main.png
## ========================================================================== ##

suppressMessages(library(tidyverse))

## ========================================================================== ##
## 1. Data ---------------------------------------------------------------------
## ========================================================================== ##
root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source("/Users/menghan/Documents/_shared-resources/scripts/_fig_theme.R")
out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")

COL    <- c(AFE = "#2a78d6", IFE = "#eb6834")
L_SEL  <- 5                                 # Burke et al. (2026) baseline
Z90    <- qnorm(0.95)
Z95    <- qnorm(0.975)

dl <- read_csv(file.path(out_dir, "lag_stabilization_main.csv"), show_col_types = FALSE) %>%
    filter(method == "DL") %>%
    mutate(spec = factor(spec, levels = c("Direct", "Interactive")),
           lo = me_w - Z90 * se, hi = me_w + Z90 * se)
stopifnot(n_distinct(dl$countries) == 1)
n_cty      <- dl$countries[1]
sample_txt <- sprintf("main sample (%d countries), common sample with 10 lags available", n_cty)

## ========================================================================== ##
## 2. Robustness figure: AFE and IFE, Direct and Interactive -------------------
## ========================================================================== ##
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
         subtitle = paste0("Distributed lag models, ", sample_txt, ".\n",
                           "GDP-weighted at each country's 2010-2019 climate. Band = 90% CI."),
         x = "Number of lags (n)",
         y = "Cumulative change in growth per °C",
         caption = paste0("Dashed line: n = 5, the baseline of Burke et al. (2026). ",
                          "GDP weights = mean GDP 2015-2019. IFE: 4 factors, tolerance 1e-5.")) +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(fig_dir, "fig_dl_cumulative_effect.png"), p,
       width = 9, height = 4.6, dpi = 300, bg = "white")
cat("Wrote figures/fig_dl_cumulative_effect.png\n")

## ========================================================================== ##
## 3. Main-text figure: IFE, Interactive specification -------------------------
## ========================================================================== ##
mt <- dl %>%
    filter(estimator == "IFE", spec == "Interactive") %>%
    mutate(across(c(me_w, se), ~ 100 * .x),            # percentage points
           lo95 = me_w - Z95 * se, hi95 = me_w + Z95 * se,
           lo90 = me_w - Z90 * se, hi90 = me_w + Z90 * se)
sel <- mt %>% filter(n == L_SEL)

## label above the bands, right of the selected lag
y_rng <- range(c(mt$lo95, mt$hi95, 0))
y_lab <- y_rng[2] + 0.20 * diff(y_rng)

p_main <- ggplot(mt, aes(n, me_w)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_vline(xintercept = L_SEL, colour = INK_MUTED, linewidth = 0.3, linetype = "22") +
    geom_ribbon(aes(ymin = lo95, ymax = hi95), fill = COL[["IFE"]], alpha = 0.12) +
    geom_ribbon(aes(ymin = lo90, ymax = hi90), fill = COL[["IFE"]], alpha = 0.20) +
    geom_line(colour = COL[["IFE"]], linewidth = 0.9) +
    geom_point(colour = COL[["IFE"]], size = 2.2) +
    geom_point(data = sel, colour = "white", fill = COL[["IFE"]], shape = 21,
               size = 4, stroke = 1.2) +
    annotate("text", x = L_SEL + 0.15, y = y_lab, hjust = 0, vjust = 1,
             size = 3.4, colour = INK_SOFT,
             label = sprintf("Selected: n = %d\n%+.2f pp, 95%% CI [%+.2f, %+.2f]",
                             L_SEL, sel$me_w, sel$lo95, sel$hi95)) +
    expand_limits(y = y_lab) +
    scale_x_continuous(breaks = 0:10) +
    labs(title = "Cumulative effect of temperature on GDP per capita growth by number of lags",
         subtitle = paste0("IFE, interactive specification, ", sample_txt, ".\n",
                           "GDP-weighted; shaded bands are 90% (dark) and 95% (light) intervals."),
         x = "Number of lags (n)",
         y = "Cumulative change in growth (pp per °C)") +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(fig_dir, "fig_dl_cumulative_effect_main.png"), p_main,
       width = 8.2, height = 4.6, dpi = 300, bg = "white")
cat("Wrote figures/fig_dl_cumulative_effect_main.png\n")
