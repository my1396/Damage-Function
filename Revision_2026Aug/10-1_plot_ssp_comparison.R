## ========================================================================== ##
## Figures for the scenario comparison (10_ssp_comparison.R) -------------------
##
## 1. fig_ssp_damage_path.png        global GDP impact 2021-2100, point + 90%
##                                   band, AFE vs IFE, by scenario, L = 0 and 1
## 2. fig_ssp_damage_2100.png        2100 impact against warming, L = 0, 1, 2
## 3. fig_ssp_IE_2100.png            interactive contribution at 2100 against
##                                   warming, with P(IE > 0), L = 0 and 1
## 4. fig_ssp_country_categories.png country sign categories (Dir, IE, All) at
##                                   L = 0, share of countries by scenario
##
## Colours: AFE / IFE as in 9-2 and 8_; country categories from CAT_LEVELS in
## _fig_theme.R, so a category has the same colour as in the 9-1 maps.
## Run 10_ssp_comparison.R first.
## ========================================================================== ##

suppressMessages(library(tidyverse))

root_dir <- "/Users/menghan/Documents/GDP/Shared folder"
setwd(root_dir)
source("/Users/menghan/Library/CloudStorage/OneDrive-Norduniversitet/_shared-resources/scripts/_fig_theme.R")
## category colours shared with the 9-1 / 8-2 maps
cat_env <- new.env()
sys.source(file.path(root_dir, "Revision_2026Aug", "_fig_theme.R"), envir = cat_env)
CAT_LEVELS <- cat_env$CAT_LEVELS
FLIP_COL   <- cat_env$FLIP_COL

out_dir <- file.path(root_dir, "Revision_2026Aug", "output")
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")

SSPS      <- c("SSP126", "SSP245", "SSP370", "SSP585")
SSP_LABEL <- c(SSP126 = "SSP1-2.6", SSP245 = "SSP2-4.5",
               SSP370 = "SSP3-7.0", SSP585 = "SSP5-8.5")
COL       <- c(AFE = "#2a78d6", IFE = "#eb6834")
DPI       <- 300
sfx <- function(ssp) if (ssp == "SSP585") "" else paste0("_", tolower(ssp))

climate <- read_csv(file.path(out_dir, "ssp_comparison_climate.csv"), show_col_types = FALSE)
global  <- read_csv(file.path(out_dir, "ssp_comparison_global.csv"),  show_col_types = FALSE)
ie      <- read_csv(file.path(out_dir, "ssp_comparison_ie.csv"),      show_col_types = FALSE)

## scenario label with its population-weighted warming, used on every axis/strip
warm <- climate %>%
    transmute(ssp, dT = dT_popw,
              ssp_lab = sprintf("%s\n+%.1f °C", SSP_LABEL[ssp], dT_popw)) %>%
    mutate(ssp_lab = factor(ssp_lab, levels = ssp_lab[match(SSPS, ssp)]))

lag_lab <- function(L) factor(sprintf("L = %d", L), levels = sprintf("L = %d", 0:2))

## ========================================================================== ##
## 1. Global impact path by scenario -------------------------------------------
## ========================================================================== ##
paths <- map_dfr(SSPS, ~ read_csv(
    file.path(out_dir, paste0("bootstrap_lagged_path_quantiles", sfx(.x), ".csv")),
    show_col_types = FALSE)) %>%
    filter(L %in% 0:1) %>%
    left_join(warm, by = "ssp") %>%
    mutate(lag = lag_lab(L))

YLIM1  <- c(-0.8, 0.8)
clip1  <- paths %>% filter(q05 < YLIM1[1] | q95 > YLIM1[2]) %>%
    distinct(ssp, estimator, L)

p1 <- ggplot(paths, aes(year, colour = estimator, fill = estimator)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_ribbon(aes(ymin = q05, ymax = q95), alpha = 0.16, colour = NA) +
    geom_line(aes(y = point), linewidth = 0.8) +
    facet_grid(lag ~ ssp_lab) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_fill_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = c(2025, 2050, 2075, 2100)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(ylim = YLIM1) +
    labs(title = "Global GDP impact of climate change by scenario",
         subtitle = "Interactive specification. Line = point estimate, band = 90% bootstrap interval.",
         x = NULL, y = "GDP relative to no climate change",
         caption = paste0(
             "Warming = population-weighted change in country temperature, 2021-2100. ",
             "L = 1 is the (1, 1, 1) model.",
             if (nrow(clip1)) sprintf(
                 "\nVertical range clipped at %+.0f%% / %+.0f%%; affected bands: %s.",
                 100 * YLIM1[1], 100 * YLIM1[2],
                 paste(sprintf("%s %s L=%d", SSP_LABEL[clip1$ssp], clip1$estimator,
                               clip1$L), collapse = ", ")) else "")) +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(fig_dir, "fig_ssp_damage_path.png"), p1,
       width = 10, height = 6, dpi = DPI, bg = "white")

## ========================================================================== ##
## 2. 2100 impact against warming ----------------------------------------------
## ========================================================================== ##
YLIM2 <- c(-0.8, 1.0)
g2 <- global %>%
    left_join(warm, by = "ssp") %>%
    mutate(lag = lag_lab(L),
           hi_clip = q95 > YLIM2[2])

p2 <- ggplot(g2, aes(dT, point, colour = estimator)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_line(linewidth = 0.4, alpha = 0.6,
              position = position_dodge(width = 0.35)) +
    geom_linerange(aes(ymin = q05, ymax = pmin(q95, YLIM2[2])), linewidth = 0.7,
                   position = position_dodge(width = 0.35)) +
    geom_point(size = 2.6, position = position_dodge(width = 0.35)) +
    geom_text(data = g2 %>% filter(hi_clip),
              aes(y = YLIM2[2], label = sprintf("↑ %+.0f%%", 100 * q95), group = estimator),
              position = position_dodge(width = 0.35), vjust = -0.4, size = 2.8,
              colour = INK_SOFT, show.legend = FALSE) +
    facet_wrap(~ lag, nrow = 1) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = warm$dT, labels = SSP_LABEL[warm$ssp],
                       expand = expansion(add = 0.5)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(ylim = c(YLIM2[1], YLIM2[2] + 0.1), clip = "off") +
    labs(title = "Global GDP impact in 2100 by scenario and lag length",
         subtitle = "Point estimate with 90% bootstrap interval; scenarios placed at their warming (0.9, 2.3, 3.8, 5.6 °C).",
         x = NULL, y = "GDP in 2100 relative to no climate change",
         caption = "Arrows give the upper end of intervals beyond the plotted range.") +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          axis.text.x = element_text(size = rel(0.8)))
ggsave(file.path(fig_dir, "fig_ssp_damage_2100.png"), p2,
       width = 10, height = 4.4, dpi = DPI, bg = "white")

## ========================================================================== ##
## 3. Interactive contribution at 2100 against warming -------------------------
## ========================================================================== ##
YLIM3 <- c(-0.8, 0.6)
OFF3  <- 0.14                     # AFE left of the scenario's warming, IFE right
g3 <- ie %>%
    filter(L %in% 0:1) %>%
    left_join(warm, by = "ssp") %>%
    mutate(lag = lag_lab(L), lo_clip = q05 < YLIM3[1],
           side = if_else(estimator == "AFE", -1, 1),
           x = dT + side * OFF3,
           x_lab = x + side * 0.06, hjust = if_else(side < 0, 1, 0))

p3 <- ggplot(g3, aes(x, point_IE, colour = estimator)) +
    geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
    geom_linerange(aes(ymin = pmax(q05, YLIM3[1]), ymax = q95), linewidth = 0.7) +
    geom_point(size = 2.6) +
    ## P(IE > 0) beside the top of each interval, on the outer side
    geom_text(aes(x = x_lab, y = q95, label = sprintf("%.2f", p_mitigate),
                  hjust = hjust),
              vjust = 0.2, size = 2.7, colour = INK_SOFT, show.legend = FALSE) +
    geom_text(data = g3 %>% filter(lo_clip),
              aes(x = x, y = YLIM3[1], label = sprintf("↓ %+.0f%%", 100 * q05)),
              vjust = 1.4, size = 2.7, colour = INK_SOFT, show.legend = FALSE) +
    facet_wrap(~ lag, nrow = 1, drop = TRUE) +
    scale_colour_manual(values = COL, name = NULL) +
    scale_x_continuous(breaks = warm$dT, labels = SSP_LABEL[warm$ssp],
                       expand = expansion(add = 0.6)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    coord_cartesian(ylim = c(YLIM3[1] - 0.08, YLIM3[2]), clip = "off") +
    labs(title = "Interactive contribution in 2100 by scenario",
         subtitle = expression("IE = " * delta^All - delta^Dir *
                               "; positive = interactions mitigate damages. Numbers beside intervals: P(IE > 0)."),
         x = NULL, y = "IE, share of 2100 GDP",
         caption = paste0("Point estimate with 90% bootstrap interval. L = 2 not shown: ",
                          "the decomposition is not identified there (see table).\n",
                          "Arrows give the lower end of intervals beyond the plotted range.")) +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          axis.text.x = element_text(size = rel(0.8)))
ggsave(file.path(fig_dir, "fig_ssp_IE_2100.png"), p3,
       width = 8.5, height = 4.6, dpi = DPI, bg = "white")

## ========================================================================== ##
## 4. Country sign categories by scenario --------------------------------------
## ========================================================================== ##
## same categories as make_map() in 9-1: a sign reversal (Dir and All of opposite
## sign) is pooled; the rest keep their (Dir, IE, All) triple
cats <- map_dfr(SSPS, ~ read_csv(
    file.path(out_dir, paste0("IE_country_decomposition", sfx(.x), ".csv")),
    show_col_types = FALSE) %>% mutate(ssp = .x)) %>%
    mutate(category = if_else(sign(delta_dir) != sign(delta_all), "flip",
                              paste(nointer_sign, diff_sign, inter_sign, sep = "_"))) %>%
    count(ssp, estimator, category) %>%
    group_by(ssp, estimator) %>% mutate(share = n / sum(n)) %>% ungroup()

stopifnot(all(setdiff(cats$category, "flip") %in% CAT_LEVELS$category))
leg <- bind_rows(
    CAT_LEVELS %>% transmute(category, colour,
                             label = sprintf("Group %d: (%s)", group, triple)),
    tibble(category = "flip", colour = FLIP_COL, label = "Sign reversal"))

g4 <- cats %>%
    left_join(leg, by = "category") %>%
    left_join(warm, by = "ssp") %>%
    mutate(label = factor(label, levels = leg$label),
           ssp_y = factor(SSP_LABEL[ssp], levels = rev(SSP_LABEL[SSPS])))

p4 <- ggplot(g4, aes(share, ssp_y, fill = label)) +
    geom_col(width = 0.7, colour = "white", linewidth = 0.6,
             position = position_stack(reverse = TRUE)) +
    geom_text(data = g4 %>% filter(share >= 0.08),
              aes(label = sprintf("%.0f%%", 100 * share)),
              position = position_stack(vjust = 0.5, reverse = TRUE),
              colour = "white", size = 3, fontface = "bold") +
    facet_wrap(~ estimator, nrow = 1) +
    scale_fill_manual(values = setNames(leg$colour, leg$label), name = NULL,
                      drop = TRUE) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1),
                       expand = expansion(mult = c(0, 0.01))) +
    labs(title = "Country-level IE categories by scenario (L = 0, 2100)",
         subtitle = expression("Share of countries by sign of (" * delta^Dir * ", IE, " *
                               delta^All * "); colours as in the country maps."),
         x = "Share of countries", y = NULL,
         caption = "Group 1 (–, +, –): damaged with and without interactions, interactions mitigate.") +
    my_theme +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.grid.major.y = element_blank(),
          panel.spacing = unit(28, "pt"),
          plot.margin = margin(5.5, 16, 5.5, 5.5))
ggsave(file.path(fig_dir, "fig_ssp_country_categories.png"), p4,
       width = 10, height = 3.8, dpi = DPI, bg = "white")

cat("Wrote figures/fig_ssp_{damage_path,damage_2100,IE_2100,country_categories}.png\n")
