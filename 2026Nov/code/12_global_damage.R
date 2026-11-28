## ========================================================================== ##
## Global GDP damage pathway 2021-2100 under L = 0 and L = 5, for AFE and IFE,
## for BOTH regressor sets (between-model comparison):
##   Interactive (M = 8): T, T2, P, P2 and the four T x P interactions
##   Direct      (M = 4): T, T2, P, P2 only
##
## Main sample: the 112 countries observed in at least 75% of the 58 years from
## 1962 to 2019, every observation with L lags of climate available; the models
## of Table S1, fitted by 07_main_fits.R.
##
## Climate: PROJ_CLIMATE = "obs_ar6", the observed 2010-2019 baseline and the
## CMIP6 trends rescaled to IPCC AR6 warming (01_climate_ar6_scale.R).
##
## delta_t = sum_i pop_it GDPpc^CC_it / sum_i pop_it GDPpc^noCC_it - 1,
## each country's GDP path compounded first (global_delta() of
## _projection_common.R).
##
## eta_{i,t} = sum_{j=0}^{L} beta_{.,j}' (x_{i,t-j} - x_{i,0}), lags before the
## base period clamped at x_0.
##
## Fig 2 of the paper is the fan chart (L = 5, all SSPs); Section 3.3 quotes
## its 2100 values (output/global_damage_2100.csv).
##
## In : output/main_coefficients_long.csv , output/main_fits.rds  (07)
##      output/climate_ar6_scale.csv  (01)
## Out: figures/fig_global_damage_fan_all_SSPs.png  (L = 5, all SSPs)
##      output/global_damage_path.csv   (both specs, long)
##      output/global_damage_fan_quantiles.csv  (bootstrap bands, Interactive,
##                                               L = 5, all SSPs)
##      output/global_damage_2100.csv  (2100 point estimate and 95% interval)
##      output/global_damage_summary.txt  (M8 - M4, by estimator and L)
##
## Usage: Rscript code/12_global_damage.R
## ========================================================================== ##

suppressMessages(library(tidyverse))

source("../src/_setup.R")
source(file.path(root_dir, "code", "_projection_common.R"))
source(file.path(src_dir, "_fig_theme.R"))

PROJ_CLIMATE <- "obs_ar6"
CLIM_LAB     <- "Climate: observed 2010-2019 baseline + CMIP6 trends rescaled to IPCC AR6 warming."

SSP   <- "SSP585"
YEARS <- PROJ_YEARS
LAGS  <- c(0, 5)
NDRAW <- 1000
SEED  <- 20260814

## INK / INK_SOFT / INK_MUTED and my_theme come from _fig_theme.R
COL     <- c(AFE = "#2a78d6", IFE = "#eb6834")
SURFACE <- "white"

inp  <- load_projection_inputs(SSP, root_dir)
lagc <- read_csv(file.path(out_dir, "main_coefficients_long.csv"), show_col_types = FALSE)
fits <- readRDS(file.path(out_dir, "main_fits.rds"))

N_CTRY <- unique(vapply(fits, `[[`, integer(1), "countries"))
stopifnot(length(N_CTRY) == 1)
SMP_LAB <- sprintf(paste("Main sample: the %d countries observed in at least 75%% of the",
                         "58 years 1962-2019, all years with L lags available."), N_CTRY)
LAG_LAB <- paste0("L = ", paste(LAGS, collapse = ", "))

paths <- map_dfr(c("Interactive", "Direct"), function(sp) {
    regs <- regs_for(sp)
    expand_grid(est = c("AFE", "IFE"), L = LAGS) %>%
        pmap_dfr(function(est, L) {
            B   <- beta_matrix(lagc, sp, est, L)
            eta <- eta_matrix(inp$cl, B, regs)
            tibble(year = YEARS, spec = sp, estimator = est, L = L,
                   delta = global_delta(eta, inp$G, inp$POP, inp$gp0))
        })
}) %>%
    mutate(panel = factor(paste0("L = ", L), levels = paste0("L = ", LAGS)))

write_csv(paths, file.path(out_dir, "global_damage_path.csv"))

## ========================================================================== ##
## 1. Summary of btw-model IE-effects ------------------------------------------
## ========================================================================== ##

f_name <- file.path(out_dir, "global_damage_path.csv")
paths  <- read_csv(f_name, show_col_types = FALSE)

## Interactive (M = 8) minus Direct (M = 4), by estimator and L. This is the
## BETWEEN-model interactive contribution: the difference between the two
## SEPARATELY ESTIMATED models, not a within-model gap (which would zero the
## interaction coefficients inside the M = 8 fit).
## A POSITIVE value means the interactive model projects milder damages.
ie_between <- paths %>%
    select(estimator, L, year, spec, delta) %>%
    pivot_wider(names_from = spec, values_from = delta) %>%
    mutate(IE_between = Interactive - Direct) %>%
    arrange(estimator, L, year)

## the three tables, built once so the same objects go to disk and to console
tab_2100 <- ie_between %>% filter(year == 2100) %>%
    transmute(estimator, L,
              `M8 (%)`  = round(100 * Interactive, 2),
              `M4 (%)`  = round(100 * Direct, 2),
              `IE (pp)` = round(100 * IE_between, 2))

tab_horizon <- ie_between %>% filter(year %in% c(2050, 2075, 2100)) %>%
    mutate(IE = round(100 * IE_between, 2)) %>%
    select(estimator, L, year, IE) %>%
    pivot_wider(names_from = year, values_from = IE, names_prefix = "y")

## where the two specifications diverge most, and when
tab_peak <- ie_between %>% group_by(estimator, L) %>%
    summarise(`max |IE| (pp)` = round(100 * max(abs(IE_between)), 2),
              `in year`       = year[which.max(abs(IE_between))],
              .groups = "drop")

sink(file.path(out_dir, "global_damage_summary.txt"))
cat("BETWEEN-MODEL INTERACTIVE CONTRIBUTION: POINT ESTIMATES\n")
cat("======================================================\n\n")
cat("IE = delta^M8 - delta^M4, the difference between the two SEPARATELY\n")
cat("ESTIMATED models: M = 8 adds the four T x P interactions to the M = 4\n")
cat("direct terms.\n")
cat("A POSITIVE value means the interactive model projects milder damages.\n\n")
cat("Scenario:", SSP, "| BHM aggregation |", LAG_LAB, "\n")
cat(SMP_LAB, "\n")
cat(CLIM_LAB, "\n")
cat("Levels are % of counterfactual GDP; differences are percentage points.\n")
cat("Point estimates only.\n\n")

cat("--- 2100 levels and the between-model difference ---\n\n")
print(as.data.frame(tab_2100), row.names = FALSE)

cat("\n\n--- between-model difference over the horizon (pp) ---\n\n")
print(as.data.frame(tab_horizon), row.names = FALSE)

cat("\n\n--- largest divergence along the path ---\n\n")
cat("The gap compounds, so it is widest at or near the end of the horizon;\n")
cat("2100 is therefore a fair summary rather than an arbitrary slice.\n\n")
print(as.data.frame(tab_peak), row.names = FALSE)
sink()

cat("\nWrote output/global_damage_summary.txt\n")
cat("\n=== 2100 levels and the between-model difference ===\n")
print(as.data.frame(tab_2100), row.names = FALSE)
cat("\n=== between-model difference over the horizon (pp) ===\n")
print(as.data.frame(tab_horizon), row.names = FALSE)
cat("\n=== largest divergence along the path ===\n")
print(as.data.frame(tab_peak), row.names = FALSE)

## ========================================================================== ##
## 2. Fan chart: point estimate + bootstrap density bands ----------------------
## ========================================================================== ##
## Coefficient draws b ~ N(b_hat, V_hat) of the main-sample fits: Bai's
## covariance for IFE, the country-clustered one for AFE. Interactive
## specification, every SSP for L = L_FAN (fig_global_damage_fan_all_SSPs.png).
## The seed is reset per model, so all scenarios use the same draws.
L_FAN     <- 5
SSPS      <- c("SSP126", "SSP245", "SSP370", "SSP585")
SSP_LABEL <- c(SSP126 = "SSP1-2.6", SSP245 = "SSP2-4.5", SSP370 = "SSP3-7.0", SSP585 = "SSP5-8.5")

draw_b <- function(bhat, V, n) {
    V <- (V + t(V)) / 2
    ev <- eigen(V, symmetric = TRUE)
    ev$values[ev$values < 0] <- 0                 # PSD repair
    A <- ev$vectors %*% diag(sqrt(ev$values), length(ev$values))
    D <- matrix(bhat, n, length(bhat), byrow = TRUE) +
        matrix(rnorm(n * length(bhat)), n) %*% t(A)
    colnames(D) <- names(bhat); D
}

## (L + 1) x M beta matrix from the plain-lag coefficient vector
B_of <- function(b, regs, L) {
    B <- matrix(0, L + 1, length(regs), dimnames = list(NULL, regs))
    B[1, ] <- b[regs]
    if (L > 0) for (j in 1:L) B[j + 1, ] <- b[paste0("l", j, "_", regs)]
    B
}

delta_path <- function(b, regs, L, ip)
    global_delta(eta_matrix(ip$cl, B_of(b, regs, L), regs), ip$G, ip$POP, ip$gp0)

inp_all <- lapply(setNames(SSPS, SSPS), load_projection_inputs, root_dir = root_dir)

qs <- c(.025, .05, .10, .25, .50, .75, .90, .95, .975)
fan_jobs <- tibble(ssp = SSPS, L = L_FAN) %>%
    expand_grid(estimator = c("AFE", "IFE"))
fq <- fan_jobs %>%
    pmap_dfr(function(ssp, L, estimator) {
        ip <- inp_all[[ssp]]
        f  <- fits[[sprintf("Interactive | L=%d | %s", L, estimator)]]
        pt <- unname(delta_path(f$b, f$regs, L, ip))
        ## the point path must be the one of section 2
        if (ssp == SSP)
            stopifnot(isTRUE(all.equal(pt, paths$delta[paths$spec == "Interactive" &
                paths$estimator == estimator & paths$L == L])))
        set.seed(SEED)
        D  <- draw_b(f$b, f$vcov, NDRAW)
        PM <- t(apply(D, 1, delta_path, regs = f$regs, L = L, ip = ip))   # draws x years
        Q  <- apply(PM, 2, quantile, probs = qs)
        tibble(ssp = ssp, spec = "Interactive", estimator = estimator, L = L,
               year = PROJ_YEARS, point = pt,
               q025 = Q["2.5%", ], q05 = Q["5%", ], q10 = Q["10%", ],
               q25  = Q["25%", ],  q50 = Q["50%", ], q75 = Q["75%", ],
               q90  = Q["90%", ],  q95 = Q["95%", ], q975 = Q["97.5%", ])
    })
write_csv(fq, file.path(out_dir, "global_damage_fan_quantiles.csv"))

fq_2100 <- fq %>%
    filter(year == 2100 & L == 5) %>%
    select(1:5, point, q025, q975) %>%
    arrange(ssp, estimator)
write_csv(fq_2100, file.path(out_dir, "global_damage_2100.csv"))

## nested bands, darkest in the middle: 50%, 80%, 95%
bands <- tribble(
    ~lo,    ~hi,    ~alpha, ~lab,
    "q25",  "q75",  0.34,   "50%",
    "q10",  "q90",  0.20,   "80%",
    "q025", "q975", 0.11,   "95%")

## fan chart of d, estimators in rows and d$panel in columns; end_label prints
## the last year's point estimate and 95% interval in each panel
make_fan <- function(d, head, end_label = FALSE) {
    pf <- ggplot(d, aes(year))
    for (i in seq_len(nrow(bands))) {
        pf <- pf + geom_ribbon(
            aes(ymin = .data[[bands$lo[i]]], ymax = .data[[bands$hi[i]]],
                fill = estimator),
            alpha = bands$alpha[i], colour = NA)
    }
    pf +
        geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
        geom_line(aes(y = q50, colour = estimator), linetype = "22", linewidth = 0.45) +
        geom_line(aes(y = point, colour = estimator), linewidth = 0.85) +
        { if (end_label) geom_label(
            data = d %>% filter(year == max(year)),
            aes(label = sprintf("%d: %+.2f%%\n95%% CI: [%+.2f%%, %+.2f%%]",
                                year, 100 * point, 100 * q025, 100 * q975)),
            x = min(d$year) + 1, y = Inf, hjust = 0, vjust = 1.1, size = 3,
            lineheight = 0.95, colour = INK, fill = "white", border.colour = NA,
            label.padding = unit(3, "pt")) } +
        facet_grid(estimator ~ panel) +
        scale_colour_manual(values = COL, guide = "none") +
        scale_fill_manual(values = COL, guide = "none") +
        scale_x_continuous(breaks = c(2025, 2050, 2075, 2100)) +
        scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
        coord_cartesian(ylim = c(-1, 1)) +
        labs(x = NULL, y = expression(delta[t]~"= GDP(CC) / GDP(no CC) - 1")) +
        my_theme +
        theme(plot.background = element_rect(fill = SURFACE, colour = NA),
              panel.background = element_rect(fill = SURFACE, colour = NA),
              strip.text = element_text(margin = margin(b = 4, t = 2)),
              plot.title = element_text(size = rel(1.5)),
              plot.subtitle = element_text(size = rel(1.2), margin = margin(b = 4)),
              plot.caption = element_text(size = 8))
}

## L = 5, every SSP
ggsave(file.path(fig_dir, "fig_global_damage_fan_all_SSPs.png"),
       make_fan(fq %>% filter(L == L_FAN) %>%
                    mutate(panel = factor(SSP_LABEL[ssp], levels = SSP_LABEL[SSPS])),
                paste0("L = ", L_FAN), end_label = TRUE),
       width = 11, height = 5.4, dpi = 300, bg = SURFACE)
cat("Wrote figures/fig_global_damage_fan_all_SSPs.png and",
    "output/global_damage_fan_quantiles.csv\n")
print(as.data.frame(fq %>% filter(year == 2100) %>%
                        transmute(ssp, estimator, L, point = round(100 * point, 2),
                                  q025 = round(100 * q025, 2), q50 = round(100 * q50, 2),
                                  q975 = round(100 * q975, 2))),
      row.names = FALSE)
