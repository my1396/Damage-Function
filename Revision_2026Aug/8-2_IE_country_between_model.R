## ========================================================================== ##
## COUNTRY-LEVEL between-model interactive contribution ------------------------
##
## The map counterpart of 8-1_IE_between_model_uncertainty.R (which does the
## global path). For each country i, at 2100:
##     delta^M8_i    interactive fit, T, T^2, P, P^2 and the four T x P terms
##     delta^M4_i    direct fit, T, T^2, P, P^2 only, SEPARATELY ESTIMATED
##     IE_i = delta^M8_i - delta^M4_i
##
## A POSITIVE IE means the interactive model projects a BETTER GDP impact for
## that country than the direct model does.
##
## Main sample: the 112 countries observed in at least 75% of the 58 years from
## 1962 to 2019, every observation with L lags of climate available, L = 0 and
## L = 5, plain lags; the models of tab_cumulative_main (3-14_main_fits.R).
## Projected for every country with projection inputs, in the sample or not
## (in_sample flags the 112), under the four SSPs. Climate: observed 2010-2019
## baseline and CMIP6 trends rescaled to IPCC AR6 warming (PROJ_CLIMATE =
## "obs_ar6"), as in 8-1.
##
## Uncertainty: the draws of 8-1 (joint analytic covariance of the two models,
## 3-16_joint_covariance_main.R, same seed), so the two models stay paired; the
## same draws in every scenario. Each draw gives every country's IE_i; IE_i
## differs from zero when its 95% interval excludes zero. With ~150 countries
## about 5% are flagged by chance, so the Benjamini-Hochberg count (q < 0.05,
## p from the draws) is reported too.
##
## This is the between-model counterpart of 9-1_IE_country_decomposition.R,
## which measures the WITHIN-model contribution by zeroing the four interaction
## coefficients inside the M = 8 fit. There delta^Dir re-uses coefficients that
## were never estimated without the interactions present; here both pathways
## come from coherent fits, so neither is an artefact of an incoherent
## counterfactual. The two maps are meant to be read side by side (9-1 is
## identified at L = 0 only, so its counterpart is the L = 0, SSP585 map).
##
## In : output/main_fits.rds (3-14), output/joint_covariance_main.rds (3-16)
## Out: output/IE_country_between_model.csv           per-country deltas, IE,
##                                                    interval, signs
##      output/IE_country_between_model_crosstab.txt  2x2x2 sign-combination table
##      output/IE_country_between_model_significance.txt  countries with IE != 0
##      figures/fig_IE_country_between_model_map_<est>_L<L>_<SSP>.png
##                                                    one map per estimator, L, SSP
##      figures/fig_IE_country_between_model_scatter_<est>_L5_<SSP>.png
##                                                    IE_i against baseline climate
##      figures/fig_IE_country_between_model_scatter_<est>_L5_all_SSPs.png
##                                                    the same, one panel per SSP
##
## Follows 9-1_IE_country_decomposition.R throughout.
## ========================================================================== ##

## ========================================================================== ##
## 0. Setup: main sample (from 3-12) and inputs --------------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

suppressMessages({
    library(knitr)
    library(rnaturalearth)
    library(sf)
})
`%ni%` <- Negate(`%in%`)

source(file.path(root_dir, "Revision_2026Aug", "_fig_theme.R"))
fig_dir <- file.path(root_dir, "Revision_2026Aug", "figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

PROJ_CLIMATE <- "obs_ar6"
SEED  <- 20260814         # as 8-1, so the draws are those of its fan charts
NDRAW <- 1000
SSP   <- "SSP585"         # console summary
SSPS  <- c("SSP126", "SSP245", "SSP370", "SSP585")
SSP_LABEL <- c(SSP126 = "SSP1-2.6", SSP245 = "SSP2-4.5", SSP370 = "SSP3-7.0", SSP585 = "SSP5-8.5")
LAGS  <- c(0, 5)
SPECS <- c(M8 = "Interactive", M4 = "Direct")
RG    <- list(M8 = REGS_INTERACT, M4 = REGS_DIRECT)
MEAT  <- "V_clu"          # as 8-1: "V_clu" clustered or "V_bai" Bai's form
LEVEL <- 0.95             # two-sided interval for IE_i

fits <- readRDS(file.path(out_dir, "main_fits.rds"))
jv_file <- file.path(out_dir, "joint_covariance_main.rds")
if (!file.exists(jv_file))
    stop("run 3-16_joint_covariance_main.R first: ", jv_file, " not found")
JV <- readRDS(jv_file)

inp_all <- lapply(setNames(SSPS, SSPS), load_projection_inputs,
                  root_dir = root_dir, climate = PROJ_CLIMATE)
region <- read_csv(file.path(root_dir, "data/region_category.csv"),
                   show_col_types = FALSE) %>%
    select(ISO_C3, cntry.name, region)

## ========================================================================== ##
## 1. Country-level deltas and their uncertainty -------------------------------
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

## (L + 1) x M beta matrix from the plain-lag coefficient vector
B_of <- function(b, rr, L) {
    B <- matrix(0, L + 1, length(rr), dimnames = list(NULL, rr))
    B[1, ] <- b[rr]
    if (L > 0) for (j in 1:L) B[j + 1, ] <- b[paste0("l", j, "_", rr)]
    B
}

## every country's 2100 delta under model m, projection inputs ip of one SSP
cdelta <- function(b, m, L, ip)
    country_delta(eta_matrix(ip$cl, B_of(b, RG[[m]], L), RG[[m]]), ip$G)[, PROJ_HORIZ]

## all SSPs for one estimator and L, from one set of draws
between_country <- function(est, L) {
    j  <- JV[[sprintf("L=%d | %s", L, est)]]
    f8 <- fits[[sprintf("%s | L=%d | %s", SPECS[["M8"]], L, est)]]
    f4 <- fits[[sprintf("%s | L=%d | %s", SPECS[["M4"]], L, est)]]
    ## the joint covariance belongs to the main fits
    stopifnot(max(abs(j$c8 - f8$b[names(j$c8)])) < 1e-10,
              max(abs(j$c4 - f4$b[names(j$c4)])) < 1e-10)

    ## the stacked draws of 8-1
    mu <- c(setNames(j$c8, paste0("M8.", names(j$c8))),
            setNames(j$c4, paste0("M4.", names(j$c4))))
    stopifnot(identical(names(mu), colnames(j[[MEAT]])))
    set.seed(SEED)
    D  <- draw_mvn(mu, j[[MEAT]], NDRAW)
    i8 <- startsWith(colnames(D), "M8."); i4 <- startsWith(colnames(D), "M4.")
    a  <- (1 - LEVEL) / 2

    map_dfr(SSPS, function(scen) {
        ip <- inp_all[[scen]]
        IE <- simplify2array(mclapply(seq_len(NDRAW), function(r)     # countries x draws
            cdelta(setNames(D[r, i8], names(j$c8)), "M8", L, ip) -
                cdelta(setNames(D[r, i4], names(j$c4)), "M4", L, ip), mc.cores = 16))
        d_m8 <- cdelta(f8$b, "M8", L, ip)
        d_m4 <- cdelta(f4$b, "M4", L, ip)
        tibble(
            ssp       = scen,
            ISO_C3    = ip$cl$ISO_C3,
            estimator = est,
            L         = L,
            tmp_base  = ip$cl$tmp_start,                       # projection baseline
            pre_base  = ip$cl$pre_start,                       # climate, 2010-2019
            delta_m8  = d_m8,
            delta_m4  = d_m4,
            IE_effect = d_m8 - d_m4,
            IE_lo     = apply(IE, 1, quantile, a),
            IE_hi     = apply(IE, 1, quantile, 1 - a),
            p_pos     = rowMeans(IE > 0),                      # share of draws
            p_two     = 2 * pmin(rowMeans(IE > 0), rowMeans(IE < 0))
        )
    })
}

cdec <- expand_grid(est = c("AFE", "IFE"), L = LAGS) %>%
    pmap_dfr(between_country) %>%
    group_by(ssp, estimator, L) %>%
    mutate(q_BH = p.adjust(p_two, method = "BH")) %>%
    ungroup() %>%
    mutate(
        ## IE_i different from zero: the interval excludes zero
        sig       = case_when(IE_lo > 0 ~ "positive", IE_hi < 0 ~ "negative",
                              TRUE ~ "n.s."),
        in_sample = ISO_C3 %in% CNTRY,
        ## sign labels, mirroring 9-1_IE_country_decomposition.R
        diff_sign = if_else(IE_effect >= 0, "positive", "negative"),  # IE
        m8_sign   = if_else(delta_m8  >= 0, "positive", "negative"),  # M = 8
        m4_sign   = if_else(delta_m4  >= 0, "positive", "negative")   # M = 4
    ) %>%
    left_join(region, by = "ISO_C3")

## the estimation range: baseline climate within that of the estimation
## countries (MNG, at -0.6 C and 0.27 m/yr, is outside)
T_RNG <- range(cdec$tmp_base[cdec$in_sample])
P_RNG <- range(cdec$pre_base[cdec$in_sample])
cdec  <- cdec %>% mutate(in_range = between(tmp_base, T_RNG[1], T_RNG[2]) &
                             between(pre_base, P_RNG[1], P_RNG[2]))
cat(sprintf("estimation range: T %.2f..%.2f C, P %.3f..%.3f m/yr; outside: %s\n",
            T_RNG[1], T_RNG[2], P_RNG[1], P_RNG[2],
            paste(unique(cdec$ISO_C3[!cdec$in_range]), collapse = ", ")))

f_name <- file.path(out_dir, "IE_country_between_model.csv")
write_csv(cdec, f_name)


## ========================================================================== ##
## 2. Cross table of sign combinations (2 x 2 x 2), per estimator --------------
## ========================================================================== ##
format_cross_tab <- function(d, show_pct = FALSE) {
    all_comb <- expand.grid(
        diff_sign = c("negative", "positive"),
        m8_sign   = c("negative", "positive"),
        m4_sign   = c("negative", "positive")
    )
    counts <- d %>%
        group_by(diff_sign, m8_sign, m4_sign) %>%
        summarise(n_countries = n(), .groups = "drop") %>%
        right_join(all_comb, by = c("diff_sign", "m8_sign", "m4_sign")) %>%
        mutate(n_countries = replace_na(n_countries, 0))
    total_n <- nrow(d)

    one <- function(sign_val) {
        tb <- counts %>%
            filter(diff_sign == sign_val) %>%
            select(-diff_sign) %>%
            mutate(
                m8_sign = factor(m8_sign, levels = c("positive", "negative")),
                m4_sign = factor(m4_sign, levels = c("positive", "negative"))
            ) %>%
            pivot_wider(names_from = m4_sign, values_from = n_countries) %>%
            arrange(m8_sign) %>%
            mutate(m8_sign = paste("M8:", m8_sign)) %>%
            column_to_rownames("m8_sign") %>%
            select(positive, negative)
        if (show_pct) tb <- tb %>% mutate(across(everything(),
                                                 ~ sprintf("%.1f%%", . / total_n * 100)))
        colnames(tb) <- paste("M4:", colnames(tb))
        tb
    }

    capture.output({
        cat("IE > 0  (the M = 8 model gives a BETTER GDP impact than M = 4)\n")
        cat(strrep("=", 60), "\n")
        print(kable(one("positive"), format = "simple"))
        cat("\n\nIE < 0  (the M = 8 model gives a WORSE GDP impact than M = 4)\n")
        cat(strrep("=", 60), "\n")
        print(kable(one("negative"), format = "simple"))
    })
}

sink(file.path(out_dir, "IE_country_between_model_crosstab.txt"))
cat("BETWEEN-MODEL INTERACTIVE CONTRIBUTION, BY COUNTRY\n")
cat("==================================================\n\n")
cat("IE_i = delta^M8_i - delta^M4_i at 2100, the difference between the two\n")
cat("SEPARATELY ESTIMATED models. Contrast 9-1, which zeroes the interaction\n")
cat("coefficients inside the M = 8 fit to build its delta^Dir.\n")
cat(sprintf("Main sample (%d countries), point estimates.\n", length(CNTRY)))
for (scen in SSPS) for (L in LAGS) for (est in c("AFE", "IFE")) {
    d <- cdec %>% filter(ssp == scen, estimator == est, L == !!L)
    cat("\n##########################################################\n")
    cat(sprintf("## %s --- %d countries, %s, L = %d, impacts at 2100\n",
                est, nrow(d), scen, L))
    cat("##########################################################\n\n")
    cat(paste(format_cross_tab(d), collapse = "\n"), "\n")
    cat("\n-- as % of countries --\n")
    cat(paste(format_cross_tab(d, show_pct = TRUE), collapse = "\n"), "\n")
    cat("\n-- regional composition of the dominant cell --\n")
    dom <- d %>% count(diff_sign, m8_sign, m4_sign, sort = TRUE) %>% slice(1)
    cat(sprintf("   (IE %s, M8 %s, M4 %s), n = %d\n",
                dom$diff_sign, dom$m8_sign, dom$m4_sign, dom$n))
    print(as.data.frame(
        d %>% filter(diff_sign == dom$diff_sign, m8_sign == dom$m8_sign,
                     m4_sign == dom$m4_sign) %>%
            count(region, name = "n") %>% arrange(desc(n))), row.names = FALSE)
}
sink()

cat("=== cross table (AFE, L = 0, ", SSP, ") ===\n", sep = "")
cat(paste(format_cross_tab(cdec %>% filter(ssp == SSP, estimator == "AFE", L == 0)),
          collapse = "\n"), "\n")

## ========================================================================== ##
## 3. Countries whose IE differs from zero -------------------------------------
## ========================================================================== ##
sig_sum <- cdec %>%
    mutate(ssp = factor(ssp, levels = SSPS)) %>%
    group_by(ssp, estimator, L) %>%
    summarise(countries = n(),
              positive  = sum(sig == "positive"),
              negative  = sum(sig == "negative"),
              n.s.      = sum(sig == "n.s."),
              by_chance = round((1 - LEVEL) * n(), 2),
              BH_q05    = sum(q_BH < 0.05),
              in_sample = sum(sig != "n.s." & in_sample),
              .groups = "drop")

sig_list <- cdec %>%
    filter(sig != "n.s.") %>%
    arrange(ssp, L, estimator, desc(IE_effect)) %>%
    transmute(ssp, L, estimator, ISO_C3, country = cntry.name, region, in_sample,
              `IE (pp)`   = round(100 * IE_effect, 2),
              `95% lo`    = round(100 * IE_lo, 2),
              `95% hi`    = round(100 * IE_hi, 2),
              `P(IE > 0)` = round(p_pos, 3),
              q_BH        = round(q_BH, 3))

## significant, with the same sign, under both estimators
robust <- cdec %>%
    filter(sig != "n.s.") %>%
    group_by(ssp, L, ISO_C3, sig) %>%
    filter(n() == 2) %>%
    summarise(country = first(cntry.name), region = first(region),
              in_sample = first(in_sample),
              `AFE (pp)` = round(100 * IE_effect[estimator == "AFE"], 2),
              `IFE (pp)` = round(100 * IE_effect[estimator == "IFE"], 2),
              .groups = "drop") %>%
    mutate(ssp = factor(ssp, levels = SSPS)) %>%
    arrange(ssp, L, sig, ISO_C3)

options(width = 150)
sink(file.path(out_dir, "IE_country_between_model_significance.txt"))
cat("COUNTRIES WHOSE BETWEEN-MODEL IE DIFFERS FROM ZERO\n")
cat("==================================================\n\n")
cat(sprintf("IE_i = delta^M8_i - delta^M4_i at 2100. Main sample (%d countries),\n",
            length(CNTRY)))
cat("projected for every country with projection inputs (in_sample flags the\n")
cat("estimation countries). Climate: observed 2010-2019 baseline + CMIP6 trends\n")
cat("rescaled to IPCC AR6 warming.\n")
cat(sprintf("%s draws from the joint analytic covariance of the two models (%s), the\n",
            format(NDRAW, big.mark = ","), MEAT))
cat("draws of 8-1, the same in every scenario. IE_i differs from zero when its\n")
cat(sprintf("%.0f%% interval excludes zero: 'positive' = the interactive model projects a\n",
            100 * LEVEL))
cat("significantly BETTER impact.\n")
cat(sprintf("by_chance = %.0f%% of the countries, flagged on average if no IE_i differed\n",
            100 * (1 - LEVEL)))
cat("from zero. BH_q05 = countries with Benjamini-Hochberg q < 0.05, p = 2 min(\n")
cat(sprintf("share of draws > 0, share < 0), resolution 1/%d.\n\n", NDRAW))
print(as.data.frame(sig_sum), row.names = FALSE)
cat("\n\n--- significant under BOTH estimators, same sign ---\n\n")
print(as.data.frame(robust), row.names = FALSE)
cat("\n\n--- every significant country, by scenario, L and estimator (IE in pp) ---\n\n")
for (scen in SSPS) for (L in LAGS) for (est in c("AFE", "IFE")) {
    cat(sprintf("%s, %s, L = %d\n", scen, est, L))
    print(as.data.frame(sig_list %>% filter(ssp == scen, L == !!L, estimator == est) %>%
                            select(-ssp, -L, -estimator)), row.names = FALSE)
    cat("\n")
}
sink()
cat("\n")
print(as.data.frame(sig_sum), row.names = FALSE)

## ========================================================================== ##
## 4. Categorical map of sign combinations, one per estimator, L and SSP -------
## ========================================================================== ##
## Label order: (M4, IE, M8) -- i.e. (delta_m4, IE_effect, delta_m8), matching
## the (Dir, IE, All) order used by the within-model map in 9-1.
## Maps keep a transparent background; the white-background rule in
## coding_conventions.md exempts them.
## Category colours (CAT_LEVELS, FLIP_LEVELS) come from _fig_theme.R, shared
## with the within-model map in 9-1 so the two figures cannot drift apart.
## Countries whose IE_i differs from zero (sig, section 1) are hatched.
f_name <- file.path(out_dir, "IE_country_between_model.csv")
cdec <- read_csv(f_name, show_col_types = FALSE)

map_theme <- my_theme +
    theme(
        text             = element_text(size = 15),
        plot.title       = element_text(margin = margin(b = -5)),
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background  = element_rect(fill = "transparent", colour = NA)
    )

world.map0 <- ne_countries(scale = "medium", returnclass = "sf")

SIG_KEY   <- "IE significant (95%)"
HATCH_GAP <- 1                                     # degrees between stripes

## 45-degree stripes clipped to the given countries, in plain lon/lat (planar,
## so the stripes stay straight); NULL when there are none
hatch_lines <- function(shapes, gap = HATCH_GAP) {
    if (!nrow(shapes)) return(NULL)
    area <- shapes %>% st_geometry() %>% st_set_crs(NA) %>% st_make_valid() %>%
        st_union()
    stripes <- lapply(seq(-270, 270, by = gap), function(c0)
        st_linestring(rbind(c(c0 - 90, -90), c(c0 + 90, 90)))) %>%
        st_sfc()
    st_sf(geometry = st_intersection(stripes, area)) %>%
        filter(!st_is_empty(geometry)) %>%
        st_set_crs(st_crs(shapes))
}

## legend key for the hatching: a box with the same stripes
draw_key_hatch <- function(data, params, size) {
    k <- c(-2, -1, 0, 1, 2) / 3
    grid::grobTree(
        grid::rectGrob(gp = grid::gpar(col = "gray50", fill = "white", lwd = 0.5)),
        grid::segmentsGrob(x0 = pmax(0, -k), y0 = pmax(0, k),
                           x1 = pmin(1, 1 - k), y1 = pmin(1, 1 + k),
                           gp = grid::gpar(col = data$colour, lwd = 1)))
}

make_map <- function(est, L, scen) {
    ## A country is a SIGN REVERSAL when adding the interaction terms flips the
    ## direction of the impact, i.e. delta_m4 and delta_m8 have opposite signs:
    ## (-, +, +) turns a loss into a gain, (+, -, -) a gain into a loss. Every
    ## country keeps its (M4, IE, M8) triple.
    plot_data <- cdec %>%
        filter(estimator == est, L == !!L, ssp == scen) %>%
        mutate(category = paste(m4_sign, diff_sign, m8_sign, sep = "_")) %>%
        select(ISO_C3, category, sig)

    ## shares are out of ALL sample countries for this estimator, including any
    ## singleton group dropped below, so the percentages describe the sample
    ## rather than just the mapped groups
    ntot <- nrow(plot_data)
    counts <- plot_data %>%
        count(category, name = "freq") %>%
        mutate(pct = round(100 * freq / ntot))

    ## non-reversal groups: fixed colour and number from CAT_LEVELS, so the
    ## legend means the same thing in every map; singletons dropped
    unknown <- setdiff(
        counts$category,
        c(CAT_LEVELS$category, FLIP_LEVELS$category)
    )
    if (length(unknown)) {
        stop("category outside CAT_LEVELS: ", paste(unknown, collapse = ", "))
    }

    reg <- counts %>%
        filter(freq > 1) %>%
        inner_join(CAT_LEVELS, by = "category") %>%
        arrange(group) %>%
        mutate(category_label = sprintf(
            "Group %d: (%s), n = %d (%d%%)",
            group, triple, freq, pct
        )) %>%
        select(category, freq, colour, category_label)

    ## the two sign-reversal groups, colours from FLIP_LEVELS; kept even with a
    ## single country, which would otherwise show as missing
    flp <- counts %>%
        inner_join(FLIP_LEVELS, by = "category") %>%
        mutate(category_label = sprintf(
            "Reversal %s: (%s), n = %d (%d%%)",
            direction, triple, freq, pct
        )) %>%
        select(category, freq, colour, category_label)

    cat_map <- bind_rows(reg, flp)
    dropped <- setdiff(counts$category, cat_map$category)
    if (length(dropped)) {
        cat(sprintf(
            "[%s L=%d %s] dropped singleton group(s): %s\n", est, L, scen,
            paste(dropped, collapse = ", ")
        ))
    }

    plot_data <- plot_data %>%
        left_join(cat_map %>% select(category, category_label), by = "category")

    miss <- plot_data$ISO_C3[plot_data$ISO_C3 %ni% world.map0$iso_a3_eh]
    if (length(miss))
        cat(sprintf("[%s L=%d %s] countries in data but not on the map: %d\n",
                    est, L, scen, length(miss)))

    world.map <- world.map0 %>%
        left_join(plot_data, by = c("iso_a3_eh" = "ISO_C3")) %>%
        filter(continent != "Antarctica", name_en != "Greenland")
    hatch <- hatch_lines(world.map %>% filter(sig %in% c("positive", "negative")))

    ## colours come from CAT_LEVELS and FLIP_LEVELS, not from rank
    pal <- setNames(cat_map$colour, cat_map$category_label)

    p_map <- ggplot(data = world.map) +
        geom_sf(aes(fill = category_label), colour = "gray50", lwd = 0.2) +
        ## hatching over the countries whose IE_i differs from zero
        { if (!is.null(hatch)) list(
            geom_sf(data = hatch, aes(linetype = SIG_KEY), colour = INK,
                    linewidth = 0.25, inherit.aes = FALSE, key_glyph = draw_key_hatch),
            scale_linetype_manual(values = setNames("solid", SIG_KEY), name = NULL,
                                  guide = guide_legend(order = 2))) } +
        scale_fill_manual(
            values = pal, na.value = "gray60",
            breaks = cat_map$category_label,
            guide = guide_legend(order = 1),
            ## legend title as plotmath: Category (delta^M=4, IE, delta^M=8)
            name = expression("Category " *
                group("(", list(delta^{
                    "dir"
                }, IE, delta^{
                    "comp"
                }), ")"))
        ) +
        coord_sf(datum = NA) +
        labs(title = sprintf("%s, %s, L = %d", est, SSP_LABEL[[scen]], L)) +
        map_theme +
        theme(
            ## inside the map: bottom-left holds only small islands. The anchor
            ## is the box's BOTTOM-left corner, and this legend carries up to six
            ## categories and the hatching key against the within-model map's
            ## four, so it is set lower than 9-1's 0.15, with smaller keys, to
            ## keep the taller box off the land.
            legend.position = c(0, 0.02),
            legend.justification = c(0, 0),
            legend.box = "vertical",
            legend.box.just = "left",
            legend.spacing.y = unit(4, "pt"),
            legend.background = element_rect(
                fill = alpha("white", 1),
                colour = NA
            ),
            legend.key.size = unit(0.65, "cm")
        )
    p_map
}

## Test the map function
# make_map("AFE", 0, "SSP585")
# ggsave(file.path(fig_dir, "fig_IE_country_between_model_map_afe_L0_SSP585.png"),
#     make_map("AFE", 0, "SSP585"),
#     width = 14, height = 6.26, dpi = 300, bg = "transparent"
# )

map_jobs <- expand_grid(est = c("AFE", "IFE"), L = LAGS, scen = SSPS)
for (r in seq_len(nrow(map_jobs))) {
    with(map_jobs[r, ], ggsave(
        file.path(fig_dir, sprintf("fig_IE_country_between_model_map_%s_L%d_%s.png",
                                   tolower(est), L, scen)),
        make_map(est, L, scen), width = 14, height = 6.26, dpi = 300, bg = "transparent"))
}

## ========================================================================== ##
## 5. Scatter plot: IE_i against baseline climate ------------------------------
## ========================================================================== ##
## Every IE_i is the same pair of estimated response surfaces evaluated at one
## country's climate, so against the baseline (2010-2019) temperature the
## panels show where in climate space the interactions raise or lower the
## projected impact. One figure per estimator and SSP, at L_SCAT, and one per
## estimator with a panel for each SSP; countries outside the estimation range
## (in_range, section 1) are left out. Values
## beyond Y_RANGE are pinned to the edge and labelled with their value.
## Countries whose IE_i differs from zero are filled, outlined in ink and
## labelled.
L_SCAT   <- 5
Y_RANGE  <- c(-70, 100)                            # pp
SIG_LAB  <- c(yes = "Significant (95%)", no = "Not significant")

## scen: one SSP, or several (one panel each)
make_scatter <- function(est, scen) {
    d <- cdec %>%
        filter(estimator == est, ssp %in% scen, L == L_SCAT, in_range) %>%
        mutate(panel  = factor(SSP_LABEL[ssp], levels = SSP_LABEL[scen]),
               ie     = 100 * IE_effect,
               y      = pmin(pmax(ie, Y_RANGE[1]), Y_RANGE[2]),
               clip   = y != ie,
               sig_in = SIG_LAB[if_else(sig != "n.s.", "yes", "no")],
               lab    = case_when(clip ~ sprintf("%s %+.2f", ISO_C3, ie),
                                  sig != "n.s." ~ ISO_C3))
    ## significant countries drawn last, on top
    d <- d %>% arrange(sig != "n.s.")

    single <- length(scen) == 1
    ggplot(d, aes(tmp_base, y)) +
        geom_hline(yintercept = 0, colour = INK_MUTED, linewidth = 0.3) +
        geom_point(aes(fill = sig_in, colour = sig_in, stroke = sig_in),
                   shape = 21, size = if (single) 2.6 else 2) +
        ggrepel::geom_text_repel(aes(label = lab), size = if (single) 2.4 else 2.2,
                                 colour = INK_SOFT,
                                 min.segment.length = 0, segment.colour = INK_MUTED,
                                 segment.size = 0.2, max.overlaps = Inf, seed = 1,
                                 na.rm = TRUE) +
        ## fill, outline colour and width merged into one legend (a scenario
        ## with no significant country shows one key)
        scale_fill_manual(name = NULL, values = setNames(c("#3182bd", "gray88"), SIG_LAB),
                          breaks = unname(SIG_LAB)) +
        scale_colour_manual(name = NULL, values = setNames(c(INK, "gray60"), SIG_LAB),
                            breaks = unname(SIG_LAB)) +
        scale_discrete_manual(aesthetics = "stroke", name = NULL,
                              values = setNames(c(0.8, 0.3), SIG_LAB),
                              breaks = unname(SIG_LAB)) +
        { if (!single) facet_wrap(~ panel, ncol = 2) } +
        scale_x_continuous(breaks = seq(0, 30, 5)) +
        coord_cartesian(ylim = Y_RANGE) +
        labs(x = "Baseline temperature, 2010-2019 mean (°C)",
             y = "IE in 2100 (pp)") +
        my_theme +
        theme(plot.background  = element_rect(fill = "white", colour = NA),
              panel.background = element_rect(fill = "white", colour = NA),
              plot.title       = element_text(hjust = 0),
              legend.position  = if (single) "right" else "top")
}

for (est in c("AFE", "IFE")) for (scen in SSPS) {
    ggsave(file.path(fig_dir, sprintf("fig_IE_country_between_model_scatter_%s_L%d_%s.png",
                                      tolower(est), L_SCAT, scen)),
           make_scatter(est, scen), width = 10, height = 6, dpi = 300, bg = "white")
}
for (est in c("AFE", "IFE")) {
    ggsave(file.path(fig_dir, sprintf("fig_IE_country_between_model_scatter_%s_L%d_all_SSPs.png",
                                      tolower(est), L_SCAT)),
           make_scatter(est, SSPS), width = 12, height = 9, dpi = 300, bg = "white")
}

cat("\nWrote:\n  output/IE_country_between_model.csv\n",
    " output/IE_country_between_model_crosstab.txt\n",
    " output/IE_country_between_model_significance.txt\n",
    sprintf(" figures/fig_IE_country_between_model_map_{afe,ife}_L{%s}_{%s}.png (%d maps)\n",
            paste(LAGS, collapse = ","), paste(SSPS, collapse = ","), nrow(map_jobs)),
    sprintf(" figures/fig_IE_country_between_model_scatter_{afe,ife}_L%d_{%s,all_SSPs}.png\n",
            L_SCAT, paste(SSPS, collapse = ",")))
