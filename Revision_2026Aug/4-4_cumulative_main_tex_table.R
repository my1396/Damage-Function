## ========================================================================== ##
## Cumulative climate coefficients, main sample -> LaTeX table -----------------
##
## Main sample: the full sample of 3-9, restricted to a near-balanced panel
## (3-11_ife_balanced_preview.R Full): all years with data, and the countries
## observed in at least 75% of the years of the L = 0 sample. The L = 5 model
## uses the same countries (REF_L below), so the lag lengths are comparable.
##
## One table with 8 models: 2 estimators (IFE, AFE) x 2 specifications
## (Direct, Interactive) x 2 lag lengths (L = 0, 5). Each cell is the
## cumulative (long-run) coefficient sum_{j=0}^{L} beta_j of a climate term;
## standard errors sit in parentheses on the row below. The lower panel adds
## AIC = n log(SSR/n) + 2 k, k = climate coefficients, as in
## 3-17_lag_selection_main.R; it compares Direct with Interactive within an
## estimator and lag length (same observations) only.
##
## In : output/ife_balanced_preview_full_cum.csv
##      output/main_fits.rds   (3-14_main_fits.R; nobs, k and SSR for the AIC)
## Out: <paper>/tables/tab_cumulative_main.tex
##
## Usage: Rscript 4-4_cumulative_main_tex_table.R [csv_in] [tex_dir]
## ========================================================================== ##

suppressMessages(library(tidyverse))

## ========================================================================== ##
## 1. Configuration ------------------------------------------------------------
## ========================================================================== ##
root_dir  <- "/Users/menghan/Documents/GDP/Shared folder"
out_dir   <- file.path(root_dir, "Revision_2026Aug", "output")
paper_dir <- "/Users/menghan/Documents/GDP/papers/2026-Nov"

args    <- commandArgs(trailingOnly = TRUE)
csv_in  <- if (length(args) >= 1) args[1] else
    file.path(out_dir, "ife_balanced_preview_full_cum.csv")
tex_dir <- if (length(args) >= 2) args[2] else file.path(paper_dir, "tables")
fits_in <- file.path(out_dir, "main_fits.rds")

DIGITS     <- 5                                   # decimals on estimates and SEs
IC_DIGITS  <- 2                                   # decimals on the AIC
ESTIMATORS <- c("IFE", "AFE")                     # column blocks, in order
SPECS      <- c("Direct", "Interactive")          # sub-blocks within each estimator
SPEC_LAB   <- c(Direct = "Direct", Interactive = "Complete")  # column headers
LAGS       <- c(0, 5)                             # columns within each sub-block
WINDOW     <- "All years"
REF_L      <- 0                                   # lag length that selects the countries

## row order and LaTeX labels for the climate terms
term_labels <- c(tmp       = "$T$",
                 tmp2      = "$T^{2}$",
                 pre       = "$P$",
                 pre2      = "$P^{2}$",
                 tmp_pre   = "$T \\times P$",
                 tmp2_pre  = "$T^{2} \\times P$",
                 pre2_tmp  = "$T \\times P^{2}$",
                 tmp2_pre2 = "$T^{2} \\times P^{2}$")

meta <- list(
    stub    = "tab_cumulative_main",
    caption = paste("Cumulative climate effects, main sample. Each column",
                    "reports the cumulative (long-run) coefficients",
                    "$\\sum_{\\ell=0}^{L}\\beta_\\ell$ from the distributed-lag regression.",
                    "Model (4) is used as the main specification in the text."),
    label   = "tab:cum_main")

## ========================================================================== ##
## 2. Helpers ------------------------------------------------------------------
## ========================================================================== ##
star <- function(p) {
    ifelse(is.na(p), "",
    ifelse(p < 0.01, "\\sym{***}",
    ifelse(p < 0.05, "\\sym{**}",
    ifelse(p < 0.10, "\\sym{*}", ""))))
}

fmt_num <- function(x, digits = DIGITS) {
    ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

fmt_int <- function(x) {
    ifelse(is.na(x), "", formatC(x, format = "d", big.mark = ","))
}

fmt_ic <- function(x) {
    ifelse(is.na(x), "", formatC(x, format = "f", digits = IC_DIGITS, big.mark = ","))
}

## paste a tabular row together
tex_row <- function(...) paste0(paste(c(...), collapse = " & "), " \\\\")

## multicolumn headers and their rules for blocks of equal width
header <- function(labels, width, first_col = 2L) {
    lo <- first_col + (seq_along(labels) - 1L) * width
    list(row  = tex_row("", sprintf("\\multicolumn{%d}{c}{%s}", width, labels)),
         rule = paste(sprintf("\\cmidrule(lr){%d-%d}", lo, lo + width - 1L), collapse = ""))
}

## ========================================================================== ##
## 3. Table builder ------------------------------------------------------------
## ========================================================================== ##
build_table <- function(d, ic) {

    models <- expand_grid(estimator = ESTIMATORS, spec = SPECS, L = LAGS) %>%
        mutate(window = WINDOW,
               ref_L  = REF_L,
               key    = paste(estimator, spec, L, sep = "_"),
               col    = row_number()) %>%
        left_join(ic %>% select(key, AIC, nobs_fit = nobs), by = "key")
    n_col  <- nrow(models) + 1L                   # + the row-label column
    if (anyNA(models$AIC))
        stop("missing models in ", fits_in, ": ",
             paste(models$key[is.na(models$AIC)], collapse = ", "))

    d <- d %>%
        filter(restricted) %>%
        semi_join(models, by = c("estimator", "spec", "L", "window", "ref_L")) %>%
        mutate(key   = paste(estimator, spec, L, sep = "_"),
               cell  = paste0(fmt_num(estimate), star(p.value)),
               secel = paste0("(", fmt_num(std.error), ")"))

    missing <- setdiff(models$key, d$key)
    if (length(missing))
        stop("missing models in ", csv_in, ": ", paste(missing, collapse = ", "))

    terms <- names(term_labels)[names(term_labels) %in% unique(d$term)]

    pick <- function(tm, what) {
        v <- d[[what]][match(paste(tm, models$key), paste(d$term, d$key))]
        ifelse(is.na(v), "", v)
    }
    first <- function(what) d[[what]][match(models$key, d$key)]

    ## the fits behind the AIC must be the models of the table
    if (!identical(as.integer(first("nobs")), as.integer(models$nobs_fit)))
        stop("observations differ between ", csv_in, " and ", fits_in)
    yrs0 <- as.integer(strsplit(first("years")[models$L == REF_L][1], "-")[[1]])

    ## ---- header -----------------------------------------------------------
    h_est  <- header(ESTIMATORS, length(SPECS) * length(LAGS))
    h_spec <- header(rep(unname(SPEC_LAB[SPECS]), length(ESTIMATORS)), length(LAGS))
    body <- c(
        "\\toprule",
        h_est$row,  h_est$rule,
        h_spec$row, h_spec$rule,
        tex_row("", sprintf("(%d)", models$col)),
        tex_row("", sprintf("$L=%d$", models$L)),
        "\\midrule")

    ## ---- coefficient block ------------------------------------------------
    for (tm in terms) {
        body <- c(body,
                  tex_row(term_labels[[tm]], pick(tm, "cell")),
                  tex_row("", pick(tm, "secel")))
    }

    ## ---- footer rows ------------------------------------------------------
    body <- c(body,
              "\\midrule",
              tex_row("Observations", fmt_int(first("nobs"))),
              tex_row("Countries",    fmt_int(first("countries"))),
              tex_row("Years",        sub("-", "--", first("years"))),
              tex_row("AIC",          fmt_ic(models$AIC)),
              "\\bottomrule")

    ## ---- wrapper ----------------------------------------------------------
    c("% ---------------------------------------------------------------------",
      "% Auto-generated by 4-4_cumulative_main_tex_table.R -- do not edit by hand.",
      "% ---------------------------------------------------------------------",
      "\\providecommand{\\sym}[1]{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
      "\\begin{table}[H]",
      "\\centering",
      sprintf("\\caption{%s}", meta$caption),
      sprintf("\\label{%s}", meta$label),
      "\\begin{adjustbox}{max width=\\textwidth}",
      sprintf("\\begin{tabular}{l*{%d}{c}}", n_col - 1L),
      body,
      "\\end{tabular}",
      "\\end{adjustbox}",
      "",
      "% notes live in their own \\textwidth minipage: threeparttable would",
      "% size them to the *unscaled* tabular and run past the right margin.",
      "\\vspace{0.4em}",
      "\\begin{minipage}{\\textwidth}",
      "\\footnotesize",
      paste(sprintf(paste("\\textit{Notes:} Standard errors in parentheses.",
                          "Sample: the %d countries observed in at least 75\\%%",
                          "of the %d years from %d to %d."),
                    first("countries")[1], diff(yrs0) + 1L, yrs0[1], yrs0[2]),
            "Both lag lengths use the same",
            "countries; $L=5$ requires five lags of climate. AFE = additive",
            "country and year fixed effects with country-specific quadratic trends,",
            "standard errors clustered by country; IFE = interactive fixed",
            "effects (Bai, 2009) with four factors and country-specific",
            "quadratic trends. $L$ is the number of climate lags included.",
            "Significance: \\sym{*} \\(p<0.10\\), \\sym{**} \\(p<0.05\\),",
            "\\sym{***} \\(p<0.01\\)."),
      "\\end{minipage}",
      "\\end{table}")
}

## ========================================================================== ##
## 4. Build and export ---------------------------------------------------------
## ========================================================================== ##
cum <- read_csv(csv_in, show_col_types = FALSE)

need <- c("L", "window", "restricted", "ref_L", "estimator", "spec", "term",
          "estimate", "std.error", "p.value", "nobs", "countries", "years")
if (!all(need %in% names(cum)))
    stop("missing columns in ", csv_in, ": ",
         paste(setdiff(need, names(cum)), collapse = ", "))

## AIC of each model, from its SSR on its own estimation sample
ic <- map_dfr(readRDS(fits_in), function(f)
    tibble(key  = paste(f$estimator, f$spec, f$L, sep = "_"), nobs = f$nobs,
           AIC  = f$nobs * log(f$ssr / f$nobs) + 2 * f$k))
if (anyNA(ic$AIC))
    stop("no SSR in ", fits_in, ": rerun 3-14_main_fits.R")

dir.create(tex_dir, showWarnings = FALSE, recursive = TRUE)
path <- file.path(tex_dir, paste0(meta$stub, ".tex"))
writeLines(build_table(cum, ic), path)
cat(sprintf("%d models -> %s\n", length(ESTIMATORS) * length(SPECS) * length(LAGS), path))
