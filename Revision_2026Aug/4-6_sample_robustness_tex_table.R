## ========================================================================== ##
## Cumulative climate coefficients across samples -> LaTeX table ---------------
##
## Sample robustness of the main models (3-18_sample_robustness_main.R), one
## table per lag length (L = 0, 5): the full sample, and near-balanced panels
## keeping the countries observed in at least 50%, 67%, 75% (the main sample)
## or 90% of the years of the L = 0 model. One estimator (IFE), Direct and
## Interactive under each sample. Each cell is the cumulative (long-run)
## coefficient sum_{j=0}^{L} beta_j of a climate term (beta_0 for L = 0);
## standard errors sit in parentheses on the row below. Layout and notes as
## tab_cumulative_main (4-4_cumulative_main_tex_table.R).
##
## In : output/sample_robustness_main_L<L>.csv
## Out: <paper>/tables/tab_sample_robustness_main_L<L>.tex
##
## Usage: Rscript 4-6_sample_robustness_tex_table.R [tex_dir]
## ========================================================================== ##

suppressMessages(library(tidyverse))

## ========================================================================== ##
## 1. Configuration ------------------------------------------------------------
## ========================================================================== ##
root_dir  <- "/Users/menghan/Documents/GDP/Shared folder"
out_dir   <- file.path(root_dir, "Revision_2026Aug", "output")
paper_dir <- "/Users/menghan/Documents/GDP/papers/2026-Nov"

args    <- commandArgs(trailingOnly = TRUE)
tex_dir <- if (length(args) >= 1) args[1] else file.path(paper_dir, "tables")

DIGITS    <- 5                                    # decimals on estimates and SEs
LAGS      <- c(0, 5)                              # one table per lag length
ESTIMATOR <- "IFE"
SAMPLES   <- c("Full", "50%", "67%", "75%", "90%")  # column blocks, in order
SPECS     <- c("Direct", "Interactive")           # columns within each block
MAIN      <- "75%"                                # the sample of tab_cumulative_main

sample_labels <- c("Full" = "Full sample",
                   "50%"  = "50\\%",
                   "67%"  = "67\\%",
                   "75%"  = "75\\% (main)",
                   "90%"  = "90\\%")

## row order and LaTeX labels for the climate terms
term_labels <- c(tmp       = "$T$",
                 tmp2      = "$T^{2}$",
                 pre       = "$P$",
                 pre2      = "$P^{2}$",
                 tmp_pre   = "$T \\times P$",
                 tmp2_pre  = "$T^{2} \\times P$",
                 pre2_tmp  = "$T \\times P^{2}$",
                 tmp2_pre2 = "$T^{2} \\times P^{2}$")

## input, output and label of the table for lag length L
csv_of   <- function(L) file.path(out_dir, sprintf("sample_robustness_main_L%d.csv", L))
stub_of  <- function(L) sprintf("tab_sample_robustness_main_L%d", L)
label_of <- function(L) sprintf("tab:sample_robustness_L%d", L)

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
build_table <- function(d, csv_in) {

    models <- expand_grid(sample = SAMPLES, spec = SPECS) %>%
        mutate(key = paste(sample, spec, sep = "_"),
               col = row_number())
    n_col  <- nrow(models) + 1L                   # + the row-label column

    d <- d %>%
        filter(estimator == ESTIMATOR) %>%
        mutate(key   = paste(sample, spec, sep = "_"),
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

    L    <- unique(d$L)
    yrs0 <- as.integer(strsplit(unique(d$ref_years), "-")[[1]])
    stopifnot(length(L) == 1, length(yrs0) == 2)

    ## ---- header -----------------------------------------------------------
    h_smp <- header(sample_labels[SAMPLES], length(SPECS))
    body <- c(
        "\\toprule",
        h_smp$row, h_smp$rule,
        tex_row("", rep(SPECS, length(SAMPLES))),
        tex_row("", sprintf("(%d)", models$col)),
        "\\midrule")

    ## ---- coefficient block ------------------------------------------------
    for (tm in terms) {
        body <- c(body,
                  tex_row(term_labels[[tm]], pick(tm, "cell")),
                  tex_row("", pick(tm, "secel")))
    }

    ## ---- footer rows ------------------------------------------------------
    ## imputed: country-year cells without an observation, filled by the IFE
    ## estimator, as a share of the countries x years grid
    n_year  <- sapply(strsplit(first("years"), "-"), function(y) diff(as.integer(y)) + 1L)
    imputed <- 1 - first("nobs") / (first("countries") * n_year)
    body <- c(body,
              "\\midrule",
              tex_row("Observations", fmt_int(first("nobs"))),
              tex_row("Countries",    fmt_int(first("countries"))),
              tex_row("Imputed cells (\\%)", fmt_num(100 * imputed, 1)),
              tex_row("Years",        sub("-", "--", first("years"))),
              "\\bottomrule")

    caption <- if (L == 0)
        paste(sprintf("Climate effects across samples, %s, $L=%d$.", ESTIMATOR, L),
              "Each column reports the coefficients from the regression",
              "on the full sample or on a panel with countries observed",
              "in at least the stated share of the years.")
    else
        paste(sprintf("Cumulative climate effects across samples, %s, $L=%d$.",
                      ESTIMATOR, L),
              "Each column reports the cumulative (long-run) coefficients",
              "$\\sum_{\\ell=0}^{L}\\beta_\\ell$ from the distributed-lag regression",
              "on the full sample or on a panel with countries observed",
              "in at least the stated share of the years.")
    obs_note <- if (L == 0)
        "Every column uses all observations of its countries,"
    else
        sprintf("Every column uses the observations with $L=%d$ lags of climate available,", L)

    ## ---- wrapper ----------------------------------------------------------
    c("% ---------------------------------------------------------------------",
      "% Auto-generated by 4-6_sample_robustness_tex_table.R -- do not edit by hand.",
      "% ---------------------------------------------------------------------",
      "\\providecommand{\\sym}[1]{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
      "\\begin{table}[H]",
      "\\centering",
      sprintf("\\caption{%s}", caption),
      sprintf("\\label{%s}", label_of(L)),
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
      paste("\\textit{Notes:} Standard errors in parentheses.",
            sprintf("Full sample: all %d countries.",
                    first("countries")[models$sample == "Full"][1]),
            sprintf(paste("The other samples keep the countries observed in at least",
                          "the stated share of the %d years from %d to %d; the %s",
                          "sample is the main sample of \\autoref{tab:cum_main}."),
                    diff(yrs0) + 1L, yrs0[1], yrs0[2], sub("%", "\\\\%", MAIN)),
            obs_note, "so the samples differ in their countries only.",
            "Imputed cells are the country-year cells with missing data, which the",
            "IFE estimator imputes, as a percentage of all country-year cells.",
            "IFE = interactive fixed effects (Bai, 2009) with four factors and",
            "country-specific quadratic trends. $L$ is the number of climate lags",
            "included.",
            "Significance: \\sym{*} \\(p<0.10\\), \\sym{**} \\(p<0.05\\),",
            "\\sym{***} \\(p<0.01\\)."),
      "\\end{minipage}",
      "\\end{table}")
}

## ========================================================================== ##
## 4. Build and export ---------------------------------------------------------
## ========================================================================== ##
need <- c("sample", "estimator", "spec", "L", "term", "estimate", "std.error",
          "p.value", "nobs", "countries", "years", "ref_years")
dir.create(tex_dir, showWarnings = FALSE, recursive = TRUE)

for (L in LAGS) {
    csv_in <- csv_of(L)
    cum    <- read_csv(csv_in, show_col_types = FALSE)
    if (!all(need %in% names(cum)))
        stop("missing columns in ", csv_in, ": ",
             paste(setdiff(need, names(cum)), collapse = ", "))
    if (!identical(unique(cum$L), L))
        stop("expected L = ", L, " only in ", csv_in)

    path <- file.path(tex_dir, paste0(stub_of(L), ".tex"))
    writeLines(build_table(cum, csv_in), path)
    cat(sprintf("%d models -> %s\n", length(SAMPLES) * length(SPECS), path))
}
