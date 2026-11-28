## ========================================================================== ##
## Dynamic lagged-y esttab output -> paper-ready LaTeX table ------------------ 
##
## S1_dynamic_lagged_y.do writes a bare `tabular` (esttab booktabs). This wraps
## it in a float with caption, label, adjustbox and a \textwidth notes block,
## matching the other supplement tables, and drops it into the paper's tables/
## directory. Re-run after every Stata run; nothing here is hand-edited.
## Sample: the main sample (near-balanced panel, as tab_cumulative_main). The
## numbers quoted in the notes (countries, years, instrument counts, Hansen p)
## are read from the table and from main_fits.rds, which also checks that the
## Stata sample has the countries of the main sample.
##
## The first column, AFE, is the static model of tab_cumulative_main
## (Interactive, L = 0, no lagged y): its cells are taken from the CSV behind
## that table and formatted as in 4-4_cumulative_main_tex_table.R, so the
## column reproduces it exactly. Stata exports GMM1-GMM5 only.
##
## In : output/dynamic_lagged_y.tex          (written by S1_dynamic_lagged_y.do)
##      output/ife_balanced_preview_full_cum.csv  (the AFE column)
##      output/main_fits.rds                 (3-14_main_fits.R; countries and
##                                            years of the main sample)
## Out: <paper>/tables/tab_dynamic_lagged_y.tex
##
## Usage: Rscript 4-3_dynamic_tex_table.R [tex_in] [tex_out]
## ========================================================================== ##

## ========================================================================== ##
## 1. Configuration ------------------------------------------------------------
## ========================================================================== ##
root_dir  <- "/Users/menghan/Documents/GDP/Shared folder"
out_dir   <- file.path(root_dir, "Revision_2026Aug", "output")
paper_dir <- "/Users/menghan/Documents/GDP/papers/2026-Aug"

args    <- commandArgs(trailingOnly = TRUE)
tex_in  <- if (length(args) >= 1) args[1] else
    file.path(out_dir, "dynamic_lagged_y.tex")
tex_out <- if (length(args) >= 2) args[2] else
    file.path(paper_dir, "tables", "tab_dynamic_lagged_y.tex")

fits_in <- file.path(out_dir, "main_fits.rds")
cum_in  <- file.path(out_dir, "ife_balanced_preview_full_cum.csv")
REF_L   <- 0                                     # lag length that defines the main sample
DIGITS  <- 5                                     # decimals, as esttab b(%9.5f) and 4-4

LABEL   <- "tab:dynamic_lagged_y"
CAPTION <- paste("Climate effects in a dynamic specification with a lagged",
                 "dependent variable, main sample, with the static AFE model",
                 "for comparison. GMM1 reproduces the",
                 "country-trend specification whose overidentification test is",
                 "not computable; GMM2--GMM5 drop the trends to cut the",
                 "instrument count, which falls below the number of countries",
                 "only when the lag depth is also limited (GMM4 and GMM5).")

## ========================================================================== ##
## 2. Strip the esttab wrapper -------------------------------------------------
## ========================================================================== ##
x <- readLines(tex_in)

## esttab emits "{", "\def\sym...", tabular, "}" -- keep only the tabular, and
## drop its two trailing \multicolumn note rows (they are re-set below, outside
## the adjustbox, so they scale with the page rather than the table).
i0 <- grep("^\\\\begin\\{tabular\\}", x)
i1 <- grep("^\\\\end\\{tabular\\}",   x)
if (length(i0) != 1 || length(i1) != 1)
    stop("expected exactly one tabular in ", tex_in)

tab <- x[i0:i1]
tab <- tab[!grepl("\\\\multicolumn\\{[0-9]+\\}\\{l\\}\\{\\\\footnotesize", tab)]

ncol <- as.integer(sub(".*\\*\\{([0-9]+)\\}\\{c\\}.*", "\\1", tab[1]))
if (is.na(ncol)) stop("could not read the column count from ", tab[1])

## ========================================================================== ##
## 3. Static AFE column --------------------------------------------------------
## ========================================================================== ##
## the AFE, Interactive, L = 0 model of tab_cumulative_main (the rows 4-4 reads)
cum <- read.csv(cum_in)
afe <- cum[cum$restricted & cum$window == "All years" & cum$ref_L == REF_L &
           cum$L == 0 & cum$estimator == "AFE" & cum$spec == "Interactive", ]

## row labels of the esttab table for the climate terms
afe_rows <- c(tmp       = "$T$",
              tmp2      = "$T^2$",
              pre       = "$P$",
              pre2      = "$P^2$",
              tmp_pre   = "$T \\times P$",
              tmp2_pre  = "$T^2 \\times P$",
              pre2_tmp  = "$T \\times P^2$",
              tmp2_pre2 = "$T^2 \\times P^2$")
if (!setequal(afe$term, names(afe_rows)))
    stop("expected the 8 climate terms of AFE, Interactive, L = 0 in ", cum_in)

star <- function(p) {
    ifelse(p < 0.01, "\\sym{***}",
    ifelse(p < 0.05, "\\sym{**}",
    ifelse(p < 0.10, "\\sym{*}", "")))
}
fmt_num <- function(x) formatC(x, format = "f", digits = DIGITS)

## the AFE cell of each row, by row label; standard errors by the label of the
## coefficient row above; every other row (lagged y, GMM tests) stays empty
coef_cell <- setNames(paste0(fmt_num(afe$estimate), star(afe$p.value)), afe_rows[afe$term])
se_cell   <- setNames(paste0("(", fmt_num(afe$std.error), ")"), afe_rows[afe$term])
stat_cell <- c("Observations"   = formatC(afe$nobs[1], format = "d", big.mark = ","),
               "Countries"      = as.character(afe$countries[1]),
               "Country trends" = "Yes",
               "Lag depth"      = "--",
               "GMM step"       = "--")
cells <- c(coef_cell, stat_cell)

prev <- ""
for (i in seq_along(tab)) {
    j <- regexpr("&", tab[i], fixed = TRUE)
    if (j < 0) next                                # rules, \begin/\end{tabular}
    lab  <- trimws(substr(tab[i], 1, j - 1))
    cell <- if (grepl("{GMM1}", tab[i], fixed = TRUE)) "\\multicolumn{1}{c}{AFE}"
            else if (lab == "" && prev %in% names(se_cell)) se_cell[[prev]]
            else if (lab %in% names(cells)) cells[[lab]]
            else ""
    tab[i] <- paste0(substr(tab[i], 1, j), cell, "&", substring(tab[i], j + 1))
    if (lab != "") prev <- lab
}
if (!all(names(cells) %in% trimws(sub("&.*", "", tab))))
    stop("rows missing in ", tex_in, ": ",
         paste(setdiff(names(cells), trimws(sub("&.*", "", tab))), collapse = ", "))
ncol    <- ncol + 1L
tab[1]  <- sprintf("\\begin{tabular}{l*{%d}{c}}", ncol)

## ========================================================================== ##
## 4. Notes --------------------------------------------------------------------
## ========================================================================== ##
## the numeric cells of a statistics row, named by the column titles
hdr  <- grep("\\\\multicolumn\\{1\\}\\{c\\}\\{AFE\\}", tab, value = TRUE)
cols <- regmatches(hdr, gregexpr("(?<=\\{c\\}\\{)[^}]+", hdr, perl = TRUE))[[1]]
stat_row <- function(label) {
    r <- tab[startsWith(tab, label)]
    if (length(r) != 1) stop("expected one '", label, "' row in ", tex_in)
    v <- trimws(strsplit(sub("\\\\\\\\\\s*$", "", r), "&", fixed = TRUE)[[1]][-1])
    setNames(suppressWarnings(as.numeric(gsub(",", "", v))), cols)
}
inst  <- stat_row("Instruments")
nobs  <- stat_row("Observations")
nobs_gmm <- unique(nobs[names(nobs) != "AFE"])
stopifnot(length(nobs_gmm) == 1)
nobs_gmm <- formatC(nobs_gmm, format = "d", big.mark = ",")
hans  <- stat_row("Hansen $p$")
n_cty <- unique(na.omit(stat_row("Countries")))

## the Stata sample must be the main sample
f0 <- Filter(function(f) f$L == REF_L, readRDS(fits_in))[[1]]
if (length(n_cty) != 1 || n_cty != f0$countries)
    stop("countries in ", tex_in, " (", paste(n_cty, collapse = ", "),
         ") differ from the main sample in ", fits_in, " (", f0$countries, ")")
yrs <- f0$years

## the caption and notes assume GMM1-GMM3 above the country count, GMM4-GMM5 below
over <- names(inst)[!is.na(inst) & inst > n_cty]
if (!identical(over, c("GMM1", "GMM2", "GMM3")))
    stop("instruments above the ", n_cty, " countries in ", paste(over, collapse = ", "),
         ": revise CAPTION and NOTES")

NOTES <- paste(
    "\\textit{Notes:} Standard errors in parentheses.",
    sprintf("Sample: the %d countries observed in at least 75\\%% of the %d years",
            n_cty, diff(yrs) + 1L),
    sprintf("from %d to %d.", yrs[1], yrs[2]),
    "The dependent variable is the growth rate of GDP per capita. AFE is the",
    "static model of \\autoref{tab:cum_main} (Interactive, $L=0$), with additive",
    "fixed effects, country-specific quadratic trends and standard errors",
    "clustered by country; it has no lagged dependent variable, which would",
    "make the within estimator subject to \\citet{Nickell1981} bias.",
    "GMM1--GMM5 are \\citet{Arellano1991} difference GMM with the instrument",
    "matrix collapsed, differing in whether the country-specific quadratic",
    "trends are included, in the depth of lags used as instruments, and in",
    "whether the one- or two-step weight matrix is used. They share the same",
    sprintf("%s observations, fewer than AFE because the differenced lag needs",
            nobs_gmm),
    "the two preceding years of growth.",
    "AR(1) and AR(2) are the Arellano--Bond tests for serial correlation in",
    "the differenced residuals.",
    "Hansen is the overidentification test, robust to heteroskedasticity.",
    "The cluster-robust covariance of the moment",
    "conditions has rank at most the number of countries, so it is singular",
    sprintf("when the instruments outnumber the %d countries. In GMM1 the %d",
            n_cty, 2L * n_cty),
    sprintf("country-trend instruments push the count to %d, and the Hansen",
            inst[["GMM1"]]),
    sprintf("statistic collapses to $p=%.3f$, which reflects a test without power",
            hans[["GMM1"]]),
    "rather than valid instruments. GMM2 and GMM3 drop the trends but keep",
    sprintf("%d instruments, still more than the countries, so their Hansen tests",
            inst[["GMM2"]]),
    "are weakened too. GMM4 and GMM5 also limit the lag depth, to",
    sprintf("%d and %d instruments, and give the informative Hansen tests.",
            inst[["GMM4"]], inst[["GMM5"]]),
    "\\sym{*} \\(p<0.10\\), \\sym{**} \\(p<0.05\\), \\sym{***} \\(p<0.01\\).")

## ========================================================================== ##
## 5. Wrap and export ----------------------------------------------------------
## ========================================================================== ##
tex <- c(
    "% ---------------------------------------------------------------------",
    "% Auto-generated by 4-3_dynamic_tex_table.R from the esttab output of",
    "% S1_dynamic_lagged_y.do -- do not edit by hand.",
    "% ---------------------------------------------------------------------",
    "\\providecommand{\\sym}[1]{\\ifmmode^{#1}\\else\\(^{#1}\\)\\fi}",
    "\\begin{table}[H]",
    "\\centering",
    "% No \\cite in the caption: it is a moving argument written to the .lot,",
    "% and an unprotected \\citet there breaks the .aux on the next run.",
    sprintf("\\caption{%s}", CAPTION),
    sprintf("\\label{%s}", LABEL),
    "\\begin{adjustbox}{max width=\\textwidth}",
    tab,
    "\\end{adjustbox}",
    "",
    "% notes live in their own \\textwidth minipage so they wrap to the page",
    "% rather than to the (scaled) tabular.",
    "\\vspace{0.4em}",
    "\\begin{minipage}{\\textwidth}",
    "\\footnotesize",
    NOTES,
    "\\end{minipage}",
    "\\end{table}")

dir.create(dirname(tex_out), showWarnings = FALSE, recursive = TRUE)
writeLines(tex, tex_out)
cat(sprintf("%d model columns -> %s\n", ncol, tex_out))
