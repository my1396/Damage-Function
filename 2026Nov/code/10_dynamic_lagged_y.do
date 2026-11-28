*! Dynamic panel: lagged dependent variable added to the M = 8 interactive model.
*!
*! Table S4 of the paper (main sample, GMM1-GMM5).
*!
*! Six columns per sample -- the main sample (the near-balanced panel of
*! code/_main_sample.R, 112 countries) and the full sample (170):
*!   (1) AFE   within estimator with L.logd_gdp (Nickell-biased benchmark)
*!   (2) GMM1  collapse, all lags, country quadratic trends, one-step
*!   (3) GMM2  collapse, all lags, NO country trends,        one-step
*!   (4) GMM3  collapse, all lags, NO country trends,        two-step
*!   (5) GMM4  collapse, lag(2 4), NO country trends,        two-step
*!   (6) GMM5  collapse, lag(2 6), NO country trends,        two-step
*!
*! WHY THE COUNTRY TRENDS COME OUT. The cluster-robust covariance of the moment
*! conditions is a sum of N_g rank-one matrices, so its rank is at most the
*! number of countries (112 main, 170 full). With the country-specific
*! quadratic trends in iv() the instrument count in the main sample is
*!     8 climate + 54 year + 224 trends + 56 collapsed lags = 342 > 112,
*! the matrix is singular, xtabond2 falls back to a generalized inverse and the
*! Hansen statistic collapses to 0.00 with p = 1.000 -- a test with no power,
*! not evidence of valid instruments (Roodman 2009). The 224 trend instruments
*! carry 224 parameters too, so they add NOTHING to the Hansen df; collapsing
*! the gmm() block cut the df from 1353 to 55 and left p at 1.000, because the
*! binding constraint is total instruments against clusters. Dropping the
*! trends puts the count at 120: below the 122 countries of the earlier
*! stationary sample, but still above the 112 of the main sample, so the
*! Hansen tests of GMM2 and GMM3 are weakened there too (xtabond2 warns that
*! the instruments are many). Only the lag-limited GMM4 (67) and GMM5 (69) stay
*! well below the country count in both samples.
*!
*! The previous UNCOLLAPSED column is gone: it also failed the AR(1) test with
*! the wrong sign (z = +1.77 stationary sample, +1.29 full), where
*! first-differencing should induce strong negative first-order correlation.
*!
*! Do NOT add twostep to column (2): with the trends in, the two-step weight
*! matrix is singular and the estimator degenerates to _b[L.logd_gdp] = 0.
*!
*! All columns within a sample are run on the SAME observations -- e(sample)
*! from column (2), the binding constraint.
*!
*! Usage, from the package root:  stata-se -b do code/10_dynamic_lagged_y.do
*! Requires: reghdfe, ftools, xtabond2, estout (ssc install)
*! Out: output/dynamic_lagged_y.txt / .csv / .tex

clear all
set more off
set linesize 200
* run from the package root (the folder holding code/); data/ is the shared
* folder one level up
capture mkdir "output"

local X8   tmp tmp2 pre pre2 tmp_pre tmp2_pre tmp_pre2 tmp2_pre2
local KEEP L.logd_gdp `X8'

* Scratch lines for stepping through the loop body interactively -- set one of
* these by hand, then run the loop contents. They must stay commented out: in
* batch mode the second gen aborts the do-file with r(110).
// gen smp = "main"
// gen smp = "full"

*==============================================================================*
**# Loop over the two samples
*==============================================================================*
foreach smp in main full {

    use "../data/GDP_reg_panelData_full_sample.dta", clear
    capture drop if iso == "KIR"

    * MAIN SAMPLE: the near-balanced panel of code/_main_sample.R --
    * the countries observed in at least 75% of the years of the static
    * (L = 0) model, i.e. of the years with GDP growth and climate for at least
    * one country (112 countries, 58 years 1962-2019).
    if "`smp'" == "main" {
        egen byte nmiss = rowmiss(logd_gdp `X8')
        gen byte ok0 = nmiss == 0
        quietly levelsof year if ok0
        local nyr : word count `r(levels)'
        bys iso: egen nok0 = total(ok0)
        keep if nok0 >= 0.75 * `nyr'
        quietly levelsof iso
        di as text "main sample: `: word count `r(levels)'' countries, `nyr' years"
        drop nmiss ok0 nok0
    }

    xtset country_id year

    * trend variables on the calendar year
    capture drop trend trend2
    sort country_id year
    bys country_id (year): gen trend = year - 1961
    gen trend2 = trend^2

    local TR c.trend#i.country_id c.trend2#i.country_id

    *--- (2) collapse, all lags, country trends, ONE-step ---------------------*
    * Reproduces the previous "GMM coll." column. One-step only: see header.
    xtabond2 logd_gdp L.logd_gdp `X8' i.year `TR', ///
        gmm(L.logd_gdp, collapse) iv(`X8' i.year `TR') ///
        nolevel robust
    estadd local trends "Yes"
    estadd local laglim "all"
    estadd local step   "1"
    estimates store GMM1_`smp'

    * COMMON ESTIMATION SAMPLE, taken from the column above.
    capture drop esamp
    gen byte esamp = e(sample)

    *--- (3) collapse, all lags, no trends, ONE-step --------------------------*
    xtabond2 logd_gdp L.logd_gdp `X8' i.year if esamp, ///
        gmm(L.logd_gdp, collapse) iv(`X8' i.year) ///
        nolevel robust
    estadd local trends "No"
    estadd local laglim "all"
    estadd local step   "1"
    estimates store GMM2_`smp'

    *--- (4) collapse, all lags, no trends, TWO-step --------------------------*
    xtabond2 logd_gdp L.logd_gdp `X8' i.year if esamp, ///
        gmm(L.logd_gdp, collapse) iv(`X8' i.year) ///
        nolevel twostep robust
    estadd local trends "No"
    estadd local laglim "all"
    estadd local step   "2"
    estimates store GMM3_`smp'

    *--- (5) collapse, lag(2 4), no trends, TWO-step --------------------------*
    xtabond2 logd_gdp L.logd_gdp `X8' i.year if esamp, ///
        gmm(L.logd_gdp, lag(2 4) collapse) iv(`X8' i.year) ///
        nolevel twostep robust
    estadd local trends "No"
    estadd local laglim "2--4"
    estadd local step   "2"
    estimates store GMM4_`smp'

    *--- (6) collapse, lag(2 6), no trends, TWO-step --------------------------*
    xtabond2 logd_gdp L.logd_gdp `X8' i.year if esamp, ///
        gmm(L.logd_gdp, lag(2 6) collapse) iv(`X8' i.year) ///
        nolevel twostep robust
    estadd local trends "No"
    estadd local laglim "2--6"
    estadd local step   "2"
    estimates store GMM5_`smp'

    *--- (1) AFE within estimator with lagged y, on the GMM sample ------------*
    reghdfe logd_gdp L.logd_gdp `X8' if esamp, ///
        absorb(i.year `TR') vce(cluster country_id)
    estadd local trends "Yes"
    estadd local laglim "--"
    estadd local step   "--"
    estimates store AFE_`smp'
}

*==============================================================================*
**# Side-by-side table
*==============================================================================*
local MODELS AFE_main GMM1_main GMM2_main GMM3_main GMM4_main GMM5_main ///
             AFE_full GMM1_full GMM2_full GMM3_full GMM4_full GMM5_full

* The paper reports the main sample only; the full sample stays in the
* .txt/.csv exports and the log for reference.
* The paper table's AFE column is the static model of Table S1 (Interactive,
* L = 0, no lagged y), from the R estimates (02_sample_selection.R). The AFE
* with lagged y (column (1) above) stays in the .txt/.csv exports only; its
* absorb() has year effects and country trend slopes but no country
* intercepts (c.trend#i.country_id omits them).
local MODELS_TEX GMM1_main GMM2_main GMM3_main GMM4_main GMM5_main

local VLAB varlabels(               ///
    L.logd_gdp "L.dlnGDP"           ///
    tmp        "T"                  ///
    tmp2       "T^2"                ///
    pre        "P"                  ///
    pre2       "P^2"                ///
    tmp_pre    "T x P"              ///
    tmp2_pre   "T^2 x P"            ///
    tmp_pre2   "T x P^2"            ///
    tmp2_pre2  "T^2 x P^2" )

local MT mtitles("AFE" "GMM1" "GMM2" "GMM3" "GMM4" "GMM5"    ///
                 "AFE" "GMM1" "GMM2" "GMM3" "GMM4" "GMM5")
local PAT pattern(1 0 0 0 0 0 1 0 0 0 0 0)
local SFMT fmt(%9.0fc %9.0fc %9.0fc 0 0 0 %9.3f %9.3f %9.3f %9.3f)
* The paper table drops the Sargan test: it is not robust to heteroskedasticity
* and rejects in every column, so with robust weighting Hansen is the test to
* read. Sargan stays in the .txt/.csv exports and the log.
local SFMT_TEX fmt(%9.0fc %9.0fc %9.0fc 0 0 0 %9.3f %9.3f %9.3f)

local TABOPT keep(`KEEP') order(`KEEP') b(%9.5f) se(%9.5f)                     ///
    star(* 0.10 ** 0.05 *** 0.01)                                             ///
    mgroups("Main sample" "Full sample", `PAT')                         ///
    `MT'                                                                      ///
    stats(N N_g j trends laglim step ar1p ar2p sarganp hansenp,               ///
          labels("Observations" "Countries" "Instruments" "Country trends"    ///
                 "Lag depth" "GMM step" "AR(1) p" "AR(2) p" "Sargan p"        ///
                 "Hansen p")                                                  ///
          `SFMT')                                                             ///
    `VLAB' nonumbers

di _n(2) "===== Side-by-side: dynamic models with lagged y ====="
esttab `MODELS', `TABOPT'

esttab `MODELS' using "output/dynamic_lagged_y.txt", ///
    `TABOPT' fixed replace

esttab `MODELS' using "output/dynamic_lagged_y.csv", ///
    `TABOPT' csv replace

* NOTE ON THE LaTeX LABELS. Stata expands $T, $P and $p inside double-quoted
* strings as GLOBAL MACROS and silently deletes them, so "$T^2$" reached esttab
* as "^2$" and "AR(1) $p$" as "AR(1) $". Every dollar is therefore escaped as
* \$. esttab additionally escapes _ as \_ for LaTeX, which breaks the subscript
* in GDP_{t-1}; substitute(\_ _) undoes that. Neither applies to the .txt/.csv
* exports above, which is why only this call carries them.
esttab `MODELS_TEX' using "output/dynamic_lagged_y.tex", ///
    keep(`KEEP') order(`KEEP') b(%9.5f) se(%9.5f) ///
    star(* 0.10 ** 0.05 *** 0.01) ///
    mtitles("GMM1" "GMM2" "GMM3" "GMM4" "GMM5") ///
    stats(N N_g j trends laglim step ar1p ar2p hansenp, ///
          labels("Observations" "Countries" "Instruments" "Country trends" ///
                 "Lag depth" "GMM step" "AR(1) \$p\$" "AR(2) \$p\$" ///
                 "Hansen \$p\$") ///
          `SFMT_TEX') ///
    varlabels(L.logd_gdp "\$\Delta\ln \mathrm{GDP}_{t-1}\$" ///
        tmp "\$T\$" tmp2 "\$T^2\$" pre "\$P\$" pre2 "\$P^2\$" ///
        tmp_pre "\$T \times P\$" tmp2_pre "\$T^2 \times P\$" ///
        tmp_pre2 "\$T \times P^2\$" tmp2_pre2 "\$T^2 \times P^2\$") ///
    substitute(\_ _) ///
    nonumbers booktabs replace

di _n(2) "===== p-values ====="
estimates table `MODELS', keep(`KEEP') b(%10.6f) p(%8.4f)

di _n(2) "===== Written to output/dynamic_lagged_y.{txt,csv,tex} ====="
exit, clear STATA
