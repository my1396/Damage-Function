## ========================================================================== ##
## Joint covariance of the M = 8 and M = 4 coefficients, main sample -----------
##
## 3-1_joint_covariance.R for the main-sample fits of 3-14_main_fits.R: the
## countries observed in at least 75% of the 58 years from 1962 to 2019 (112
## countries), every observation with L lags of climate available, L = 0 and
## L = 5, plain lags. The interactive (M = 8) and direct (M = 4) models are
## fitted to the same observations, so their coefficients are dependent; the
## cross block is recovered, as in 3-1, by stacking the two models' per-country
## scores
##     s_{m,i} = Z_{m,i}' e_{m,i}
## (Z the regressors after the model's own projection: the within
## transformation for AFE, Bai's doubly-projected regressors for IFE) and
## sandwiching with the block-diagonal bread. Two meats:
##   V_clu  clustered, sum_i s_i s_i'. For AFE each model's block carries the
##          small-sample factor of fixest, so the diagonal blocks reproduce the
##          clustered covariance of main_fits.rds.
##   V_bai  Bai's heteroskedastic form (IFE only; for AFE a copy of V_clu). Its
##          diagonal blocks reproduce the IFE covariance of main_fits.rds.
## The estimators are those of 3-9 (run_afe, run_ife), evaluated from 3-12;
## run_ife is extended to return its projected regressors and residuals.
##
## Usage: Rscript 3-16_joint_covariance_main.R
## In : output/main_fits.rds   (check only)
## Out: output/joint_covariance_main.rds , joint_covariance_main.txt
## ========================================================================== ##

## ========================================================================== ##
## 1. Main sample and estimators (from 3-12) -----------------------------------
## ========================================================================== ##
src12  <- "/Users/menghan/Documents/GDP/Shared folder/Revision_2026Aug/3-12_lag_stabilization_main.R"
ex12   <- parse(src12, keep.source = TRUE)
stop12 <- grep("^## 3\\. Distributed", readLines(src12))
for (e12 in seq_along(ex12)) if (getSrcref(ex12[e12])[[1]][1] < stop12) eval(ex12[[e12]], globalenv())

LAGS <- c(0, 5)
ESTS <- c("AFE", "IFE")
RG   <- list(M8 = REGS_INTERACT, M4 = REGS_DIRECT)
SPEC <- c(M8 = "Interactive", M4 = "Direct")

## ========================================================================== ##
## 2. Scores -------------------------------------------------------------------
## ========================================================================== ##
## AFE: by FWL, absorbing the country FE, the country trends and the year FE out
## of every regressor gives Z, and Z' e_i is the score. adj is the scalar by
## which fixest's clustered covariance exceeds the raw sandwich.
afe_scores <- function(dat) {
    f  <- run_afe(dat)
    d  <- dat[complete.cases(dat[, c("logD_gdp", terms)]), ]
    fe <- "| iso[tt, tt2] + year"
    m  <- feols(as.formula(paste("logD_gdp ~", paste(terms, collapse = " + "), fe)),
                data = d, notes = FALSE, warn = FALSE)
    Z <- vapply(terms, function(v)
        resid(feols(as.formula(paste(v, "~ 1", fe)), data = d, notes = FALSE, warn = FALSE)),
        numeric(nrow(d)))
    e     <- resid(m)
    bread <- solve(crossprod(Z))
    Vr    <- bread %*% crossprod(rowsum(Z * e, d$iso)) %*% bread
    adj   <- sum(diag(f$vcov)) / sum(diag(Vr))
    stopifnot(max(abs(f$vcov - adj * Vr)) < 1e-6 * max(abs(f$vcov)))
    list(b = coef(m)[terms], bread = bread, scale = 1, adj = adj, Z = Z, e = e,
         iso = d$iso, obs = nrow(d), terms = terms)
}

## IFE: run_ife of 3-9, also returning the projected regressors ZData (climate
## terms and country trends), the residuals, the bread and the observations per
## country
ife_scores <- run_ife
bd <- body(ife_scores)
stopifnot(identical(bd[[length(bd)]][[1]], as.name("list")))
bd[[length(bd)]] <- bquote(c(.(bd[[length(bd)]]),
    list(bread = d0i, scale = obs, adj = 1, Z = ZData, e = residf, iso = dat$iso,
         obs = obs, tpcs = tpcs, terms = terms, keep = seq_len(nvar))))
body(ife_scores) <- bd

## ========================================================================== ##
## 3. Joint sandwich (as 3-1) --------------------------------------------------
## ========================================================================== ##
country_scores <- function(f) rowsum(f$Z * f$e, f$iso)

blk <- function(A, B) {                            # block-diagonal bind
    out <- matrix(0, nrow(A) + nrow(B), ncol(A) + ncol(B))
    out[seq_len(nrow(A)), seq_len(ncol(A))] <- A
    out[nrow(A) + seq_len(nrow(B)), ncol(A) + seq_len(ncol(B))] <- B
    out
}

## Bai's meat, generalised across models: sum_i (Z_{m,i}'Z_{m',i}) * sigma_{mm',i}
bai_meat <- function(f8, f4) {
    n <- length(f8$tpcs); t <- nrow(f8$Z) / n
    k8 <- ncol(f8$Z); k4 <- ncol(f4$Z)
    O <- matrix(0, k8 + k4, k8 + k4)
    for (i in seq_len(n)) {
        idx <- ((i - 1) * t + 1):(i * t)
        Z8 <- f8$Z[idx, , drop = FALSE]; Z4 <- f4$Z[idx, , drop = FALSE]
        e8 <- f8$e[idx]; e4 <- f4$e[idx]
        s <- c(sum(e8*e8), sum(e8*e4), sum(e4*e4)) / max(f8$tpcs[i], 1)
        O[1:k8, 1:k8]           <- O[1:k8, 1:k8]           + crossprod(Z8)     * s[1]
        O[1:k8, k8 + 1:k4]      <- O[1:k8, k8 + 1:k4]      + crossprod(Z8, Z4) * s[2]
        O[k8 + 1:k4, k8 + 1:k4] <- O[k8 + 1:k4, k8 + 1:k4] + crossprod(Z4)     * s[3]
    }
    O[k8 + 1:k4, 1:k8] <- t(O[1:k8, k8 + 1:k4])
    O / f8$obs
}

joint_V <- function(f8, f4) {
    stopifnot(f8$obs == f4$obs, identical(f8$iso, f4$iso))
    S  <- cbind(country_scores(f8), country_scores(f4))
    k8 <- ncol(f8$Z); k4 <- ncol(f4$Z)
    B  <- blk(f8$bread, f4$bread)
    sc <- if (f8$scale == 1) 1 else f8$obs
    a  <- sqrt(c(rep(f8$adj, k8), rep(f4$adj, k4)))   # fixest factor (AFE)
    Vc <- B %*% (crossprod(S) / sc) %*% B / sc * outer(a, a)
    Vb <- if (is.null(f8$tpcs)) NULL else B %*% bai_meat(f8, f4) %*% B / f8$obs
    ## keep only the climate terms of each model
    i8 <- if (is.null(f8$keep)) seq_along(f8$terms) else f8$keep
    i4 <- if (is.null(f4$keep)) seq_along(f4$terms) else f4$keep
    sel <- c(i8, k8 + i4)
    nmv <- c(paste0("M8.", f8$terms[i8]), paste0("M4.", f4$terms[i4]))
    lab <- function(V) { V <- V[sel, sel, drop = FALSE]; dimnames(V) <- list(nmv, nmv); V }
    list(V_clu = lab(Vc), V_bai = if (is.null(Vb)) lab(Vc) else lab(Vb),
         c8 = f8$b[f8$terms[i8]], c4 = f4$b[f4$terms[i4]])
}

## ========================================================================== ##
## 4. Fit ----------------------------------------------------------------------
## ========================================================================== ##
score_one <- function(est, n, m) {
    regs  <<- RG[[m]]
    L     <<- n
    terms <<- c(regs, if (n > 0) as.vector(outer(paste0("l", 1:n, "_"), regs, paste0)))
    d <- make_sample(regs, n)
    if (est == "IFE") ife_scores(d) else afe_scores(d)
}

## slowest models (IFE, L = 5) first
jobs <- expand_grid(est = rev(ESTS), n = rev(LAGS), m = names(RG))
t0 <- Sys.time()
sc <- mclapply(seq_len(nrow(jobs)), function(r)
    score_one(jobs$est[r], jobs$n[r], jobs$m[r]), mc.cores = 16, mc.preschedule = FALSE)
stopifnot(!vapply(sc, inherits, logical(1), "try-error"))
cat(sprintf("fitted %d models in %.1f min\n", nrow(jobs),
            as.numeric(Sys.time() - t0, units = "mins")))

## ========================================================================== ##
## 5. Joint covariance and checks ----------------------------------------------
## ========================================================================== ##
mf <- readRDS(file.path(out_dir, "main_fits.rds"))

JV <- list(); chk <- list()
for (est in ESTS) for (n in LAGS) {
    f   <- setNames(sc[jobs$est == est & jobs$n == n][match(names(RG),
                    jobs$m[jobs$est == est & jobs$n == n])], names(RG))
    jv  <- joint_V(f$M8, f$M4)
    tag <- sprintf("L=%d | %s", n, est)
    ref <- map(SPEC, ~ mf[[sprintf("%s | L=%d | %s", .x, n, est)]])
    JV[[tag]] <- c(jv, list(estimator = est, L = n, terms8 = names(jv$c8),
                            terms4 = names(jv$c4), nobs = ref$M8$nobs,
                            countries = ref$M8$countries, years = ref$M8$years))

    ## the refit is the main fit, and a diagonal block its covariance:
    ## V_clu for AFE, V_bai for IFE
    dev_b <- function(m, cc) max(abs(cc - ref[[m]]$b[names(cc)]))
    dev_V <- function(m, V) {
        ii <- paste0(m, ".", colnames(ref[[m]]$vcov))
        max(abs(V[ii, ii] - ref[[m]]$vcov)) / max(abs(ref[[m]]$vcov))
    }
    Vown <- if (est == "AFE") jv$V_clu else jv$V_bai
    C    <- cov2cor(jv$V_clu)
    chk[[tag]] <- tibble(
        estimator = est, L = n, obs = f$M8$obs,
        adj_M8 = f$M8$adj, adj_M4 = f$M4$adj,
        dev_coef_M8 = dev_b("M8", jv$c8), dev_coef_M4 = dev_b("M4", jv$c4),
        dev_V_M8 = dev_V("M8", Vown), dev_V_M4 = dev_V("M4", Vown),
        cor_tmp  = C["M8.tmp",  "M4.tmp"],
        cor_tmp2 = C["M8.tmp2", "M4.tmp2"],
        cor_pre  = C["M8.pre",  "M4.pre"],
        min_eig  = min(eigen(jv$V_clu, symmetric = TRUE, only.values = TRUE)$values))
}
chk <- bind_rows(chk)
print(as.data.frame(chk %>% mutate(across(where(is.double), ~ signif(.x, 4)))),
      row.names = FALSE)
stopifnot(chk$dev_coef_M8 < 1e-10, chk$dev_coef_M4 < 1e-10,
          chk$dev_V_M8 < 1e-6, chk$dev_V_M4 < 1e-6)

## ========================================================================== ##
## 6. Export -------------------------------------------------------------------
## ========================================================================== ##
saveRDS(JV, file.path(out_dir, "joint_covariance_main.rds"))

## marginal SEs of the climate terms: clustered vs Bai's meat
se_cmp <- map_dfr(names(JV), function(tag) {
    j <- JV[[tag]]
    map_dfr(names(RG), function(m) {
        ii <- paste0(m, ".", RG[[m]])
        tibble(estimator = j$estimator, L = j$L, model = m, term = RG[[m]],
               se_clu = sqrt(diag(j$V_clu))[ii], se_bai = sqrt(diag(j$V_bai))[ii])
    })
}) %>% filter(estimator == "IFE") %>%
    mutate(ratio = round(se_clu / se_bai, 3), across(c(se_clu, se_bai), ~ signif(.x, 3)))

options(width = 150)
sink(file.path(out_dir, "joint_covariance_main.txt"))
cat("JOINT COVARIANCE OF THE M = 8 AND M = 4 COEFFICIENTS, MAIN SAMPLE\n")
cat("=================================================================\n\n")
cat(sprintf("%d countries (observed in at least 75%% of the 58 years 1962-2019), all years\n",
            length(CNTRY)))
cat("with L lags available; L = 0 and L = 5, plain lags.\n\n")
cat("V_clu : clustered meat, sum_i s_i s_i' (for AFE times fixest's factor adj).\n")
cat("V_bai : Bai's heteroskedastic meat (IFE; for AFE a copy of V_clu).\n\n")
cat("dev_coef_* : max |b - b(main_fits.rds)|.\n")
cat("dev_V_*    : max |diagonal block - vcov(main_fits.rds)| / max |vcov|, for\n")
cat("             V_clu (AFE) and V_bai (IFE), the covariances of the main fits.\n")
cat("cor_*      : cross-model correlation of the same term, V_clu.\n\n")
print(as.data.frame(chk %>% mutate(across(where(is.double), ~ signif(.x, 4)))),
      row.names = FALSE)
cat("\n\n--- IFE, marginal se of the contemporaneous climate terms: clustered vs Bai ---\n\n")
print(as.data.frame(se_cmp), row.names = FALSE)
sink()
cat("\nWrote output/joint_covariance_main.rds and joint_covariance_main.txt\n")
