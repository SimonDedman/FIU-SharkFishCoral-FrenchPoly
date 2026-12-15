# 19_atoll_bic_degenerate_fits.R
# The atoll-only TD-vs-BU dBIC that 05b saves (37.8, loglik_bic_comparison.csv) is
# inflated by degenerate island-random-effect fits: with 13 reefs on 7 islands and up
# to 9 predictors, an equation can push its residual SD towards zero and let the island
# intercepts fit the reefs almost exactly, which gives a likelihood spike. This script
# reproduces the corrected figure quoted in the reply to R1,12 ("about 22"), first
# worked out by hand in refute_check_2026-10-15.md (lines 34 and 66).
#
# For each atoll-only equation it fits (a) the 05b model, ML lme with an island random
# intercept, and (b) the same fixed effects with no random effect (ML lm). The dBIC is
# then reported three ways:
#   as_fitted            every equation as in 05b (control: must equal the saved value)
#   degenerate_replaced  equations flagged degenerate use their no-RE fit
#   all_no_RE            every equation uses its no-RE fit
# 05b is not changed: this is a step after it.
#
#   Rscript R/19_atoll_bic_degenerate_fits.R [--variant=revised2_islandRE]
#
# Reads  Results/SEM/variants/<variant>/{sem_data_standardised,equations_TD,equations_BU,loglik_bic_comparison}.csv
# Writes Results/SEM/variants/<variant>/atoll_bic_by_equation.csv
#        Results/SEM/variants/<variant>/atoll_bic_sensitivity.csv

suppressPackageStartupMessages({
  library(nlme)
  library(here)
})

# INFERRED (2026-12-03, from the per-equation table this script writes): on variables
# standardised to SD 1, the two spiked atoll fits have residual SD 0.015 and 0.11 and the
# next smallest is printed below; the pooled 24-reef fits have none under 0.36
# (refute_check_2026-10-15.md line 33). Re-check the gap whenever the data or equations change.
RESID_SD_FLOOR <- 0.2

cli_args <- commandArgs(trailingOnly = TRUE)
variant <- sub("^--variant=", "", grep("^--variant=", cli_args, value = TRUE))
if (!length(variant)) variant <- "revised2_islandRE"
stopifnot(grepl("_islandRE$", variant))
out_dir <- here("Results", "SEM", "variants", variant)

dat <- read.csv(file.path(out_dir, "sem_data_standardised.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(dat) == 24, all(c("Atolls", "HighIslands") %in% dat$geomorphology))
atolls <- dat[dat$geomorphology == "Atolls", ]
atolls$island <- factor(atolls$island)
cat(sprintf("Atolls: %d reefs on %d islands (of %d reefs in all)\n",
            nrow(atolls), nlevels(atolls$island), nrow(dat)))
saved <- read.csv(file.path(out_dir, "loglik_bic_comparison.csv"))
saved <- saved[saved$subset == "Atolls", ]
stopifnot(nrow(saved) == 2, !anyNA(saved$logLik))

eqs_of <- function(nm) {
  tab <- read.csv(file.path(out_dir, paste0("equations_", nm, ".csv")), stringsAsFactors = FALSE)
  split(tab$predictor, factor(tab$response, levels = unique(tab$response)))
}
eq_sets <- list(TD = eqs_of("TD"), BU = eqs_of("BU"))
union_vars <- unique(unlist(lapply(eq_sets, function(e) c(names(e), unlist(e)))))
# 2026-12-14 (Simon: sicklefin set-up, R/24): a variable that is a response in either model is fitted with the
# island random intercept in both; where it has no predictors its equation is intercept-only ("1").
resp_any <- unique(unlist(lapply(eq_sets, names)))
eq_sets <- lapply(eq_sets, function(e) { for (v in setdiff(resp_any, names(e))) e[[v]] <- "1"; e })

# one row per equation: both fits (formulae and ML as in 05b's generalised_loglik)
by_equation <- do.call(rbind, lapply(names(eq_sets), function(nm) {
  eqs <- eq_sets[[nm]]
  do.call(rbind, lapply(names(eqs), function(y) {
    fx <- as.formula(paste(y, "~", paste(eqs[[y]], collapse = " + ")))
    f_re <- do.call("lme", list(fixed = fx, random = ~ 1 | island, data = atolls, method = "ML"))
    f_no <- do.call("lm", list(formula = fx, data = atolls))
    data.frame(
      scenario = nm, response = y, n_predictors = sum(eqs[[y]] != "1"),
      resid_sd_RE = f_re$sigma,
      island_sd_RE = sqrt(as.numeric(VarCorr(f_re)["(Intercept)", "Variance"])),
      logLik_RE = as.numeric(logLik(f_re)), k_RE = length(fixef(f_re)) + 2,
      logLik_noRE = as.numeric(logLik(f_no)), k_noRE = length(coef(f_no)) + 1
    )
  }))
}))
by_equation$logLik_gain_from_RE <- by_equation$logLik_RE - by_equation$logLik_noRE
by_equation$degenerate <- by_equation$resid_sd_RE < RESID_SD_FLOOR

# exogenous variables: marginal normal, as in 05b
marginal <- function(eqs) {
  vs <- setdiff(union_vars, names(eqs))
  ll <- sum(vapply(vs, function(v) {
    x <- atolls[[v]]
    sum(dnorm(x, mean(x), sd(x) * sqrt((length(x) - 1) / length(x)), log = TRUE))
  }, numeric(1)))
  c(ll = ll, k = 2 * length(vs))
}

n <- nrow(atolls)
total <- function(nm, use_noRE) {
  e <- by_equation[by_equation$scenario == nm, ]
  m <- marginal(eq_sets[[nm]])
  ll <- sum(ifelse(use_noRE(e), e$logLik_noRE, e$logLik_RE)) + m[["ll"]]
  k <- sum(ifelse(use_noRE(e), e$k_noRE, e$k_RE)) + m[["k"]]
  data.frame(scenario = nm, logLik = ll, k = k, n = n, BIC = -2 * ll + k * log(n))
}
treatments <- list(
  as_fitted = function(e) rep(FALSE, nrow(e)),
  degenerate_replaced = function(e) e$degenerate,
  all_no_RE = function(e) rep(TRUE, nrow(e))
)
sens <- do.call(rbind, lapply(names(treatments), function(tr) {
  r <- rbind(total("TD", treatments[[tr]]), total("BU", treatments[[tr]]))
  data.frame(
    treatment = tr,
    n_equations_replaced = sum(treatments[[tr]](by_equation)),
    logLik_TD = r$logLik[1], logLik_BU = r$logLik[2], k_TD = r$k[1], k_BU = r$k[2], n_reefs = n,
    dBIC_BU_minus_TD = r$BIC[2] - r$BIC[1] # > 0 favours top-down
  )
}))

# control: the as-fitted row must reproduce what 05b saved for atolls
af <- sens[sens$treatment == "as_fitted", ]
for (nm in c("TD", "BU")) {
  s <- saved[saved$scenario == nm, ]
  cat(sprintf("%s as fitted: logLik %.6f, 05b saved %.6f; k %d vs %d\n",
              nm, af[[paste0("logLik_", nm)]], s$logLik, af[[paste0("k_", nm)]], s$k))
  stopifnot(abs(af[[paste0("logLik_", nm)]] - s$logLik) < 1e-4, af[[paste0("k_", nm)]] == s$k)
}
stopifnot(abs(af$dBIC_BU_minus_TD - saved$dBIC_vs_best[saved$scenario == "BU"]) < 1e-4)

write.csv(by_equation, file.path(out_dir, "atoll_bic_by_equation.csv"), row.names = FALSE)
write.csv(sens, file.path(out_dir, "atoll_bic_sensitivity.csv"), row.names = FALSE)

print(by_equation[order(by_equation$resid_sd_RE), ], row.names = FALSE, digits = 3)
ok <- sort(by_equation$resid_sd_RE[!by_equation$degenerate])
cat(sprintf("Degenerate (residual SD < %.2f): %d of %d equations; smallest non-degenerate residual SD %.3f\n",
            RESID_SD_FLOOR, sum(by_equation$degenerate), nrow(by_equation), ok[1]))
print(sens, row.names = FALSE, digits = 4)
cat("OK: as-fitted control matches loglik_bic_comparison.csv.",
    "Next: quote the degenerate_replaced dBIC, with as_fitted and all_no_RE as its bounds.\n")
