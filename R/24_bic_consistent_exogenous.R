# 24_bic_consistent_exogenous.R
# Simon, 2026-12-14: "2. Sicklefin: yes to all of this" (switch the headline dBIC to the consistent set-up).
#
# 05b's generalised log-likelihood gives every variable without an equation a plain marginal normal density
# (k = 2). Sicklefin lemon sharks have no equation in the top-down model but are a response in the bottom-up
# model, where their equation has an island random intercept. That asymmetry, not the data, produced the
# whole-model penalty of ln(24) = 3.18 in the reported dBIC of 24.25 (both models have 38 slopes).
# Consistent rule: a variable that is a response in EITHER model is fitted with the island random intercept
# in BOTH; where it has no predictors its equation is intercept-only (k = 3). Variables that are exogenous in
# both models (the environment) keep the marginal normal, which is identical in the two and cancels.
#
# This step recomputed loglik_bic_comparison.csv, the file R/17, R/19, R/20, and R/22 check themselves
# against, without rerunning 05b in the live output folder. 05b now applies the same rule itself:
# MEASURED 2026-12-14, a sandbox rerun of 05b gave the same table (max difference < 1e-9) and reproduced
# every other table of the 2026-10-14 run byte for byte. A fresh 05b run therefore makes this step a check.
# Controls: (1) the OLD rule must reproduce the file 05b saved, row for row, so this script and 05b compute
# the same thing; (2) the new pooled gap must equal the old gap minus ln(24) when the intercept-only fit
# estimates a zero island variance, and is reported either way.
# The file 05b saved is kept once as loglik_bic_comparison_05b_marginal_exogenous.csv.
#
#   Rscript R/24_bic_consistent_exogenous.R [--variant=revised2_islandRE]
# Next: R/17, R/19, R/20, R/22 (in that order), which now apply the same rule.

suppressPackageStartupMessages({
  library(nlme)
  library(here)
})

cli_args <- commandArgs(trailingOnly = TRUE)
variant <- sub("^--variant=", "", grep("^--variant=", cli_args, value = TRUE))
if (!length(variant)) variant <- "revised2_islandRE"
stopifnot(grepl("_islandRE$", variant))
out_dir <- here("Results", "SEM", "variants", variant)
live <- file.path(out_dir, "loglik_bic_comparison.csv")
kept <- file.path(out_dir, "loglik_bic_comparison_05b_marginal_exogenous.csv")
if (!file.exists(kept)) stopifnot(file.copy(live, kept))
saved <- read.csv(kept)

dat <- read.csv(file.path(out_dir, "sem_data_standardised.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(dat) == 24)
eqs_of <- function(nm) {
  tab <- read.csv(file.path(out_dir, paste0("equations_", nm, ".csv")), stringsAsFactors = FALSE)
  split(tab$predictor, factor(tab$response, levels = unique(tab$response)))
}
eq_sets <- list(TD = eqs_of("TD"), BU = eqs_of("BU"))
union_vars <- unique(unlist(lapply(eq_sets, function(e) c(names(e), unlist(e)))))
resp_any <- unique(unlist(lapply(eq_sets, names)))

gen_loglik <- function(eqs, data, consistent) {
  data$island <- factor(data$island)
  if (consistent) for (v in setdiff(resp_any, names(eqs))) eqs[[v]] <- "1"
  ll <- 0; k <- 0
  for (y in names(eqs)) {
    fx <- as.formula(paste(y, "~", paste(eqs[[y]], collapse = " + ")))
    f <- do.call("lme", list(fixed = fx, random = ~ 1 | island, data = data, method = "ML"))
    ll <- ll + as.numeric(logLik(f))
    k <- k + length(fixef(f)) + 2
  }
  for (v in setdiff(union_vars, names(eqs))) {
    x <- data[[v]]
    ll <- ll + sum(dnorm(x, mean(x), sd(x) * sqrt((length(x) - 1) / length(x)), log = TRUE))
    k <- k + 2
  }
  n <- nrow(data)
  c(logLik = ll, k = k, n = n, BIC = -2 * ll + k * log(n), AIC = -2 * ll + 2 * k)
}
table_for <- function(consistent) {
  rows <- do.call(rbind, lapply(names(eq_sets), function(nm) {
    do.call(rbind, lapply(c("pooled", "Atolls", "HighIslands"), function(s) {
      d <- if (s == "pooled") dat else dat[dat$geomorphology == s, ]
      r <- tryCatch(gen_loglik(eq_sets[[nm]], d, consistent),
                    error = function(e) c(logLik = NA, k = NA, n = nrow(d), BIC = NA, AIC = NA))
      data.frame(scenario = nm, subset = s, t(r))
    }))
  }))
  rows$dBIC_vs_best <- ave(rows$BIC, rows$subset, FUN = function(b) b - min(b))
  rows
}

old <- table_for(FALSE)
stopifnot(identical(paste(old$scenario, old$subset), paste(saved$scenario, saved$subset)),
          identical(is.na(old$logLik), is.na(saved$logLik)),
          max(abs(old$logLik - saved$logLik), na.rm = TRUE) < 1e-4,
          all(old$k == saved$k, na.rm = TRUE),
          max(abs(old$dBIC_vs_best - saved$dBIC_vs_best), na.rm = TRUE) < 1e-4)
cat("Control 1: the marginal-exogenous rule reproduces the file 05b saved, row for row\n")

new <- table_for(TRUE)
gap <- function(t, s) t$BIC[t$scenario == "BU" & t$subset == s] - t$BIC[t$scenario == "TD" & t$subset == s]
for (s in c("pooled", "Atolls")) {
  cat(sprintf("%-7s dBIC (BU minus TD): %.2f as saved by 05b, %.2f consistent; k TD %d -> %d, BU %d -> %d\n", s,
              gap(old, s), gap(new, s), old$k[old$scenario == "TD" & old$subset == s],
              new$k[new$scenario == "TD" & new$subset == s], old$k[old$scenario == "BU" & old$subset == s],
              new$k[new$scenario == "BU" & new$subset == s]))
}
stopifnot(new$k[new$scenario == "TD" & new$subset == "pooled"] == new$k[new$scenario == "BU" & new$subset == "pooled"])
cat(sprintf("Control 2: pooled gap moved by %.4f; ln(24) = %.4f\n", gap(old, "pooled") - gap(new, "pooled"), log(24)))

write.csv(new, live, row.names = FALSE)
print(new, row.names = FALSE, digits = 6)
cat("OK: wrote", live, "(consistent exogenous rule). Next: Rscript R/17, R/19, R/20, R/22.\n")
