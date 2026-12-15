# 23_bic_sicklefin_sensitivity.R
# Simon, 2026-12-14: "yes, run the refit without the sicklefin node." His concern: the sicklefin contribution
# to the whole-model dBIC (9.4 of 24.2) comes from the model set-up, not from what the data say.
#
# Pooled top-down vs bottom-up BIC (BU minus TD, > 0 favours top-down), summed over the component equations
# exactly as R/20 and R/22 do (ML lme, random intercept for island, n = 24), under three set-ups:
#   A  as reported until 2026-12-14: sicklefin lemon sharks are exogenous in TD (marginal normal, k = 2) and a response in BU
#      (lme with 2 predictors, k = 5).
#   B  consistent exogenous treatment: in TD the sicklefin node is an intercept-only lme with the same island
#      random intercept (k = 3), so the two models differ in that equation only by the two predictors.
#   C  sicklefin node removed from both models: no sicklefin equation, and sicklefin dropped as a predictor
#      of reef sharks and piscivores in TD.
# Control: B must reproduce bic_by_node_pooled.csv (the reported set-up since 2026-12-14; A before that).
#
#   Rscript R/23_bic_sicklefin_sensitivity.R [--variant=revised2_islandRE]
# Writes bic_sicklefin_sensitivity.csv.

suppressPackageStartupMessages({
  library(nlme)
  library(here)
})

cli_args <- commandArgs(trailingOnly = TRUE)
variant <- sub("^--variant=", "", grep("^--variant=", cli_args, value = TRUE))
if (!length(variant)) variant <- "revised2_islandRE"
out_dir <- here("Results", "SEM", "variants", variant)
SL <- "sicklefin_lemon_sharks"

dat <- read.csv(file.path(out_dir, "sem_data_standardised.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(dat) == 24, !anyDuplicated(dat$reef_name))
dat$island <- factor(dat$island)
n <- nrow(dat)
eqs_of <- function(nm) {
  tab <- read.csv(file.path(out_dir, paste0("equations_", nm, ".csv")), stringsAsFactors = FALSE)
  split(tab$predictor, factor(tab$response, levels = unique(tab$response)))
}
eq_sets <- list(TD = eqs_of("TD"), BU = eqs_of("BU"))
stopifnot(SL %in% names(eq_sets$BU), !SL %in% names(eq_sets$TD))

fit_lme <- function(v, preds) {
  fx <- as.formula(paste(v, "~", if (length(preds)) paste(preds, collapse = " + ") else "1"))
  f <- do.call("lme", list(fixed = fx, random = ~ 1 | island, data = dat, method = "ML"))
  c(logLik = as.numeric(logLik(f)), k = length(fixef(f)) + 2)
}
marginal <- function(v) {
  x <- dat[[v]]
  c(logLik = sum(dnorm(x, mean(x), sd(x) * sqrt((n - 1) / n), log = TRUE)), k = 2)
}
# one row per biotic response; exogenous environmental variables are identical in both models and cancel
node_tab <- function(setup) {
  vars <- unique(c(names(eq_sets$TD), names(eq_sets$BU)))
  if (setup == "C") vars <- setdiff(vars, SL)
  do.call(rbind, lapply(vars, function(v) {
    one <- function(nm) {
      eqs <- eq_sets[[nm]]
      if (v %in% names(eqs)) {
        preds <- eqs[[v]]
        if (setup == "C") preds <- setdiff(preds, SL)
        fit_lme(v, preds)
      } else if (setup == "B") fit_lme(v, character(0)) else marginal(v)
    }
    td <- one("TD"); bu <- one("BU")
    data.frame(setup = setup, variable = v, logLik_TD = td[["logLik"]], logLik_BU = bu[["logLik"]],
               k_TD = td[["k"]], k_BU = bu[["k"]],
               dDeviance = -2 * bu[["logLik"]] + 2 * td[["logLik"]], dPenalty = (bu[["k"]] - td[["k"]]) * log(n))
  }))
}
res <- do.call(rbind, lapply(c("A", "B", "C"), node_tab))
res$dBIC_BU_minus_TD <- res$dDeviance + res$dPenalty

# control: set-up B reproduces R/20's pooled per-response table (R/20 uses the consistent rule since 2026-12-14)
node <- read.csv(file.path(out_dir, "bic_by_node_pooled.csv"))
a <- res[res$setup == "B", ]
stopifnot(max(abs(a$dBIC_BU_minus_TD - node$dBIC_BU_minus_TD[match(a$variable, node$variable)])) < 1e-4)
cat("Control: set-up B matches bic_by_node_pooled.csv\n")

write.csv(res, file.path(out_dir, "bic_sicklefin_sensitivity.csv"), row.names = FALSE)
lab <- c(A = "A as reported", B = "B sicklefin exogenous with island intercept", C = "C sicklefin node removed")
for (s in names(lab)) {
  r <- res[res$setup == s, ]
  cat(sprintf("%-45s dBIC %6.2f = fit %6.2f + penalty %5.2f | slopes+intercepts+variances TD %d, BU %d\n",
              lab[s], sum(r$dBIC_BU_minus_TD), sum(r$dDeviance), sum(r$dPenalty), sum(r$k_TD), sum(r$k_BU)))
}
num <- vapply(res, is.numeric, logical(1)); res[num] <- lapply(res[num], round, 2)
print(res[res$variable %in% c(SL, "reef_sharks", "piscivores"), ], row.names = FALSE)
cat("OK: wrote bic_sicklefin_sensitivity.csv\n")
