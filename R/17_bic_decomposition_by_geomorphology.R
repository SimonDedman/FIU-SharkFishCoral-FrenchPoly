# 17_bic_decomposition_by_geomorphology.R
# How much of the pooled TD-vs-BU generalised log-likelihood gap (05b, Shipley &
# Douma 2020) comes from atoll islands and how much from high islands?
#
# The subset refits in loglik_bic_comparison.csv cannot answer this: they have
# their own coefficients and penalty. The POOLED fits can: with an island random
# intercept the ML log-likelihood is a sum of independent per-island terms
# (each island's reefs are jointly normal, covariance sigma^2 I + tau^2 J), and
# geomorphology is an island-level property, so the per-island terms sum exactly
# into an atoll share and a high-island share. The BIC penalty difference is one
# constant on top and belongs to neither group.
#
#   Rscript R/17_bic_decomposition_by_geomorphology.R [--variant=revised2_islandRE]
#
# Reads  Results/SEM/variants/<variant>/{sem_data_standardised,equations_TD,equations_BU,loglik_bic_comparison}.csv
# Writes Results/SEM/variants/<variant>/bic_decomposition_by_island.csv
#        Results/SEM/variants/<variant>/bic_decomposition_by_geomorphology.csv
# Control: the per-island terms must sum to the logLik 05b saved, per scenario.

suppressPackageStartupMessages({
  library(nlme)
  library(here)
})

cli_args <- commandArgs(trailingOnly = TRUE)
variant <- sub("^--variant=", "", grep("^--variant=", cli_args, value = TRUE))
if (!length(variant)) variant <- "revised2_islandRE"
stopifnot(grepl("_islandRE$", variant)) # the per-island decomposition assumes the island RE
out_dir <- here("Results", "SEM", "variants", variant)

dat <- read.csv(file.path(out_dir, "sem_data_standardised.csv"), stringsAsFactors = FALSE)
dat$island <- factor(dat$island)
dat$island_geomorphology <- factor(dat$island_geomorphology)
stopifnot(nrow(dat) == 24, nlevels(dat$island) == 12)
saved <- read.csv(file.path(out_dir, "loglik_bic_comparison.csv"))
saved <- saved[saved$subset == "pooled", ]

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
islands <- levels(dat$island)

# log density of one island's reefs under the fitted ML lme (marginal over the island intercept)
island_ll_lme <- function(f, y, data) {
  X <- model.matrix(formula(f), data)
  mu <- as.numeric(X %*% fixef(f))
  s2 <- f$sigma^2
  t2 <- as.numeric(VarCorr(f)["(Intercept)", "Variance"])
  vapply(islands, function(isl) {
    i <- which(data$island == isl)
    V <- diag(s2, length(i)) + t2
    r <- data[[y]][i] - mu[i]
    -0.5 * (length(i) * log(2 * pi) + as.numeric(determinant(V)$modulus) + sum(r * solve(V, r)))
  }, numeric(1))
}

per_island <- function(eqs) {
  ll <- setNames(numeric(length(islands)), islands)
  k <- 0
  for (y in names(eqs)) {
    f <- do.call("lme", list(fixed = as.formula(paste(y, "~", paste(eqs[[y]], collapse = " + "))),
                             random = ~ 1 | island, data = dat, method = "ML"))
    part <- island_ll_lme(f, y, dat)
    stopifnot(abs(sum(part) - as.numeric(logLik(f))) < 1e-6) # per-equation control
    ll <- ll + part
    k <- k + length(fixef(f)) + 2
  }
  for (v in setdiff(union_vars, names(eqs))) { # exogenous in both models: marginal normal, as in 05b
    x <- dat[[v]]
    d <- dnorm(x, mean(x), sd(x) * sqrt((length(x) - 1) / length(x)), log = TRUE)
    ll <- ll + tapply(d, dat$island, sum)[islands]
    k <- k + 2
  }
  list(ll = ll, k = k)
}

res <- lapply(eq_sets, per_island)
for (nm in names(res)) { # whole-model control against what 05b saved
  s <- saved[saved$scenario == nm, ]
  cat(sprintf("%s: sum of island terms %.6f, 05b saved %.6f, k %d vs %d\n",
              nm, sum(res[[nm]]$ll), s$logLik, res[[nm]]$k, s$k))
  stopifnot(abs(sum(res[[nm]]$ll) - s$logLik) < 1e-4, res[[nm]]$k == s$k)
}

geo <- tapply(as.character(dat$geomorphology), dat$island, unique)[islands]
by_island <- data.frame(
  island = islands, geomorphology = as.character(geo),
  n_reefs = as.integer(table(dat$island)[islands]),
  logLik_TD = res$TD$ll, logLik_BU = res$BU$ll, row.names = NULL
)
by_island$dDeviance_BU_minus_TD <- -2 * (by_island$logLik_BU - by_island$logLik_TD) # > 0 favours TD
by_island <- by_island[order(by_island$geomorphology, -by_island$dDeviance_BU_minus_TD), ]

penalty <- (res$BU$k - res$TD$k) * log(nrow(dat))
total_dev <- sum(by_island$dDeviance_BU_minus_TD)
by_geo <- aggregate(cbind(n_reefs, dDeviance_BU_minus_TD) ~ geomorphology, by_island, sum)
by_geo$n_islands <- as.integer(table(by_island$geomorphology)[by_geo$geomorphology])
by_geo$share_of_deviance_gap <- by_geo$dDeviance_BU_minus_TD / total_dev
by_geo$per_reef <- by_geo$dDeviance_BU_minus_TD / by_geo$n_reefs
by_geo <- rbind(by_geo, data.frame(geomorphology = "penalty (k difference x ln n)", n_reefs = NA,
                                   dDeviance_BU_minus_TD = penalty, n_islands = NA,
                                   share_of_deviance_gap = NA, per_reef = NA))
stopifnot(abs(total_dev + penalty - saved$dBIC_vs_best[saved$scenario == "BU"]) < 1e-4)

write.csv(by_island, file.path(out_dir, "bic_decomposition_by_island.csv"), row.names = FALSE)
write.csv(by_geo, file.path(out_dir, "bic_decomposition_by_geomorphology.csv"), row.names = FALSE)
print(by_island, row.names = FALSE, digits = 4)
print(by_geo, row.names = FALSE, digits = 4)
cat(sprintf("dBIC = %.2f deviance gap + %.2f penalty = %.2f\n", total_dev, penalty, total_dev + penalty))
