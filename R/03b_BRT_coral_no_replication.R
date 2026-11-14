# 03b_BRT_coral_no_replication.R
# Coral-cover BRTs refitted WITHOUT the row replication of R/03 (Simon, 2026-11-13).
#
# R/03 fits the atoll and high-island coral-cover models on `rbind(df, df, df)` (L219, L281):
# each reef's row three times, n = 39 for 13 atoll reefs and 33 for 11 high-island reefs. gbm
# refuses to run on fewer rows because it needs nTrain x bag.fraction > 2 x n.minobsinnode + 1,
# and gbm.auto's gbm.step.sd leaves n.minobsinnode at gbm's default of 10 (so > 21 rows in the
# bag). The copies put the same reef in both training and testing folds, so R/03's CV scores
# are not out-of-sample.
#
# This script:
#   A  runs R/03's preset call on the un-replicated data as it stands, and records the error;
#   B  tries gbm.auto with n.minobsinnode = 3 (the like-for-like value: 10 of the tripled rows
#      = 3.3 reefs) and leave-one-reef-out folds, by patching gbm.step.sd for this session
#      only; same tc, lr, bf as R/03. MEASURED 2026-11-13: gbm.step selects no model on either
#      data set (CV deviance stops improving after a few hundred trees);
#   C  measures out-of-sample performance directly: leave-one-reef-out predictions from
#      gbm::gbm (same settings), pooled over reefs, at several tree counts up to R/03's 10050.
#      Also done for R/03's tripled specification with all three copies of the held-out reef
#      removed, to show what the replicated model achieves on a reef it has not seen;
#   D  describes the un-replicated fit in-sample at R/03's tree count: relative influence and
#      partial dependence, averaged over 25 seeds.
#
#   Rscript R/03b_BRT_coral_no_replication.R
# Inputs:  NFF_data/ch4_{atoll,island}_reef_wide_df2.RData
# Outputs: Results/BRT/noRep_comparison/{literal_rerun.txt, loo_predictions.csv,
#            loo_performance.csv, relinf_seeds.csv, partial_dependence_noRep.csv}
#          (Results/BRT/{Atolls,HighIslands}_noRep/ holds whatever gbm.auto wrote before stopping)
# R/03's own outputs (Results/BRT/{Atolls,HighIslands}/) are not touched.
# Libraries: gbm.auto, gbm, dplyr, here

suppressPackageStartupMessages({
  library(gbm.auto)
  library(gbm)
  library(dplyr)
  library(here)
})

expvars <- c("ave_temp", "ave_npp", "topo", "pop.dens", "isl_grp", "lagoon.size", "maxn_shark",
             "Relief", "log_Planktivore", "log_Herbivore", "log_Invertivore", "log_piscivore")
resvar <- "chi_benthos_percent"
prep <- function(file) {
  readRDS(here("NFF_data", file)) |>
    mutate(log_Planktivore = log1p(biomass_g_per_m2_Planktivore),
           log_Herbivore = log1p(biomass_g_per_m2_Herbivore),
           log_Invertivore = log1p(biomass_g_per_m2_Invertivore),
           log_piscivore = log1p(biomass_g_per_m2_Piscivore)) |>
    as.data.frame()
}
SETS <- list( # tc, lr, bf as in R/03's "preset hyperparameters" calls
  Atolls = list(df = prep("ch4_atoll_reef_wide_df2.RData"), tc = 1, lr = 0.005, bf = 0.75),
  HighIslands = list(df = prep("ch4_island_reef_wide_df2.RData"), tc = 12, lr = 0.005, bf = 0.75)
)
stopifnot(nrow(SETS$Atolls$df) == 13, nrow(SETS$HighIslands$df) == 11)
MINOBS <- 3
cmp_dir <- here("Results", "BRT", "noRep_comparison")
dir.create(cmp_dir, showWarnings = FALSE, recursive = TRUE)
png_type <- if (Sys.info()["sysname"] == "Darwin") "quartz" else "cairo-png"

# A: the literal re-run ####
lit <- file.path(cmp_dir, "literal_rerun.txt")
cat("R/03 preset call on un-replicated data (tmp <- df), gbm.auto", as.character(packageVersion("gbm.auto")), "\n", file = lit)
for (nm in names(SETS)) {
  s <- SETS[[nm]]
  lit_dir <- file.path(tempdir(), paste0("literal_", nm))
  dir.create(lit_dir, showWarnings = FALSE)
  msg <- tryCatch({
    set.seed(123)
    gbm.auto(samples = s$df, expvar = expvars, resvar = resvar, n.trees = 150, simp = FALSE,
             tc = s$tc, lr = s$lr, bf = s$bf, smooth = TRUE,
             savedir = lit_dir, savegbm = FALSE,
             alerts = FALSE, pngtype = png_type)
    "RAN WITHOUT ERROR"
  }, error = function(e) paste("ERROR:", conditionMessage(e)))
  cat(nm, "n =", nrow(s$df), ":", msg, "\n", file = lit, append = TRUE)
  cat("A", nm, ":", msg, "\n")
}
graphics.off()

# B: gbm.auto with n.minobsinnode = MINOBS and leave-one-out folds ####
patch_strings <- function(e, from, to, counter) {
  if (is.character(e)) {
    hit <- grepl(from, e, fixed = TRUE)
    counter$n <- counter$n + sum(hit)
    return(gsub(from, to, e, fixed = TRUE))
  }
  if (is.call(e) || is.pairlist(e) || is.expression(e)) {
    for (i in seq_along(e)) {
      ei <- e[[i]]
      if (missing(ei) || is.null(ei)) next
      e[[i]] <- patch_strings(ei, from, to, counter)
    }
  }
  e
}
orig_step <- gbm.auto:::gbm.step.sd
patched_step <- function(n_folds) {
  f <- orig_step
  counter <- new.env(); counter$n <- 0
  body(f) <- patch_strings(body(f), "bag.fraction = bag.fraction,",
                           sprintf("bag.fraction = bag.fraction, n.minobsinnode = %d,", MINOBS), counter)
  stopifnot(counter$n >= 4) # two CV-fold calls and two full-model calls (with / without offset)
  formals(f)$n.folds <- n_folds
  f
}
for (nm in names(SETS)) {
  s <- SETS[[nm]]
  assignInNamespace("gbm.step.sd", patched_step(nrow(s$df)), ns = "gbm.auto")
  dir.create(here("Results", "BRT", paste0(nm, "_noRep")), showWarnings = FALSE) # gbm.auto setwd()s into it
  msg <- tryCatch({
    set.seed(123)
    gbm.auto(samples = s$df, expvar = expvars, resvar = resvar, n.trees = 150, simp = FALSE,
             tc = s$tc, lr = s$lr, bf = s$bf, smooth = TRUE,
             savedir = here("Results", "BRT", paste0(nm, "_noRep")), savegbm = FALSE,
             alerts = FALSE, pngtype = png_type)
    "gbm.auto selected a model"
  }, error = function(e) paste("NO MODEL SELECTED:", conditionMessage(e),
                               "(see the run log: gbm.step's CV deviance stops improving after a few hundred trees)"))
  graphics.off()
  cat(nm, "n =", nrow(s$df), ", n.minobsinnode =", MINOBS, ", leave-one-reef-out folds:", msg, "\n", file = lit, append = TRUE)
  cat("B", nm, ":", msg, "\n")
}
assignInNamespace("gbm.step.sd", orig_step, ns = "gbm.auto")
setwd(here())

# C: leave-one-reef-out predictions, pooled; D: in-sample description without replication ####
TREES_R03 <- 10050 # both R/03 models ran to gbm.step's cap (Report.csv "trees: 10050")
TREE_GRID <- c(150, 300, 1000, 3000, TREES_R03)
fit_gbm <- function(train, s, n_trees, minobs) {
  gbm::gbm.fit(x = train[, expvars], y = train[[resvar]], distribution = "gaussian", n.trees = n_trees,
               interaction.depth = s$tc, shrinkage = s$lr, bag.fraction = s$bf,
               n.minobsinnode = minobs, verbose = FALSE)
}
loo <- list(); relinf <- list(); pdp <- list()
for (nm in names(SETS)) {
  s <- SETS[[nm]]
  df <- s$df
  for (v in expvars) if (is.character(df[[v]])) df[[v]] <- factor(df[[v]])
  specs <- list(noRep = list(reps = 1, minobs = MINOBS), tripled_as_R03 = list(reps = 3, minobs = 10))
  for (sp in names(specs)) {
    z <- specs[[sp]]
    for (i in seq_len(nrow(df))) {
      train <- df[-i, ][rep(seq_len(nrow(df) - 1), z$reps), ] # held-out reef absent from training, all copies
      set.seed(1000 + i)
      m <- fit_gbm(train, s, TREES_R03, z$minobs)
      for (nt in TREE_GRID) {
        loo[[length(loo) + 1]] <- data.frame(
          geomorphology = nm, spec = sp, trees = nt, reef = df$reef_name[i], observed = df[[resvar]][i],
          predicted = predict(m, df[i, expvars], n.trees = nt), null_prediction = mean(train[[resvar]]))
      }
    }
  }
  # D: all reefs, no replication, R/03's tree count: relative influence and partial dependence, 25 seeds
  num_vars <- expvars[vapply(df[, expvars], is.numeric, logical(1))]
  for (sd_ in 1:25) {
    set.seed(sd_)
    m <- fit_gbm(df, s, TREES_R03, MINOBS)
    ri <- summary(m, n.trees = TREES_R03, plotit = FALSE)
    relinf[[length(relinf) + 1]] <- data.frame(geomorphology = nm, seed = sd_, var = ri$var, rel.inf = ri$rel.inf)
    for (v in num_vars) {
      g <- plot(m, i.var = v, n.trees = TREES_R03, return.grid = TRUE, continuous.resolution = 100)
      pdp[[length(pdp) + 1]] <- data.frame(geomorphology = nm, seed = sd_, var = v, x = g[[1]], y = g$y)
    }
  }
}
loo <- bind_rows(loo)
perf <- loo |> group_by(geomorphology, spec, trees) |>
  summarise(n_reefs = n(),
            loo_correlation = cor(observed, predicted),
            # against predicting each held-out reef with the mean of the other reefs
            loo_deviance_explained_pct = 100 * (1 - sum((observed - predicted)^2) / sum((observed - null_prediction)^2)),
            loo_rmse = sqrt(mean((observed - predicted)^2)), null_rmse = sqrt(mean((observed - null_prediction)^2)),
            .groups = "drop")
write.csv(loo, file.path(cmp_dir, "loo_predictions.csv"), row.names = FALSE)
write.csv(perf, file.path(cmp_dir, "loo_performance.csv"), row.names = FALSE)
relinf <- bind_rows(relinf)
write.csv(relinf, file.path(cmp_dir, "relinf_seeds.csv"), row.names = FALSE)
pdp_mean <- bind_rows(pdp) |> group_by(geomorphology, var, x) |> summarise(y = mean(y), .groups = "drop") |>
  group_by(geomorphology, var) |> mutate(ycentred = y - mean(y)) |> ungroup()
write.csv(pdp_mean, file.path(cmp_dir, "partial_dependence_noRep.csv"), row.names = FALSE)
print(as.data.frame(perf), digits = 3)
print(as.data.frame(relinf |> group_by(geomorphology, var) |>
                      summarise(mean = mean(rel.inf), min = min(rel.inf), max = max(rel.inf), .groups = "drop") |>
                      arrange(geomorphology, desc(mean))), digits = 3)
cat("DONE 03b\n")
