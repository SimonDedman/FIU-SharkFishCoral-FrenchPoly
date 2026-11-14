# 03d_BRT_guilds_reported_fit.R
# REPORTED teleost-guild BRTs (Figs. S35-S38: piscivore, planktivore, invertivore, herbivore
# biomass across all 24 reefs), refitted with one row per reef (Simon, 2026-11-13: "redo the 4
# teleost guild BRTs").
#
# R/03 fits these four models on `rbind(brt.df1, brt.df1)` (L363 onwards): each reef's row
# twice, n = 48 for 24 reefs, so copies of a reef fall in both cross-validation folds and the
# reported CV scores (0.82 to 0.999; 95 to 99.8% deviance explained) are not out-of-sample.
# Same treatment as the coral-cover models (R/03c): gbm, Gaussian, one row per reef, R/03's
# tree complexity / learning rate / bag fraction / tree count for each model, minimum node
# size 3, outputs averaged over 25 seeds, out-of-sample skill by leave-one-reef-out (10 seeds).
# Sensitivity: minimum node size 5 (10 of the doubled rows = 5 reefs) for relative influence
# and leave-one-reef-out skill.
#
#   Rscript R/03d_BRT_guilds_reported_fit.R
# Inputs:  NFF_data/ch4_reef_wide_df2.RData; R/03's "Gaussian BRT Variable contributions.csv"
#          in Results/BRT/All/<response>/<tc..lr..bf..>noRandom/ (for the comparison table)
# Outputs: Results/BRT/noRep_final_guilds/
#            relative_influence.csv (new, old, and node-size-5 values side by side),
#            partial_dependence.csv, partial_dependence_categorical.csv, thresholds.csv,
#            loo_performance.csv, FigS35..S38_<guild>_noRep.png
# Libraries: gbm, dplyr, ggplot2, cowplot, here

suppressPackageStartupMessages({
  library(gbm)
  library(dplyr)
  library(ggplot2)
  library(cowplot)
  library(here)
})

base_vars <- c("ave_temp", "ave_npp", "topo", "pop.dens", "isl_grp", "lagoon.size", "maxn_shark",
               "Relief", "chi_benthos_percent")
guild_vars <- c("log_piscivore", "log_Planktivore", "log_Invertivore", "log_Herbivore")
pretty <- c(
  ave_npp = "Net Primary Productivity", log_Invertivore = "Invertivore Biomass",
  maxn_shark = "Shark Relative Abundance", ave_temp = "Sea Surface Temperature",
  lagoon.size = "Lagoon Size", log_Planktivore = "Planktivore Biomass", isl_grp = "Island Group",
  log_piscivore = "Piscivore Biomass", log_Herbivore = "Herbivore Biomass",
  pop.dens = "Human Population Density", topo = "Island Geomorphology", Relief = "Relief",
  chi_benthos_percent = "Coral Cover (hard coral + CCA)"
)
df <- readRDS(here("NFF_data", "ch4_reef_wide_df2.RData")) |>
  mutate(log_Planktivore = log1p(biomass_g_per_m2_Planktivore),
         log_Herbivore = log1p(biomass_g_per_m2_Herbivore),
         log_Invertivore = log1p(biomass_g_per_m2_Invertivore),
         log_piscivore = log1p(biomass_g_per_m2_Piscivore)) |>
  as.data.frame()
for (v in c(base_vars, guild_vars)) if (is.character(df[[v]])) df[[v]] <- factor(df[[v]])
stopifnot(nrow(df) == 24)

MODELS <- list( # tc, lr, bf, trees from R/03's preset calls and their Report.csv; SM figure number
  log_piscivore = list(tc = 4, lr = 0.5, bf = 0.9, trees = 2000, fig = "S35", old = "tc4lr05bf09noRandom"),
  log_Planktivore = list(tc = 5, lr = 0.5, bf = 0.9, trees = 1000, fig = "S36", old = "tc5lr05bf09noRandom"),
  log_Invertivore = list(tc = 3, lr = 0.5, bf = 0.9, trees = 1500, fig = "S37", old = "tc3lr05bf09noRandom"),
  log_Herbivore = list(tc = 4, lr = 0.5, bf = 0.9, trees = 1100, fig = "S38", old = "tc4lr05bf09noRandom")
)
N_SEEDS <- 25
N_SEEDS_LOO <- 10
out_dir <- here("Results", "BRT", "noRep_final_guilds")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

fit_gbm <- function(train, resvar, expvars, m, minobs) {
  gbm::gbm.fit(x = train[, expvars], y = train[[resvar]], distribution = "gaussian", n.trees = m$trees,
               interaction.depth = m$tc, shrinkage = m$lr, bag.fraction = m$bf,
               n.minobsinnode = minobs, verbose = FALSE)
}
loo_perf <- function(resvar, expvars, m, minobs) {
  pr <- matrix(NA_real_, nrow(df), N_SEEDS_LOO)
  for (i in seq_len(nrow(df))) for (sd_ in seq_len(N_SEEDS_LOO)) {
    set.seed(1000 * sd_ + i)
    pr[i, sd_] <- predict(fit_gbm(df[-i, ], resvar, expvars, m, minobs), df[i, expvars], n.trees = m$trees)
  }
  pred <- rowMeans(pr); obs <- df[[resvar]]
  null <- vapply(seq_along(obs), function(i) mean(obs[-i]), numeric(1))
  data.frame(response = resvar, min_node_size = minobs, n_reefs = length(obs),
             loo_correlation = cor(obs, pred),
             loo_deviance_explained_pct = 100 * (1 - sum((obs - pred)^2) / sum((obs - null)^2)))
}

relinf <- list(); pdp <- list(); pdc <- list(); perf <- list()
for (rv in names(MODELS)) {
  m <- MODELS[[rv]]
  expvars <- c(base_vars, setdiff(guild_vars, rv))
  for (minobs in c(3, 5)) {
    for (sd_ in seq_len(N_SEEDS)) {
      set.seed(sd_)
      f <- fit_gbm(df, rv, expvars, m, minobs)
      ri <- summary(f, n.trees = m$trees, plotit = FALSE)
      relinf[[length(relinf) + 1]] <- data.frame(response = rv, min_node_size = minobs, seed = sd_, var = ri$var, rel.inf = ri$rel.inf)
      if (minobs == 3) for (v in expvars) {
        g <- plot(f, i.var = v, n.trees = m$trees, return.grid = TRUE, continuous.resolution = 100)
        if (is.numeric(df[[v]])) {
          pdp[[length(pdp) + 1]] <- data.frame(response = rv, seed = sd_, var = v, x = g[[1]], y = g$y)
        } else {
          pdc[[length(pdc) + 1]] <- data.frame(response = rv, seed = sd_, var = v, level = as.character(g[[1]]), y = g$y)
        }
      }
    }
    perf[[length(perf) + 1]] <- loo_perf(rv, expvars, m, minobs)
  }
  cat(rv, ": fits done\n")
}
ri_all <- bind_rows(relinf) |> group_by(response, min_node_size, var) |>
  summarise(rel.inf = mean(rel.inf), .groups = "drop")
old <- bind_rows(lapply(names(MODELS), function(rv) {
  o <- read.csv(here("Results", "BRT", "All", rv, MODELS[[rv]]$old, "Gaussian BRT Variable contributions.csv"))
  data.frame(response = rv, var = o$var, rel.inf_R03_doubled = o$rel.inf)
}))
ri <- ri_all |> filter(min_node_size == 3) |> select(response, var, rel.inf) |>
  left_join(ri_all |> filter(min_node_size == 5) |> select(response, var, rel.inf_node5 = rel.inf), by = c("response", "var")) |>
  left_join(old, by = c("response", "var")) |> arrange(response, desc(rel.inf))
pd <- bind_rows(pdp) |> group_by(response, var, x) |> summarise(lo = min(y), hi = max(y), y = mean(y), .groups = "drop") |>
  group_by(response, var) |> mutate(centre = mean(y), ycentred = y - centre, lo = lo - centre, hi = hi - centre) |>
  ungroup() |> select(-centre)
pdcat <- bind_rows(pdc) |> group_by(response, var, level) |> summarise(y = mean(y), .groups = "drop") |>
  group_by(response, var) |> mutate(ycentred = y - mean(y)) |> ungroup()
perf <- bind_rows(perf)
thr <- pd |> group_by(response, var) |> arrange(x, .by_group = TRUE) |>
  summarise(slope = unname(coef(lm(ycentred ~ x))[2]), range = max(ycentred) - min(ycentred),
            crossings = {
              i <- which(diff(ycentred < 0) != 0)
              paste(sprintf("%.4g %s", x[i] + (0 - ycentred[i]) * (x[i + 1] - x[i]) / (ycentred[i + 1] - ycentred[i]),
                            ifelse(ycentred[i + 1] > 0, "neg->pos", "pos->neg")), collapse = "; ")
            }, .groups = "drop") |>
  mutate(sign = ifelse(slope > 0, "+", "-")) |>
  left_join(ri |> select(response, var, rel.inf), by = c("response", "var")) |> arrange(response, desc(rel.inf))

write.csv(ri, file.path(out_dir, "relative_influence.csv"), row.names = FALSE)
write.csv(pd, file.path(out_dir, "partial_dependence.csv"), row.names = FALSE)
write.csv(pdcat, file.path(out_dir, "partial_dependence_categorical.csv"), row.names = FALSE)
write.csv(thr, file.path(out_dir, "thresholds.csv"), row.names = FALSE)
write.csv(perf, file.path(out_dir, "loo_performance.csv"), row.names = FALSE)
options(width = 200)
print(as.data.frame(perf), digits = 3)
print(as.data.frame(ri |> group_by(response) |> slice_max(rel.inf, n = 6)), digits = 3)
print(as.data.frame(thr |> group_by(response) |> slice_max(rel.inf, n = 4)), digits = 3)

# Figures: relative influence bars + partial dependence of the four most influential predictors ####
CHANCE <- 100 / 12
for (rv in names(MODELS)) {
  d <- ri |> filter(response == rv) |> arrange(rel.inf) |> mutate(label = factor(pretty[var], levels = pretty[var]))
  bars <- ggplot(d, aes(rel.inf, label)) +
    geom_col(fill = "#3A5FCD", width = 0.85) +
    geom_vline(xintercept = CHANCE, colour = "#E69F00", linetype = "dotdash", linewidth = 0.9) +
    geom_text(aes(label = sprintf("%.1f", rel.inf)), hjust = -0.1, size = 2.8) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(title = paste0("A   Relative influence on ", tolower(pretty[[rv]])), x = "Relative influence (%)", y = NULL) +
    theme_minimal(base_size = 9) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(colour = "grey75", linetype = 3),
          plot.title = element_text(size = 9, face = "bold"))
  top <- ri |> filter(response == rv) |> slice_max(rel.inf, n = 4) |> pull(var)
  panels <- lapply(seq_along(top), function(k) {
    v <- top[k]
    ttl <- sprintf("%s   %s (%.1f%%)", LETTERS[k + 1], pretty[[v]], d$rel.inf[d$var == v])
    if (is.numeric(df[[v]])) {
      ggplot(filter(pd, response == rv, var == v), aes(x, ycentred)) +
        geom_hline(yintercept = 0, linetype = 2, colour = "grey50") +
        geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") + geom_line(linewidth = 0.8) +
        geom_rug(data = data.frame(x = df[[v]]), aes(x = x), inherit.aes = FALSE, sides = "b", colour = "grey30") +
        labs(title = ttl, x = pretty[[v]], y = "Marginal effect") +
        theme_classic(base_size = 9) + theme(plot.title = element_text(size = 9, face = "bold"))
    } else {
      ggplot(filter(pdcat, response == rv, var == v), aes(reorder(level, -ycentred), ycentred)) +
        geom_hline(yintercept = 0, linetype = 2, colour = "grey50") + geom_col(fill = "grey40", width = 0.6) +
        labs(title = ttl, x = NULL, y = "Marginal effect") +
        theme_classic(base_size = 9) +
        theme(plot.title = element_text(size = 9, face = "bold"), axis.text.x = element_text(angle = 20, hjust = 1))
    }
  })
  g <- cowplot::plot_grid(bars, cowplot::plot_grid(plotlist = panels, ncol = 2), ncol = 1, rel_heights = c(1, 1.6))
  f <- file.path(out_dir, sprintf("Fig%s_%s_noRep.png", MODELS[[rv]]$fig, rv))
  ggsave(f, g, width = 7, height = 8, dpi = 300, bg = "white")
  cat("WROTE", f, "| panels B-E:", paste(top, collapse = ", "), "\n")
}
cat("DONE 03d\n")
