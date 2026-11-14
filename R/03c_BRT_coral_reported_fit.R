# 03c_BRT_coral_reported_fit.R
# REPORTED coral-cover BRTs (Simon, 2026-11-13: "keep the BRTs as exploratory description: refit
# without replication at node size 3, report influence and partial dependence, drop the CV
# claims, and state the leave-one-reef-out skill").
#
# Replaces R/03's atoll and high-island coral-cover fits, which entered each reef's row three
# times (R/03 L219, L281). Diagnosis and the comparison with those fits: R/03b.
#
# Model: gbm, Gaussian, one row per reef (13 atoll reefs, 11 high-island reefs), same tree
#   complexity / learning rate / bag fraction as R/03 (atolls 1 / 0.005 / 0.75; high islands
#   12 / 0.005 / 0.75), minimum node size 3 (gbm's default of 10 cannot run on 11 or 13 rows;
#   3 is the like-for-like value for R/03's tripled rows), 10,050 trees (the count both R/03
#   models ran to). Tree count is fixed, not chosen by cross-validation: with one row per reef
#   gbm.step's cross-validation selects no model (R/03b stage B).
# Outputs are averaged over 25 seeds (bagging makes single fits vary).
# Out-of-sample skill: each reef predicted by a model fitted to the other reefs (10 seeds,
#   averaged), pooled over reefs; deviance explained is against predicting the held-out reef
#   with the mean of the others.
#
#   Rscript R/03c_BRT_coral_reported_fit.R
# Inputs:  NFF_data/ch4_{atoll,island}_reef_wide_df2.RData, figures/{HI,Atoll}-icon.png
# Outputs: Results/BRT/noRep_final/
#            relative_influence.csv, partial_dependence.csv, partial_dependence_categorical.csv,
#            thresholds.csv, loo_predictions.csv, loo_performance.csv,
#            FigS39_atolls_partial_dependence.png, FigS40_highislands_partial_dependence.png,
#            Fig1_BRT_relative_influence_noRep.png (also copied to figures/main/)
# Libraries: gbm, dplyr, tidyr, ggplot2, cowplot, gridExtra, png, here

suppressPackageStartupMessages({
  library(gbm)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(cowplot)
  library(here)
})

expvars <- c("ave_temp", "ave_npp", "topo", "pop.dens", "isl_grp", "lagoon.size", "maxn_shark",
             "Relief", "log_Planktivore", "log_Herbivore", "log_Invertivore", "log_piscivore")
resvar <- "chi_benthos_percent"
pretty <- c( # Fig. 1 labels, as in the submitted figure
  ave_npp = "Net Primary Productivity", log_Invertivore = "Invertivore Biomass",
  maxn_shark = "Shark Relative Abundance", ave_temp = "Sea Surface Temperature",
  lagoon.size = "Lagoon Size", log_Planktivore = "Planktivore Biomass", isl_grp = "Island Group",
  log_piscivore = "Piscivore Biomass", log_Herbivore = "Herbivore Biomass",
  pop.dens = "Human Population Density", topo = "Island Geomorphology", Relief = "Relief"
)
axis_lab <- c(
  ave_npp = "Net primary productivity (mg C m⁻² day⁻¹)", log_Invertivore = "Invertivore biomass, log(g/m² + 1)",
  maxn_shark = "Shark relative abundance (MaxN)", ave_temp = "Sea surface temperature (°C)",
  lagoon.size = "Lagoon size (km²)", log_Planktivore = "Planktivore biomass, log(g/m² + 1)",
  log_piscivore = "Piscivore biomass, log(g/m² + 1)", log_Herbivore = "Herbivore biomass, log(g/m² + 1)",
  pop.dens = "Human population density (people/km²)", Relief = "Relief (0–5)"
)
stopifnot(setequal(names(pretty), expvars))
prep <- function(file) {
  d <- readRDS(here("NFF_data", file)) |>
    mutate(log_Planktivore = log1p(biomass_g_per_m2_Planktivore),
           log_Herbivore = log1p(biomass_g_per_m2_Herbivore),
           log_Invertivore = log1p(biomass_g_per_m2_Invertivore),
           log_piscivore = log1p(biomass_g_per_m2_Piscivore)) |>
    as.data.frame()
  for (v in expvars) if (is.character(d[[v]])) d[[v]] <- factor(d[[v]])
  d
}
SETS <- list( # high islands first: Fig. 1 panel order
  HighIslands = list(df = prep("ch4_island_reef_wide_df2.RData"), tc = 12, lr = 0.005, bf = 0.75,
                     title = "High Islands", icon = here("figures", "HI-icon.png")),
  Atolls = list(df = prep("ch4_atoll_reef_wide_df2.RData"), tc = 1, lr = 0.005, bf = 0.75,
                title = "Atolls", icon = here("figures", "Atoll-icon.png"))
)
stopifnot(nrow(SETS$Atolls$df) == 13, nrow(SETS$HighIslands$df) == 11)
MINOBS <- 3
TREES <- 10050
N_SEEDS <- 25
N_SEEDS_LOO <- 10
CHANCE <- 100 / length(expvars)
out_dir <- here("Results", "BRT", "noRep_final")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

fit_gbm <- function(train, s) {
  gbm::gbm.fit(x = train[, expvars], y = train[[resvar]], distribution = "gaussian", n.trees = TREES,
               interaction.depth = s$tc, shrinkage = s$lr, bag.fraction = s$bf,
               n.minobsinnode = MINOBS, verbose = FALSE)
}

# Fits ####
relinf <- list(); pdp <- list(); pdc <- list(); loo <- list()
for (nm in names(SETS)) {
  s <- SETS[[nm]]; df <- s$df
  num_vars <- expvars[vapply(df[, expvars], is.numeric, logical(1))]
  for (sd_ in seq_len(N_SEEDS)) {
    set.seed(sd_)
    m <- fit_gbm(df, s)
    ri <- summary(m, n.trees = TREES, plotit = FALSE)
    relinf[[length(relinf) + 1]] <- data.frame(geomorphology = nm, seed = sd_, var = ri$var, rel.inf = ri$rel.inf)
    for (v in expvars) {
      g <- plot(m, i.var = v, n.trees = TREES, return.grid = TRUE, continuous.resolution = 100)
      if (v %in% num_vars) {
        pdp[[length(pdp) + 1]] <- data.frame(geomorphology = nm, seed = sd_, var = v, x = g[[1]], y = g$y)
      } else {
        pdc[[length(pdc) + 1]] <- data.frame(geomorphology = nm, seed = sd_, var = v, level = as.character(g[[1]]), y = g$y)
      }
    }
  }
  for (i in seq_len(nrow(df))) for (sd_ in seq_len(N_SEEDS_LOO)) {
    set.seed(1000 * sd_ + i)
    m <- fit_gbm(df[-i, ], s)
    loo[[length(loo) + 1]] <- data.frame(geomorphology = nm, seed = sd_, reef = df$reef_name[i],
                                         observed = df[[resvar]][i],
                                         predicted = predict(m, df[i, expvars], n.trees = TREES),
                                         null_prediction = mean(df[[resvar]][-i]))
  }
  cat(nm, ": fits done\n")
}
relinf <- bind_rows(relinf) |> group_by(geomorphology, var) |>
  summarise(min = min(rel.inf), max = max(rel.inf), rel.inf = mean(rel.inf), .groups = "drop")
relinf <- bind_rows(relinf) # keep as data frame
ri_raw <- relinf
pd <- bind_rows(pdp) |> group_by(geomorphology, var, x) |>
  summarise(lo = min(y), hi = max(y), y = mean(y), .groups = "drop") |>
  group_by(geomorphology, var) |> mutate(centre = mean(y), ycentred = y - centre, lo = lo - centre, hi = hi - centre) |>
  ungroup() |> select(-centre)
pdcat <- bind_rows(pdc) |> group_by(geomorphology, var, level) |> summarise(y = mean(y), .groups = "drop") |>
  group_by(geomorphology, var) |> mutate(ycentred = y - mean(y)) |> ungroup()
loo <- bind_rows(loo) |> group_by(geomorphology, reef) |>
  summarise(observed = first(observed), predicted = mean(predicted), null_prediction = first(null_prediction), .groups = "drop")
perf <- loo |> group_by(geomorphology) |>
  summarise(n_reefs = n(), loo_correlation = cor(observed, predicted),
            loo_deviance_explained_pct = 100 * (1 - sum((observed - predicted)^2) / sum((observed - null_prediction)^2)),
            loo_rmse = sqrt(mean((observed - predicted)^2)), null_rmse = sqrt(mean((observed - null_prediction)^2)),
            .groups = "drop")

# Thresholds and overall direction of each numeric relationship ####
thr <- pd |> group_by(geomorphology, var) |> arrange(x, .by_group = TRUE) |>
  summarise(
    slope = unname(coef(lm(ycentred ~ x))[2]),
    end_minus_start = last(ycentred) - first(ycentred),
    range = max(ycentred) - min(ycentred),
    x_at_max = x[which.max(ycentred)],
    crossings = {
      i <- which(diff(ycentred < 0) != 0)
      paste(sprintf("%.4g %s", x[i] + (0 - ycentred[i]) * (x[i + 1] - x[i]) / (ycentred[i + 1] - ycentred[i]),
                    ifelse(ycentred[i + 1] > 0, "neg->pos", "pos->neg")), collapse = "; ")
    }, .groups = "drop") |>
  mutate(sign = ifelse(slope > 0, "+", "−"),
         sign_agrees_with_ends = sign(slope) == sign(end_minus_start)) |>
  left_join(relinf |> select(geomorphology, var, rel.inf), by = c("geomorphology", "var")) |>
  arrange(geomorphology, desc(rel.inf))

write.csv(relinf |> arrange(geomorphology, desc(rel.inf)), file.path(out_dir, "relative_influence.csv"), row.names = FALSE)
write.csv(pd, file.path(out_dir, "partial_dependence.csv"), row.names = FALSE)
write.csv(pdcat, file.path(out_dir, "partial_dependence_categorical.csv"), row.names = FALSE)
write.csv(thr, file.path(out_dir, "thresholds.csv"), row.names = FALSE)
write.csv(loo, file.path(out_dir, "loo_predictions.csv"), row.names = FALSE)
write.csv(perf, file.path(out_dir, "loo_performance.csv"), row.names = FALSE)
options(width = 200)
print(as.data.frame(perf), digits = 3)
print(as.data.frame(thr), digits = 3)
print(as.data.frame(pdcat), digits = 3)

# Partial dependence figures (Figs. S39 atolls, S40 high islands) ####
pd_figure <- function(nm, vars, cat_var = NULL, file) {
  s <- SETS[[nm]]; df <- s$df
  ri <- relinf |> filter(geomorphology == nm)
  panels <- list()
  for (k in seq_along(vars)) {
    v <- vars[k]
    d <- pd |> filter(geomorphology == nm, var == v)
    panels[[k]] <- ggplot(d, aes(x, ycentred)) +
      geom_hline(yintercept = 0, linetype = 2, colour = "grey50") +
      geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") +
      geom_line(linewidth = 0.8) +
      geom_rug(data = data.frame(x = df[[v]]), aes(x = x), inherit.aes = FALSE, sides = "b", colour = "grey30") +
      labs(title = sprintf("%s   %s (%.1f%%)", LETTERS[k], pretty[[v]], ri$rel.inf[ri$var == v]),
           x = axis_lab[[v]], y = "Marginal effect") +
      theme_classic(base_size = 9) + theme(plot.title = element_text(size = 9, face = "bold"))
  }
  if (!is.null(cat_var)) {
    d <- pdcat |> filter(geomorphology == nm, var == cat_var)
    k <- length(panels) + 1
    panels[[k]] <- ggplot(d, aes(reorder(level, -ycentred), ycentred)) +
      geom_hline(yintercept = 0, linetype = 2, colour = "grey50") + geom_col(fill = "grey40", width = 0.6) +
      labs(title = sprintf("%s   %s (%.1f%%)", LETTERS[k], pretty[[cat_var]], ri$rel.inf[ri$var == cat_var]),
           x = NULL, y = "Marginal effect") +
      theme_classic(base_size = 9) + theme(plot.title = element_text(size = 9, face = "bold"))
  }
  g <- cowplot::plot_grid(plotlist = panels, ncol = 2)
  ggsave(file, g, width = 7, height = 2.4 * ceiling(length(panels) / 2), dpi = 300, bg = "white")
  cat("WROTE", file, "\n")
}
top_numeric <- function(nm, n) thr |> filter(geomorphology == nm) |> slice_max(rel.inf, n = n) |> pull(var)
at_vars <- top_numeric("Atolls", 8)       # the submitted Fig. S39 showed eight numeric predictors
hi_vars <- top_numeric("HighIslands", 6)  # the submitted Fig. S40 showed six, plus island group
pd_figure("Atolls", at_vars, NULL, file.path(out_dir, "FigS39_atolls_partial_dependence.png"))
pd_figure("HighIslands", hi_vars, "isl_grp", file.path(out_dir, "FigS40_highislands_partial_dependence.png"))
cat("Fig. S39 panels:", paste(LETTERS[seq_along(at_vars)], at_vars, collapse = ", "), "\n")
cat("Fig. S40 panels:", paste(LETTERS[seq_along(hi_vars)], hi_vars, collapse = ", "), ", G isl_grp\n")

# Fig. 1 composite ####
# Rebuilt from the submitted figure (figures/main/fig1_BRT_relative_influence_HI-A-flip_icons.png;
# no script for it survives): bars, chance line, +/- for the overall direction of each numeric
# relationship (sign of the least-squares slope of the partial dependence curve; shown where the
# bar is wide enough, relative influence >= 2.5%), geomorphology pictogram, and a model box.
fig1_panel <- function(nm, tag) {
  s <- SETS[[nm]]
  d <- relinf |> filter(geomorphology == nm) |> arrange(rel.inf) |>
    mutate(label = factor(pretty[var], levels = pretty[var])) |>
    left_join(thr |> filter(geomorphology == nm) |> select(var, sign), by = "var")
  xmax <- max(d$rel.inf)
  p <- ggplot(d, aes(rel.inf, label)) +
    geom_col(fill = "#3A5FCD", width = 0.9) +
    geom_vline(xintercept = CHANCE, colour = "#E69F00", linetype = "dotdash", linewidth = 1.1) +
    geom_text(aes(label = sprintf("%.1f", rel.inf)), hjust = -0.08, size = 3.1) +
    geom_text(data = filter(d, !is.na(sign), rel.inf >= 2.5), aes(x = xmax * 0.012, label = sign),
              colour = "white", fontface = "bold", size = 5.5, hjust = 0) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.06))) +
    labs(title = s$title, x = "Relative Influence", y = NULL, tag = tag) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(colour = "grey70", linetype = 3),
          plot.title = element_text(hjust = 0.5, size = 13), plot.tag = element_text(face = "bold"),
          axis.ticks.y = element_line(colour = "grey40"), axis.text.y = element_text(size = 9.5))
  pf <- perf[perf$geomorphology == nm, ]
  box <- data.frame(
    # minimum node size and number of reefs left out of the box (Simon, 2026-11-13); they are in the SM Methods
    a = c("Tree Complexity", "Learning Rate", "Bag Fraction",
          "% Variation Explained (leave-one-reef-out)", "Correlation (leave-one-reef-out)"),
    b = c(s$tc, s$lr, s$bf, sprintf("%.1f", pf$loo_deviance_explained_pct),
          sprintf("%.2f", pf$loo_correlation)))
  tg <- gridExtra::tableGrob(box, rows = NULL, cols = NULL,
                             theme = gridExtra::ttheme_minimal(base_size = 8.5, padding = grid::unit(c(3, 3.2), "mm")))
  boxed <- grid::grobTree(grid::rectGrob(gp = grid::gpar(fill = "white", col = "black", lwd = 1)), tg)
  icon <- png::readPNG(s$icon)
  cowplot::ggdraw(p) +
    cowplot::draw_grob(boxed, x = 0.56, y = 0.13, width = 0.43, height = 0.31) +
    cowplot::draw_image(icon, x = 0.81, y = 0.445, width = 0.17, height = 0.21) # right of the longest mid-rank bars
}
fig1 <- cowplot::plot_grid(fig1_panel("HighIslands", "A"), fig1_panel("Atolls", "B"), ncol = 2)
f1 <- file.path(out_dir, "Fig1_BRT_relative_influence_noRep.png")
ggsave(f1, fig1, width = 13.5, height = 4.2, dpi = 300, bg = "white")
file.copy(f1, here("figures", "main", "fig1_BRT_relative_influence_noRep_2026-11-13.png"), overwrite = TRUE)
cat("WROTE", f1, "\nDONE 03c\n")
