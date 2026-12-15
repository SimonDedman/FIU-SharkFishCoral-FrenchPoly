# 15_benthos_vs_predators.R
# Draft SM figure for R2,6 ("Why not just plot these relationships (e.g. coral
# cover versus shark abundance) for high islands and atolls so readers can
# clearly see how raw data explains relationships?").
#
# Author: Simon Dedman <simondedman@gmail.com> (+ Claude)
# Created: 2026-11-11
#
# Four raw-data scatter plots, one point per reef (n = 24):
#   x1 = reef shark MaxN, x2 = piscivore biomass (g/m2, log10 axis)
#   y1 = hard coral cover (%), y2 = CCA cover (%)
# Coloured (and shaped) by geomorphology, with one least-squares line and its
# R2 and P per geomorphology. These are unadjusted lm fits per panel: they
# ignore the island grouping (24 reefs on 12 islands) and every other
# predictor, so they describe the raw data and are not the SEM test.
# Piscivore biomass is right-skewed (7 to 853 g/m2), so its axis is log10 and
# its lines are fitted to log10(biomass); the SEM uses log(x + 1).
#
# Input:  NFF_data/ch4_reef_wide_df2.RData
# Output: Results/Scatterplots/<today>_benthos_vs_predators.png   (2 x 2 panel)
#         Results/Scatterplots/<today>_benthos_vs_predators_<y>_<x>.png (4 single plots)
#         Results/Scatterplots/benthos_vs_predators_lm.csv         (R2, P, slope, n)
# Libraries: tidyverse, here, patchwork

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(patchwork)
})

out_dir <- here("Results", "Scatterplots")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Same geomorphology grouping as 08_supplementary_plots.R (topo2)
geo_levels <- c("Atolls", "High islands")
d <- readRDS(here("NFF_data", "ch4_reef_wide_df2.RData")) |>
  mutate(geo = case_when(
    topo %in% c("open atoll", "closed atoll") ~ "Atolls",
    topo %in% c("near atoll", "high barrier") ~ "High islands"
  ))
if (anyNA(d$geo)) stop("unexpected topo level: ", paste(unique(d$topo[is.na(d$geo)]), collapse = ", "))
d <- d |> mutate(geo = factor(geo, levels = geo_levels))
vars <- c("reef_sharks", "biomass_g_per_m2_Piscivore", "Hard.Coral", "CCA")
stopifnot(all(vars %in% names(d)), !anyNA(d[, vars]), all(d$biomass_g_per_m2_Piscivore > 0))
cat("n reefs:", nrow(d), "|", paste(names(table(d$geo)), table(d$geo), collapse = ", "), "\n")

xs <- c(reef_sharks = "Reef shark abundance (MaxN)",
        biomass_g_per_m2_Piscivore = "Piscivore biomass (g/m², log scale)")
ys <- c(Hard.Coral = "Hard coral cover (%)", CCA = "CCA cover (%)")
cols <- c("Atolls" = "#0072B2", "High islands" = "#E69F00") # as 13_shark_vs_piscivore_plot.R
shps <- c("Atolls" = 16, "High islands" = 17)

fmt_p <- function(p) if (p < 0.001) "P < 0.001" else paste0("P = ", formatC(p, format = "f", digits = 3))

# One lm per panel per geomorphology
fit_one <- function(xvar, yvar, g) {
  dd <- d |> filter(geo == g)
  xx <- if (xvar == "biomass_g_per_m2_Piscivore") log10(dd[[xvar]]) else dd[[xvar]]
  s <- summary(lm(dd[[yvar]] ~ xx))
  tibble(y = yvar, x = xvar, geomorphology = g, n = nrow(dd),
         slope = s$coefficients[2, 1], r2 = s$r.squared, p = s$coefficients[2, 4],
         x_scale = if (xvar == "biomass_g_per_m2_Piscivore") "log10" else "linear")
}
stats <- expand_grid(y = names(ys), x = names(xs), g = geo_levels) |>
  pmap_dfr(\(y, x, g) fit_one(x, y, g)) |>
  mutate(geomorphology = factor(geomorphology, levels = geo_levels),
         label = paste0(geomorphology, ": R² = ", formatC(r2, format = "f", digits = 2), ", ",
                        map_chr(p, fmt_p)))
stopifnot(nrow(stats) == 8)
write_csv(stats |> select(-label), file.path(out_dir, "benthos_vs_predators_lm.csv"))

panel <- function(xvar, yvar, base_size = 11) {
  st <- stats |> filter(x == xvar, y == yvar) |> arrange(geomorphology)
  ymax <- max(d[[yvar]])
  p <- ggplot(d, aes(x = .data[[xvar]], y = .data[[yvar]], colour = geo, shape = geo)) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.8) +
    geom_point(size = 2.4) +
    # R2 and P above the data, in the group's colour
    # (x = data minimum, not -Inf: -Inf is NaN on the log10 axis and the label is dropped)
    annotate("text", x = min(d[[xvar]]), y = ymax * c(1.24, 1.13), label = st$label,
             colour = cols[as.character(st$geomorphology)], hjust = 0, size = base_size / 3.6) +
    scale_colour_manual(values = cols, name = NULL) +
    scale_shape_manual(values = shps, name = NULL) +
    scale_y_continuous(limits = c(0, ymax * 1.3), expand = expansion(mult = c(0, 0.02))) +
    labs(x = xs[[xvar]], y = ys[[yvar]]) +
    theme_bw(base_size = base_size) +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom")
  if (xvar == "biomass_g_per_m2_Piscivore") p <- p + scale_x_log10()
  p
}

plots <- list()
for (yv in names(ys)) for (xv in names(xs)) {
  plots[[paste(yv, xv, sep = "_")]] <- panel(xv, yv)
  f1 <- file.path(out_dir, paste0(Sys.Date(), "_benthos_vs_predators_", yv, "_", xv, ".png"))
  ggsave(f1, panel(xv, yv, base_size = 12), width = 4.5, height = 4.2, dpi = 300, bg = "white")
}
combined <- wrap_plots(plots, ncol = 2, guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom")
f <- file.path(out_dir, paste0(Sys.Date(), "_benthos_vs_predators.png"))
ggsave(f, combined, width = 7, height = 7, dpi = 300, bg = "white")
cat("OK wrote", f, "and 4 single plots\n")
print(stats |> select(-label) |> mutate(across(c(slope, r2, p), \(v) round(v, 3))), n = 8)
