# 14_fig2A_coefficients.R
# Main-text Fig. 2A: standardised path slopes, top-down vs bottom-up, by geomorphology,
# redrawn from 05b's saved outputs (no model refits).
# Inputs (Results/SEM/variants/revised2_islandRE/):
#   brms_slopes_by_geomorphology.csv, brms_mean_abs_slope_by_geomorphology.csv
# Output: Results/SEM/variants/revised2_islandRE/Fig2A_SEM_coefficients.png
# Styling matches the submitted Fig. 2A (06_DAG_results.R L640), except the two model colours, which come from
# R/utils/model_colours.R since 2026-12-15 (colourblind-safe yellow and dark blue; were #F8766D and #1b9e77).
# Explanatory notes live in the figure caption, not in the plot (Simon, 2026-11-09).
# The same plot is also drawn by 05b stage E; keep the two in step (styling patched there 2026-11-09).
# --by-sign (Simon, 2026-12-03: "Recolour 2A", sign first): DRAFT variant written to
#   Fig2A_SEM_coefficients_bySign_DRAFT.png; colour = sign of the slope, point fill = model
#   (filled top-down, hollow bottom-up). The default output is unchanged.
# 2026-12-04: grey noise-floor band behind the mean |beta| rows (also writes brms_mean_abs_noise_floor.csv).
#   05b stage E draws the same plot WITHOUT the band; this script is the source of the manuscript panel.
# Libraries: dplyr, readr, ggplot2 (>= 4, theme_sub_axis_left), ggtext, here

library(dplyr)
library(readr)
library(ggplot2)
library(here)
source(here("R", "utils", "model_colours.R")) # TD_COL, BU_COL: one definition for all figures

by_sign <- "--by-sign" %in% commandArgs(trailingOnly = TRUE)
# Signed means are the DEFAULT since 2026-12-14 (Simon: "replace Fig 3 with the new version"): the top rows are
#   the mean of the signed slopes (R/25_mean_signed_slope.R, run it first) with their 95% interval, which can
#   cross zero, so there is no grey band. Output Fig3A_SEM_coefficients.png (the manuscript's Fig. 3A).
# --abs-means: the earlier panel, mean |beta| rows with the grey chance band, to Fig2A_SEM_coefficients.png
#   (the panel was Fig. 2A until 2026-12-11). The absolute means and their chance bands are still quoted in
#   the Results and SM, and brms_mean_abs_noise_floor.csv is written on every run.
signed_means <- !("--abs-means" %in% commandArgs(trailingOnly = TRUE)) && !by_sign
in_dir <- here("Results", "SEM", "variants", "revised2_islandRE")
slopes <- read_csv(file.path(in_dir, "brms_slopes_by_geomorphology.csv"), show_col_types = FALSE)
means <- read_csv(file.path(in_dir, "brms_mean_abs_slope_by_geomorphology.csv"), show_col_types = FALSE)

pretty <- c(
  sicklefin_lemon_sharks = "Sicklefin lemon sharks", reef_sharks = "Reef sharks",
  piscivores = "Piscivores", herbivores = "Herbivores", invertivores = "Invertivores",
  planktivores = "Planktivores", hard_coral = "Hard coral",
  crustose_coraline_algae = "Crustose coralline algae", other_algae = "Other algae"
)
# Top-down wording (predictor -> prey); bottom-up point is the same edge reversed
td <- slopes |> filter(scenario == "TD", overlay_path)
stopifnot(nrow(td) == 22) # 11 paths x 2 geomorphologies
pairs <- td |> distinct(from = predictor, to = response) |>
  mutate(label = paste(pretty[from], "→", pretty[to]))
# Row order top-to-bottom as in the submitted Fig. 2A (Simon, 2026-11-09)
top_order <- c(
  "Sicklefin lemon sharks → Reef sharks", "Sicklefin lemon sharks → Piscivores",
  "Reef sharks → Planktivores", "Reef sharks → Invertivores", "Reef sharks → Herbivores",
  "Piscivores → Planktivores", "Piscivores → Invertivores", "Piscivores → Herbivores",
  "Herbivores → Hard coral", "Herbivores → Crustose coralline algae", "Herbivores → Other algae"
)
stopifnot(setequal(top_order, pairs$label))

plot_df <- bind_rows(
  td |> inner_join(pairs, by = c("predictor" = "from", "response" = "to")),
  slopes |> filter(scenario == "BU", overlay_path) |>
    inner_join(pairs, by = c("predictor" = "to", "response" = "from"))
)
stopifnot(nrow(plot_df) == 44)

# no "i"/"ii" prefix: the manuscript figure carries its own Ai/Aii panel labels (Simon, 2026-11-12)
geo_lab <- c(HighIslands = "High islands", Atolls = "Atolls")
mean_lab <- if (signed_means) c("High islands" = "**High islands mean β**", "Atolls" = "**Atolls mean β**") else
  c("High islands" = "**High islands mean |β|**", "Atolls" = "**Atolls mean |β|**")
if (signed_means) {
  sm <- read_csv(file.path(in_dir, "brms_mean_signed_slope_by_geomorphology.csv"), show_col_types = FALSE)
  means <- sm |> transmute(scenario = ifelse(scenario == "TD", "Top-down", "Bottom-up"),
                           geomorphology = ifelse(geomorphology == "Atolls", "Atolls", "High islands"),
                           estimate = signed_mean, lower95 = signed_lower95, upper95 = signed_upper95)
}
mean_df <- means |>
  mutate(
    scenario = ifelse(scenario == "Top-down", "TD", "BU"),
    geomorphology = ifelse(geomorphology == "Atolls", "Atolls", "HighIslands"),
    label = unname(mean_lab[ifelse(geomorphology == "Atolls", "Atolls", "High islands")])
  ) |>
  select(scenario, geomorphology, estimate, lower95, upper95, label)
stopifnot(nrow(mean_df) == 4)

# Noise floor of the mean |beta| rows (Simon, 2026-12-04: "Add grey band"). |slope| is positive on every
# posterior draw, so the mean of 11 |slopes| sits above zero even if no path had any effect. The floor is
# the mean |slope| expected if all 11 true slopes were zero, with each slope's posterior width kept:
# each path's posterior approximated as normal, SD = 95% interval width / 3.92 (INFERRED approximation;
# 2026-12-04 check against the observed rows reproduced 05b's means to 0.01). The band runs from 0 to the
# floor's 95th percentile: a mean |beta| inside it is no larger than chance would give.
set.seed(20261204)
floor_df <- slopes |>
  filter(overlay_path) |>
  group_by(scenario, geomorphology) |>
  group_modify(function(d, k) {
    sd_i <- (d$upper95 - d$lower95) / 3.92
    sims <- rowMeans(abs(matrix(rnorm(20000 * length(sd_i), 0, rep(sd_i, each = 20000)), ncol = length(sd_i))))
    tibble(n_paths = length(sd_i), floor_median = median(sims), floor_q95 = unname(quantile(sims, 0.95)))
  }) |>
  ungroup()
stopifnot(nrow(floor_df) == 4, all(floor_df$n_paths == 11))
write_csv(floor_df, file.path(in_dir, "brms_mean_abs_noise_floor.csv"))
print(floor_df)
mean_df <- mean_df |> left_join(floor_df |> select(scenario, geomorphology, floor_q95), by = c("scenario", "geomorphology"))
stopifnot(!anyNA(mean_df$floor_q95))
if (signed_means) mean_df$floor_q95 <- NA_real_ # no chance band: a signed mean can reach zero

lvls <- c(rev(top_order), mean_lab[["Atolls"]], mean_lab[["High islands"]]) # factor levels run bottom-up
plot_df <- bind_rows(plot_df |> select(scenario, geomorphology, estimate, lower95, upper95, label), mean_df) |>
  mutate(
    scenario = factor(scenario, levels = c("TD", "BU"), labels = c("Top-down", "Bottom-up")),
    geomorphology = factor(geo_lab[geomorphology], levels = geo_lab),
    label = factor(label, levels = lvls)
  )
stopifnot(!anyNA(plot_df$label), !anyNA(plot_df$geomorphology))

plot_df$sign <- factor(ifelse(plot_df$estimate >= 0, "Positive", "Negative"), levels = c("Positive", "Negative"))
pl <- ggplot(plot_df, if (by_sign) aes(x = estimate, y = label, colour = sign, shape = scenario, group = scenario) else
  aes(x = estimate, y = label, colour = scenario)) +
  # Cohen (1988) small / medium / large benchmarks (0.1, 0.3, 0.5), both signs (Simon, 2026-11-09)
  geom_vline(xintercept = c(-0.5, -0.3, -0.1, 0.1, 0.3, 0.5), linetype = 3, colour = "grey55", linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
  # grey band behind each mean |beta| point: 0 to the noise floor's 95th percentile (see floor_df)
  geom_linerange(data = plot_df |> filter(!is.na(floor_q95)),
                 aes(xmin = 0, xmax = floor_q95, y = label, group = scenario), inherit.aes = FALSE,
                 position = position_dodge(width = 0.6), colour = "grey82", linewidth = 2.2) +
  geom_pointrange(aes(xmin = lower95, xmax = upper95),
                  position = position_dodge(width = 0.6), size = 0.4, fill = "white") +
  facet_wrap(~geomorphology, ncol = 1, scales = "free_y") +
  # the band layer (drawn first, mean rows only) otherwise reorders the rows: pin the level order per panel
  scale_y_discrete(limits = function(x) lvls[lvls %in% x]) +
  # Simon 2026-11-18: do NOT colour by sign here; sign is already the side of zero. The four (model, sign)
  # shades are used only for the Fig. 2B arrows (figures/main/recolour_fig2B_arrows_by_model_sign.py).
  (if (by_sign) list(
    # INFERRED: blue / red chosen by eye, 2026-12-03; hollow points need a white fill
    scale_colour_manual(values = c("Positive" = "#2166AC", "Negative" = "#B2182B")),
    scale_shape_manual(values = c("Top-down" = 16, "Bottom-up" = 21)),
    guides(colour = guide_legend(order = 1), shape = guide_legend(order = 2, title = NULL,
                                                                  override.aes = list(fill = "white")))
  ) else scale_colour_manual(values = c("Top-down" = TD_COL, "Bottom-up" = BU_COL))) +
  # labels every 0.5; limits = data range (CI ends) with a small margin (Simon, 2026-11-09)
  scale_x_continuous(breaks = seq(-2, 2, 0.5), labels = function(x) format(x, drop0trailing = TRUE),
                     limits = range(c(plot_df$lower95, plot_df$upper95)), expand = expansion(mult = 0.02)) +
  labs(x = "Standardised partial regression coefficient\n(posterior median, 95% CI)",
       y = NULL, colour = NULL) +
  theme_minimal(base_size = 10) +
  # legend inside, top-left of the panel area, level with the "High islands" strip; strip titles
  # right-aligned as in the submitted Fig. 2A (Simon, 2026-11-09), so the two never collide
  # (top legend pulled down into the first strip's row by a negative bottom margin)
  theme(legend.position = "top", legend.justification = c(0, 1),
        legend.direction = "horizontal",
        # four keys are too wide to share the first strip's row, so the by-sign legend sits above it
        legend.margin = margin(0, 0, if (by_sign) 0 else -26, 0),
        legend.background = element_blank(), legend.key.width = unit(0.5, "cm"),
        strip.text = element_text(hjust = 1, face = "bold", size = 11, margin = margin(2, 2, 2, 2)),
        axis.title.x = element_text(size = 9),
        plot.background = element_rect(fill = "white", colour = NA)) +
  # size 8.5 so the longest label (Herbivores → Crustose coralline algae) fits at 6 in wide;
  # 06's negative label margin clipped these longer labels, so default margin here
  theme_sub_axis_left(text = ggtext::element_markdown(size = 8.5))

out <- file.path(in_dir, if (by_sign) "Fig2A_SEM_coefficients_bySign_DRAFT.png" else if (signed_means)
  "Fig3A_SEM_coefficients.png" else "Fig2A_SEM_coefficients.png")
# same size as the submitted panel A (06 facetTopo: 6 x 8 in), leaving room for panel B
ggsave(out, pl, width = 6, height = 8, dpi = 300)
cat("WROTE", out, "rows plotted:", nrow(plot_df), "\n")
