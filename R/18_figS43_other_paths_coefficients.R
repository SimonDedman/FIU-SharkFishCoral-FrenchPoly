# 18_figS43_other_paths_coefficients.R
# Fig. S43 (Simon, 2026-11-13): standardised slopes of the 27 fitted paths that are
# NOT among the 11 direction-tested paths of Fig. 2A: 22 environmental -> biotic
# and 5 other biotic paths. Same dot-and-whisker style as Fig. 2A
# (R/14_fig2A_coefficients.R; keep the styling of the two in step).
# These paths have the same direction in the top-down and bottom-up models, so
# red / green are the same path's slope in each model, not a reversal.
# Network version of the same slopes: R/07b_SEM_network_plots.R --version=additional (Fig. S42).
# Input:  Results/SEM/variants/revised2_islandRE/brms_slopes_by_geomorphology.csv (05b; no refits)
# Output: Results/SEM/variants/revised2_islandRE/FigS43_other_paths_coefficients.png
# Libraries: dplyr, readr, ggplot2 (>= 4, theme_sub_axis_left), ggtext, here

library(dplyr)
library(readr)
library(ggplot2)
library(here)
source(here("R", "utils", "model_colours.R")) # TD_COL, BU_COL: one definition for all figures

in_dir <- here("Results", "SEM", "variants", "revised2_islandRE")
slopes <- read_csv(file.path(in_dir, "brms_slopes_by_geomorphology.csv"), show_col_types = FALSE)

pretty <- c(
  pop_dens = "Human population density", ave_temp = "Temperature", ave_npp = "NPP",
  relief = "Reef relief",
  sicklefin_lemon_sharks = "Sicklefin lemon sharks", reef_sharks = "Reef sharks",
  piscivores = "Piscivores", herbivores = "Herbivores", invertivores = "Invertivores",
  planktivores = "Planktivores", hard_coral = "Hard coral",
  crustose_coraline_algae = "Crustose coralline algae", other_algae = "Other algae"
)
other <- slopes |> filter(!overlay_path)
stopifnot(all(c(other$predictor, other$response) %in% names(pretty)))
# every path present once per model x geomorphology
n_paths <- nrow(distinct(other, predictor, response))
stopifnot(n_paths == 27, nrow(other) == n_paths * 4,
          all(count(other, predictor, response)$n == 4))

# rows: grouped by predictor (environmental first), responses in food-web order
other <- other |>
  mutate(label = paste(pretty[predictor], "→", pretty[response]),
         pred_rank = match(predictor, names(pretty)), resp_rank = match(response, names(pretty)))
row_order <- other |> distinct(label, pred_rank, resp_rank) |> arrange(pred_rank, resp_rank) |> pull(label)

geo_lab <- c(HighIslands = "High islands", Atolls = "Atolls")
plot_df <- other |>
  mutate(
    scenario = factor(scenario, levels = c("TD", "BU"), labels = c("Top-down model", "Bottom-up model")),
    geomorphology = factor(geo_lab[geomorphology], levels = geo_lab),
    label = factor(label, levels = rev(row_order)) # factor levels run bottom-up
  )
stopifnot(!anyNA(plot_df$label), !anyNA(plot_df$geomorphology))
cat("slopes with 95% CI excluding zero:", sum(plot_df$lower95 > 0 | plot_df$upper95 < 0), "of", nrow(plot_df), "\n")
print(as.data.frame(plot_df |> filter(lower95 > 0 | upper95 < 0) |>
                      select(scenario, geomorphology, label, estimate, lower95, upper95)))

pl <- ggplot(plot_df, aes(x = estimate, y = label, colour = scenario)) +
  geom_vline(xintercept = c(-0.5, -0.3, -0.1, 0.1, 0.3, 0.5), linetype = 3, colour = "grey55", linewidth = 0.4) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
  geom_pointrange(aes(xmin = lower95, xmax = upper95),
                  position = position_dodge(width = 0.6), size = 0.3) +
  facet_wrap(~geomorphology, ncol = 2) +
  scale_colour_manual(values = c("Top-down model" = TD_COL, "Bottom-up model" = BU_COL)) +
  scale_x_continuous(breaks = seq(-3, 3, 1), labels = function(x) format(x, drop0trailing = TRUE),
                     limits = range(c(plot_df$lower95, plot_df$upper95)), expand = expansion(mult = 0.02)) +
  labs(x = "Standardised partial regression coefficient (posterior median, 95% CI)",
       y = NULL, colour = NULL) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "top", legend.justification = c(0, 1), legend.direction = "horizontal",
        legend.background = element_blank(), legend.key.width = unit(0.5, "cm"),
        strip.text = element_text(hjust = 1, face = "bold", size = 11, margin = margin(2, 2, 2, 2)),
        axis.title.x = element_text(size = 9), panel.spacing.x = unit(0.8, "lines"),
        plot.background = element_rect(fill = "white", colour = NA)) +
  theme_sub_axis_left(text = ggtext::element_markdown(size = 8.5))

out <- file.path(in_dir, "FigS43_other_paths_coefficients.png")
ggsave(out, pl, width = 9, height = 8, dpi = 300)
cat("WROTE", out, "rows plotted:", nrow(plot_df), "\n")
