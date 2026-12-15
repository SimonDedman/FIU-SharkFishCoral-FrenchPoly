# 16_claim_checks.R
# Raw-data numbers behind the 2026-11-11 traffic-light audit of result
# statements in the main manuscript (comments "CC (2026-11-11) [GREEN|YELLOW|RED]").
# Nothing here is a model: plain means, Pearson correlations, and one t-test,
# on the 24 reef-level rows. Unadjusted for island grouping or other variables.
#
# Author: Simon Dedman <simondedman@gmail.com> (+ Claude)
# Created: 2026-11-11
#
# Input:  NFF_data/ch4_reef_wide_df2.RData
# Output: Results/Scatterplots/claim_checks_{quadrants,correlations,group_means}.csv
# Libraries: tidyverse, here

suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
})
out_dir <- here("Results", "Scatterplots")

d <- readRDS(here("NFF_data", "ch4_reef_wide_df2.RData")) |>
  mutate(geo = case_when(
    topo %in% c("open atoll", "closed atoll") ~ "Atolls",
    topo %in% c("near atoll", "high barrier") ~ "High islands"
  ))
stopifnot(nrow(d) == 24, !anyNA(d$geo))

# 1. Fig. S32 claim: coral cover at reefs above vs below the mean of shark MaxN and piscivore biomass
q <- d |>
  mutate(shark_above_mean = maxn_shark > mean(maxn_shark),
         piscivore_above_mean = biomass_g_per_m2_Piscivore > mean(biomass_g_per_m2_Piscivore))
quadrants <- q |>
  group_by(shark_above_mean, piscivore_above_mean) |>
  summarise(n = n(), n_atolls = sum(geo == "Atolls"),
            coral_hard_plus_cca = mean(chi_benthos_percent), hard_coral_pct = mean(Hard.Coral),
            cca_pct = mean(CCA), .groups = "drop")
both <- q$chi_benthos_percent[q$shark_above_mean & q$piscivore_above_mean]
neither <- q$chi_benthos_percent[!q$shark_above_mean & !q$piscivore_above_mean]
quadrants$welch_t_P_both_vs_neither <- t.test(both, neither)$p.value
write_csv(quadrants, file.path(out_dir, "claim_checks_quadrants.csv"))
print(quadrants)

# 2. Pearson correlations: predators vs benthos, and piscivores vs herbivores, sharks vs piscivores
xs <- c("maxn_shark", "reef_sharks", "log10_piscivore")
ys <- c("chi_benthos_percent", "Hard.Coral", "CCA", "log10_herbivore", "log10_piscivore")
d <- d |> mutate(log10_piscivore = log10(biomass_g_per_m2_Piscivore),
                 log10_herbivore = log10(biomass_g_per_m2_Herbivore))
cors <- expand_grid(subset = c("All reefs", "Atolls", "High islands"), x = xs, y = ys) |>
  filter(x != y) |>
  pmap_dfr(\(subset, x, y) {
    dd <- if (subset == "All reefs") d else filter(d, geo == subset)
    ct <- cor.test(dd[[x]], dd[[y]])
    tibble(subset, x, y, n = nrow(dd), r = unname(ct$estimate), r2 = r^2, p = ct$p.value)
  })
write_csv(cors, file.path(out_dir, "claim_checks_correlations.csv"))
print(cors |> mutate(across(c(r, r2, p), \(v) round(v, 3))), n = Inf)

# 3. Group means and medians by geomorphology
gm <- d |>
  group_by(geo) |>
  summarise(n = n(),
            across(c(maxn_shark, reef_sharks, biomass_g_per_m2_Piscivore, biomass_g_per_m2_Herbivore,
                     biomass_g_per_m2_Invertivore, biomass_g_per_m2_Planktivore, ave_npp,
                     chi_benthos_percent, Hard.Coral, CCA),
                   list(mean = mean, median = median)))
write_csv(gm, file.path(out_dir, "claim_checks_group_means.csv"))
print(as.data.frame(gm))
cat("OK wrote 3 csv files to", out_dir, "\n")
