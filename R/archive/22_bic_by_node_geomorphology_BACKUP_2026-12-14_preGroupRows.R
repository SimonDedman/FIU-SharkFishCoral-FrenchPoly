# 22_bic_by_node_geomorphology.R
# Simon, 2026-12-04: "Can we have S44 faceted by geomorphology?"
#
# The pooled top-down vs bottom-up BIC gap (Fig. S44, R/20 section 2) split two ways at once:
# by response variable and by geomorphology. BIC = deviance + k ln(n). The deviance part splits
# exactly by geomorphology, because each equation is one pooled lme with a random intercept per
# island and every island belongs to one geomorphology: the log-likelihood is a sum over islands
# (multivariate normal within an island), so it is also a sum over geomorphologies. The penalty
# part, k ln(24), belongs to the whole fit and has no geomorphology share, so it is shown on its own.
# Per response: dBIC = dDeviance(atolls) + dDeviance(high islands) + dPenalty, all BU minus TD
# (> 0 favours the top-down model).
#
# Controls: (1) island sums reproduce logLik() of every lme; (2) the geomorphology totals
# reproduce bic_decomposition_by_geomorphology.csv (05b); (3) the per-response totals reproduce
# bic_by_node_pooled.csv (R/20).
#
#   Rscript R/22_bic_by_node_geomorphology.R [--variant=revised2_islandRE]
# Writes bic_by_node_by_geomorphology.csv and FigS44_bic_by_response.png (Fig. S44 since 2026-12-04).

suppressPackageStartupMessages({
  library(nlme)
  library(here)
  library(ggplot2)
})

cli_args <- commandArgs(trailingOnly = TRUE)
variant <- sub("^--variant=", "", grep("^--variant=", cli_args, value = TRUE))
if (!length(variant)) variant <- "revised2_islandRE"
out_dir <- here("Results", "SEM", "variants", variant)

dat <- read.csv(file.path(out_dir, "sem_data_standardised.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(dat) == 24, !anyDuplicated(dat$reef_name))
dat$island <- factor(dat$island)
stopifnot(all(tapply(dat$geomorphology, dat$island, function(g) length(unique(g))) == 1)) # islands nest in geomorphology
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
n <- nrow(dat)

# log-likelihood of each reef's island block, then summed by geomorphology
ll_by_geo <- function(nm, v) {
  eqs <- eq_sets[[nm]]
  if (v %in% names(eqs)) {
    fx <- as.formula(paste(v, "~", paste(eqs[[v]], collapse = " + ")))
    f <- do.call("lme", list(fixed = fx, random = ~ 1 | island, data = dat, method = "ML"))
    X <- model.matrix(fx, dat)
    r <- dat[[v]] - as.vector(X %*% fixef(f))
    s2 <- f$sigma^2
    t2 <- as.numeric(VarCorr(f)[1, "Variance"])
    ll_isl <- vapply(split(seq_len(n), dat$island), function(idx) {
      V <- diag(s2, length(idx)) + t2
      U <- chol(V)
      z <- backsolve(U, r[idx], transpose = TRUE)
      -0.5 * (length(idx) * log(2 * pi) + 2 * sum(log(diag(U))) + sum(z^2))
    }, numeric(1))
    stopifnot(abs(sum(ll_isl) - as.numeric(logLik(f))) < 1e-6) # control 1
    geo_of_isl <- tapply(dat$geomorphology, dat$island, `[`, 1)
    ll <- tapply(ll_isl, geo_of_isl[names(ll_isl)], sum)
    k <- length(fixef(f)) + 2
  } else {
    x <- dat[[v]]
    ll <- tapply(dnorm(x, mean(x), sd(x) * sqrt((n - 1) / n), log = TRUE), dat$geomorphology, sum)
    k <- 2
  }
  data.frame(variable = v, model = nm, geomorphology = names(ll), logLik = as.numeric(ll), k = k)
}
long <- do.call(rbind, lapply(c("TD", "BU"), function(nm) do.call(rbind, lapply(union_vars, function(v) ll_by_geo(nm, v)))))

td <- long[long$model == "TD", ]
bu <- long[long$model == "BU", ]
stopifnot(identical(td$variable, bu$variable), identical(td$geomorphology, bu$geomorphology))
tab <- data.frame(variable = td$variable, geomorphology = td$geomorphology,
                  logLik_TD = td$logLik, logLik_BU = bu$logLik, k_TD = td$k, k_BU = bu$k)
tab$dDeviance_BU_minus_TD <- -2 * tab$logLik_BU + 2 * tab$logLik_TD

# control 2: geomorphology totals against 05b's decomposition
dec <- read.csv(file.path(out_dir, "bic_decomposition_by_geomorphology.csv"))
for (g in c("Atolls", "HighIslands")) {
  got <- sum(tab$dDeviance_BU_minus_TD[tab$geomorphology == g])
  want <- dec$dDeviance_BU_minus_TD[dec$geomorphology == g]
  cat(sprintf("Control %s: dDeviance %.4f, 05b %.4f\n", g, got, want))
  stopifnot(abs(got - want) < 1e-3)
}
# control 3: per-response totals against R/20
pen <- unique(tab[, c("variable", "k_TD", "k_BU")])
pen$dPenalty <- (pen$k_BU - pen$k_TD) * log(n)
node <- read.csv(file.path(out_dir, "bic_by_node_pooled.csv"))
tot <- tapply(tab$dDeviance_BU_minus_TD, tab$variable, sum)[pen$variable] + pen$dPenalty
stopifnot(max(abs(tot - node$dBIC_BU_minus_TD[match(pen$variable, node$variable)])) < 1e-4)
cat(sprintf("Control: per-response totals match bic_by_node_pooled.csv; sum %.2f\n", sum(tot)))

out <- rbind(
  data.frame(variable = tab$variable, part = tab$geomorphology, dBIC_BU_minus_TD = tab$dDeviance_BU_minus_TD),
  data.frame(variable = pen$variable, part = "Penalty", dBIC_BU_minus_TD = pen$dPenalty)
)
out <- out[order(out$variable, out$part), ]
write.csv(out, file.path(out_dir, "bic_by_node_by_geomorphology.csv"), row.names = FALSE)

# ---- figure: same rows and colours as Fig. S44, one facet per part ---------------------------
pretty <- c(
  sicklefin_lemon_sharks = "Sicklefin lemon sharks", reef_sharks = "Reef sharks", piscivores = "Piscivores",
  planktivores = "Planktivores", invertivores = "Invertivores", herbivores = "Herbivores",
  hard_coral = "Hard coral", crustose_coraline_algae = "CCA", other_algae = "Other algae"
) # Simon, 2026-12-04: herbivores below invertivores (next to the benthos they graze)
fig <- out[out$variable %in% names(pretty), ]
fig$label <- factor(pretty[fig$variable], levels = rev(pretty))
sums <- tapply(fig$dBIC_BU_minus_TD, fig$part, sum)
# Simon, 2026-12-11: "Figure 2 order should be high islands first, then atolls, then parameter penalty."
part_lab <- c(HighIslands = "High islands: fit", Atolls = "Atolls: fit", Penalty = "Penalty for extra parameters")
fig$facet <- factor(sprintf("%s (sum %.1f)", part_lab[fig$part], sums[fig$part]),
                    levels = sprintf("%s (sum %.1f)", part_lab, sums[names(part_lab)]))
fig$favours <- ifelse(fig$dBIC_BU_minus_TD > 0, "Top-down", "Bottom-up")
p <- ggplot(fig, aes(dBIC_BU_minus_TD, label, fill = favours)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0) +
  facet_wrap(~facet, nrow = 1) +
  # MEASURED: R/14_fig2A_coefficients.R scale_colour_manual, 2026-11-18
  scale_fill_manual(values = c("Top-down" = "#F8766D", "Bottom-up" = "#1B9E77"), name = "Model favoured",
                    breaks = c("Top-down", "Bottom-up")) +
  labs(x = sprintf("ΔBIC, bottom-up minus top-down (the three panel sums add up to the overall ΔBIC, %.1f)", sum(fig$dBIC_BU_minus_TD)),
       y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"))
# Simon, 2026-12-04: "S44: update in place"; 2026-12-11: "S44 as new Fig 2", so the file is now named for Fig. 2
# (R/20 writes the unsplit version under another name; FigS44_bic_by_response.png is the superseded copy)
fig_file <- file.path(out_dir, "Fig2_bic_by_response.png")
ggsave(fig_file, p, width = 10, height = 4.2, dpi = 300, bg = "white")
wide <- reshape(out, idvar = "variable", timevar = "part", direction = "wide")
names(wide) <- sub("dBIC_BU_minus_TD.", "", names(wide))
wide$total <- rowSums(wide[, -1])
wide <- wide[order(-wide$total), ]
num <- vapply(wide, is.numeric, logical(1)); wide[num] <- lapply(wide[num], round, 2)
print(wide, row.names = FALSE)
cat("OK: wrote", fig_file, "and bic_by_node_by_geomorphology.csv\n")

# ---- DRAFT: the same values netted by trophic group (Simon, 2026-12-14: "the safest reading of Fig 2 is by group
# net, not by single bar ... can you produce a plot for this?"). A predator-prey link sits in the prey's equation in
# the top-down model and in the predator's in the bottom-up model, so one strong correlation gives a red bar on the
# prey's row and a green bar on the predator's row. Summing within groups shows what is left after that cancelling.
groups <- c(sicklefin_lemon_sharks = "Predators", reef_sharks = "Predators", piscivores = "Predators",
            planktivores = "Prey teleosts", invertivores = "Prey teleosts", herbivores = "Prey teleosts",
            hard_coral = "Benthos", crustose_coraline_algae = "Benthos", other_algae = "Benthos")
stopifnot(setequal(names(groups), names(pretty)))
grp <- aggregate(dBIC_BU_minus_TD ~ group + part, data = transform(fig, group = groups[variable]), FUN = sum)
stopifnot(abs(sum(grp$dBIC_BU_minus_TD) - sum(fig$dBIC_BU_minus_TD)) < 1e-9)
write.csv(grp[order(grp$part, grp$group), ], file.path(out_dir, "bic_by_group_by_geomorphology.csv"), row.names = FALSE)
grp$group <- factor(grp$group, levels = rev(c("Predators", "Prey teleosts", "Benthos")))
grp$facet <- factor(sprintf("%s (sum %.1f)", part_lab[grp$part], sums[grp$part]), levels = levels(fig$facet))
grp$favours <- ifelse(grp$dBIC_BU_minus_TD > 0, "Top-down", "Bottom-up")
pg <- ggplot(grp, aes(dBIC_BU_minus_TD, group, fill = favours)) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 0) +
  geom_text(aes(label = sprintf("%+.1f", dBIC_BU_minus_TD), hjust = ifelse(dBIC_BU_minus_TD > 0, -0.15, 1.15)), size = 3.4) +
  facet_wrap(~facet, nrow = 1) +
  scale_x_continuous(expand = expansion(mult = 0.22)) +
  scale_fill_manual(values = c("Top-down" = "#F8766D", "Bottom-up" = "#1B9E77"), name = "Model favoured",
                    breaks = c("Top-down", "Bottom-up")) +
  labs(x = sprintf("ΔBIC, bottom-up minus top-down, summed within group (panel sums add up to the overall ΔBIC, %.1f)",
                   sum(grp$dBIC_BU_minus_TD)),
       y = NULL,
       caption = "Predators: sicklefin lemon sharks, reef sharks, piscivores. Prey teleosts: planktivores, invertivores, herbivores. Benthos: hard coral, CCA, other algae.") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0, size = 8))
grp_file <- file.path(out_dir, "Fig2_bic_by_group_DRAFT.png")
ggsave(grp_file, pg, width = 10, height = 3, dpi = 300, bg = "white")
cat("OK: wrote", grp_file, "and bic_by_group_by_geomorphology.csv\n")
