# 20_slope_reliability_and_node_bic.R
# Two tables behind the Fig. 2 discussion of 2026-12-03 (Simon: "make that case in maths
# and data"). Nothing in 05b is changed: this is a step after it, with no brms refits.
#
# 1. slope_reliability.csv: one row per direction-tested slope (model x path x geomorphology),
#    with what a reader needs to judge how much weight it bears:
#      estimate, 95% interval, prob_direction      from brms_slopes_by_geomorphology.csv (05b)
#      drawn                                       |estimate| >= DRAWN_MIN (the Fig. 2B filter)
#      sd_x, sd_y                                  SD of predictor and response among that
#                                                  geomorphology's reefs (variables are
#                                                  standardised on all 24 reefs, so these are
#                                                  not 1)
#      estimate_within_sd                          estimate * sd_x / sd_y: SDs of the response
#                                                  per SD of the predictor, both measured
#                                                  within the geomorphology
#      n_at_min_x, n_at_min_y                      reefs tied at the group's lowest value
#                                                  (zeros for abundances)
#      max_abs_z_x                                 largest |x - mean| / sd_x in the group
#      lm_*                                        leave-one-reef-out on the same fixed effects
#                                                  (y ~ (parents) * geomorphology, lm, no island
#                                                  term, no priors): an APPROXIMATION to the
#                                                  brms fit, checked against it below
# 3. FigS44_bic_by_response_unsplit.png: bar plot of table 2 (Fig. S44 itself is drawn by R/22 since 2026-12-04).
# 4. equations_TD_BU_by_response.csv (each equation on one row) and pair_checks.csv (scale and
#    adjustment checks per pair; lm approximation).
# 2. bic_by_node_pooled.csv: the pooled TD-vs-BU BIC gap split by response variable, using
#    05b's generalised_loglik terms (ML lme with island intercept per equation; marginal
#    normal where the variable has no equation). Control: totals must equal
#    loglik_bic_comparison.csv.
#
#   Rscript R/20_slope_reliability_and_node_bic.R [--variant=revised2_islandRE]

suppressPackageStartupMessages({
  library(nlme)
  library(here)
})

DRAWN_MIN <- 0.3 # MEASURED: Fig. 2B deck, thin arrows 0.3-0.5, thick >= 0.5 (fig2b memory, 2026-11-18)

cli_args <- commandArgs(trailingOnly = TRUE)
variant <- sub("^--variant=", "", grep("^--variant=", cli_args, value = TRUE))
if (!length(variant)) variant <- "revised2_islandRE"
out_dir <- here("Results", "SEM", "variants", variant)

dat <- read.csv(file.path(out_dir, "sem_data_standardised.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(dat) == 24, !anyDuplicated(dat$reef_name))
dat$geomorphology <- factor(dat$geomorphology, levels = c("Atolls", "HighIslands"))
dat$island <- factor(dat$island)
slopes <- read.csv(file.path(out_dir, "brms_slopes_by_geomorphology.csv"), stringsAsFactors = FALSE)
slopes <- slopes[slopes$overlay_path, ]
eqs_of <- function(nm) {
  tab <- read.csv(file.path(out_dir, paste0("equations_", nm, ".csv")), stringsAsFactors = FALSE)
  split(tab$predictor, factor(tab$response, levels = unique(tab$response)))
}
eq_sets <- list(TD = eqs_of("TD"), BU = eqs_of("BU"))

# ---- 1. slope reliability ---------------------------------------------------------------
group_slope <- function(fit, x, g) {
  b <- coef(fit)
  v <- b[[x]]
  if (g == "HighIslands") v <- v + b[[paste0(x, ":geomorphologyHighIslands")]]
  v
}
rel <- do.call(rbind, lapply(seq_len(nrow(slopes)), function(i) {
  s <- slopes[i, ]
  d <- dat[dat$geomorphology == s$geomorphology, ]
  x <- d[[s$predictor]]; y <- d[[s$response]]
  fx <- as.formula(paste(s$response, "~ (", paste(eq_sets[[s$scenario]][[s$response]], collapse = " + "),
                         ") * geomorphology"))
  full <- group_slope(lm(fx, dat), s$predictor, s$geomorphology)
  # only reefs of this geomorphology are left out: the others cannot move this group's slope much
  loo <- vapply(which(dat$geomorphology == s$geomorphology), function(r) {
    f <- lm(fx, dat[-r, ])
    if (anyNA(coef(f))) NA_real_ else group_slope(f, s$predictor, s$geomorphology)
  }, numeric(1))
  far <- which.max(abs(loo - full))
  data.frame(
    scenario = s$scenario, response = s$response, predictor = s$predictor, geomorphology = s$geomorphology,
    estimate = s$estimate, lower95 = s$lower95, upper95 = s$upper95, prob_direction = s$prob_direction,
    drawn = abs(s$estimate) >= DRAWN_MIN, interval_excludes_zero = s$lower95 > 0 | s$upper95 < 0,
    n_reefs = nrow(d), n_islands = length(unique(d$island)),
    n_terms_in_equation = length(eq_sets[[s$scenario]][[s$response]]),
    sd_x = sd(x), sd_y = sd(y), estimate_within_sd = s$estimate * sd(x) / sd(y),
    n_at_min_x = sum(x == min(x)), n_at_min_y = sum(y == min(y)),
    max_abs_z_x = max(abs(x - mean(x)) / sd(x)),
    lm_estimate = full, lm_loo_n = sum(!is.na(loo)), lm_loo_same_sign = sum(sign(loo) == sign(full), na.rm = TRUE),
    lm_loo_min = min(loo, na.rm = TRUE), lm_loo_max = max(loo, na.rm = TRUE),
    lm_loo_most_influential_reef = d$reef_name[far], lm_without_that_reef = loo[far]
  )
}))
stopifnot(nrow(rel) == 44, !anyNA(rel$estimate))
# control on the approximation: lm slopes must track the brms slopes
r_ctl <- cor(rel$lm_estimate, rel$estimate)
cat(sprintf("Control: correlation of lm and brms slopes over %d rows = %.2f; same sign in %d\n",
            nrow(rel), r_ctl, sum(sign(rel$lm_estimate) == sign(rel$estimate))))
write.csv(rel, file.path(out_dir, "slope_reliability.csv"), row.names = FALSE)

show <- rel[rel$drawn, ]
show <- show[order(show$geomorphology, -show$prob_direction), ]
num <- vapply(show, is.numeric, logical(1))
show[num] <- lapply(show[num], signif, 2)
print(show[, c("geomorphology", "scenario", "response", "predictor", "estimate", "lower95", "upper95",
               "prob_direction", "estimate_within_sd", "n_at_min_x", "n_at_min_y", "max_abs_z_x",
               "lm_estimate", "lm_loo_same_sign", "lm_loo_n", "lm_loo_min", "lm_loo_max",
               "lm_loo_most_influential_reef")], row.names = FALSE)
cat(sprintf("Drawn (|estimate| >= %.1f): %d of %d slopes; of those, 95%% interval excludes zero: %d\n",
            DRAWN_MIN, sum(rel$drawn), nrow(rel), sum(rel$drawn & rel$interval_excludes_zero)))

# ---- 2. pooled BIC gap by response variable -----------------------------------------------
union_vars <- unique(unlist(lapply(eq_sets, function(e) c(names(e), unlist(e)))))
n <- nrow(dat)
resp_any <- unique(unlist(lapply(eq_sets, names)))
node_terms <- function(nm) {
  eqs <- eq_sets[[nm]]
  # 2026-12-14 (Simon: sicklefin set-up, R/24): a variable that is a response in either model is fitted with the
  # island random intercept in both; where it has no predictors its equation is intercept-only ("1").
  for (v in setdiff(resp_any, names(eqs))) eqs[[v]] <- "1"
  do.call(rbind, lapply(union_vars, function(v) {
    if (v %in% names(eqs)) {
      fx <- as.formula(paste(v, "~", paste(eqs[[v]], collapse = " + ")))
      f <- do.call("lme", list(fixed = fx, random = ~ 1 | island, data = dat, method = "ML"))
      data.frame(variable = v, kind = if (identical(eqs[[v]], "1")) "intercept_only" else "equation", logLik = as.numeric(logLik(f)), k = length(fixef(f)) + 2,
                 resid_sd = f$sigma)
    } else {
      x <- dat[[v]]
      data.frame(variable = v, kind = "marginal",
                 logLik = sum(dnorm(x, mean(x), sd(x) * sqrt((n - 1) / n), log = TRUE)), k = 2, resid_sd = NA)
    }
  }))
}
td <- node_terms("TD"); bu <- node_terms("BU")
node <- data.frame(
  variable = td$variable, kind_TD = td$kind, kind_BU = bu$kind,
  logLik_TD = td$logLik, logLik_BU = bu$logLik, k_TD = td$k, k_BU = bu$k,
  resid_sd_TD = td$resid_sd, resid_sd_BU = bu$resid_sd
)
node$dBIC_BU_minus_TD <- (-2 * node$logLik_BU + node$k_BU * log(n)) - (-2 * node$logLik_TD + node$k_TD * log(n))
saved <- read.csv(file.path(out_dir, "loglik_bic_comparison.csv"))
saved <- saved[saved$subset == "pooled", ]
for (nm in c("TD", "BU")) {
  got <- sum(node[[paste0("logLik_", nm)]]); want <- saved$logLik[saved$scenario == nm]
  cat(sprintf("Control %s pooled: logLik %.6f, 05b saved %.6f; k %d vs %d\n", nm, got, want,
              sum(node[[paste0("k_", nm)]]), saved$k[saved$scenario == nm]))
  stopifnot(abs(got - want) < 1e-4, sum(node[[paste0("k_", nm)]]) == saved$k[saved$scenario == nm])
}
stopifnot(abs(sum(node$dBIC_BU_minus_TD) - saved$dBIC_vs_best[saved$scenario == "BU"]) < 1e-4)
node <- node[order(-node$dBIC_BU_minus_TD), ]
write.csv(node, file.path(out_dir, "bic_by_node_pooled.csv"), row.names = FALSE)
pn <- node[node$kind_TD != "marginal" | node$kind_BU != "marginal", ]
num <- vapply(pn, is.numeric, logical(1)); pn[num] <- lapply(pn[num], round, 2)
print(pn, row.names = FALSE)

# ---- 3. Fig. S44: the pooled BIC gap by response variable ---------------------------------
# Simon, 2026-12-03 18:41: bar plot, groups top to bottom by trophic level, dBIC on x.
suppressPackageStartupMessages(library(ggplot2))
pretty <- c(
  sicklefin_lemon_sharks = "Sicklefin lemon sharks", reef_sharks = "Reef sharks", piscivores = "Piscivores",
  planktivores = "Planktivores", herbivores = "Herbivores", invertivores = "Invertivores",
  hard_coral = "Hard coral", crustose_coraline_algae = "CCA", other_algae = "Other algae"
) # order = trophic level, guilds and benthos left to right as in Fig. 2B
stopifnot(setequal(names(pretty), pn$variable))
short <- function(v) if (!length(v)) "none" else paste(sub("cca", "CCA", tolower(sub(" lemon sharks", "s", pretty[v]))), collapse = ", ")
fig <- node[match(names(pretty), node$variable), ]
fig$label <- factor(pretty[fig$variable], levels = rev(pretty))
fig$favours <- ifelse(fig$dBIC_BU_minus_TD > 0, "Top-down", "Bottom-up")
# the predictors that differ between the two models' equations for each response
fig$differs <- vapply(fig$variable, function(v) sprintf(
  "TD: %s | BU: %s", short(setdiff(eq_sets$TD[[v]], eq_sets$BU[[v]])), short(setdiff(eq_sets$BU[[v]], eq_sets$TD[[v]]))
), character(1))
x_text <- max(fig$dBIC_BU_minus_TD) + 1.2
p <- ggplot(fig, aes(dBIC_BU_minus_TD, label, fill = favours)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0) +
  geom_text(aes(x = x_text, label = differs), hjust = 0, size = 3.1, colour = "grey25") +
  # MEASURED: R/14_fig2A_coefficients.R scale_colour_manual, 2026-11-18
  scale_fill_manual(values = c("Top-down" = "#F8766D", "Bottom-up" = "#1B9E77"), name = "Model favoured",
                    breaks = c("Top-down", "Bottom-up")) +
  scale_x_continuous(breaks = seq(-4, 10, 2), expand = expansion(mult = c(0.03, 0))) +
  coord_cartesian(xlim = c(min(fig$dBIC_BU_minus_TD), x_text - 0.6), clip = "off") +
  labs(x = sprintf("\u0394BIC, bottom-up minus top-down (sum = %.1f)", sum(fig$dBIC_BU_minus_TD)), y = NULL) +
  annotate("text", x = x_text, y = nrow(fig) + 0.75, hjust = 0, size = 3.1, fontface = "bold",
           label = "Predictors only in that model's equation") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.margin = margin(14, 300, 6, 6), legend.justification = "left")
# 2026-12-04: Fig. S44 is now the geomorphology split drawn by R/22; this unsplit version keeps its own name
fig_file <- file.path(out_dir, "FigS44_bic_by_response_unsplit.png")
ggsave(fig_file, p, width = 10, height = 4.2, dpi = 300, bg = "white")
cat("Wrote", fig_file, "\n")
print(fig[, c("variable", "dBIC_BU_minus_TD", "favours", "differs")], row.names = FALSE, digits = 3)

# ---- 4. equations in one row each, and the per-pair checks ----------------------------------
# Simon, 2026-12-03 19:21: the equations_*.csv files are one row per predictor; this lists each
# response's full equation in both models side by side.
eq_wide <- data.frame(
  response = union_vars[union_vars %in% c(names(eq_sets$TD), names(eq_sets$BU))],
  stringsAsFactors = FALSE
)
for (nm in names(eq_sets)) {
  eq_wide[[paste0("predictors_", nm)]] <- vapply(eq_wide$response, function(v)
    if (v %in% names(eq_sets[[nm]])) paste(eq_sets[[nm]][[v]], collapse = " + ") else "(no equation: not predicted in this model)",
    character(1))
  eq_wide[[paste0("n_predictors_", nm)]] <- vapply(eq_wide$response, function(v) length(eq_sets[[nm]][[v]]), integer(1))
}
write.csv(eq_wide, file.path(out_dir, "equations_TD_BU_by_response.csv"), row.names = FALSE)

# Per pair and geomorphology: (a) both slopes in within-geomorphology SD units; (b) for each
# model's equation, how the pair's slope moves when each other predictor is dropped in turn, and
# with no other predictor at all. (b) uses the lm approximation of section 1 (no island term, no
# priors), so its values are indicative; compare them with each other, not with the brms slopes.
lm_slope <- function(y, preds, x, g) {
  fx <- as.formula(paste(y, "~ (", paste(preds, collapse = " + "), ") * geomorphology"))
  group_slope(lm(fx, dat), x, g)
}
td_rows <- rel[rel$scenario == "TD", ]
checks <- do.call(rbind, lapply(seq_len(nrow(td_rows)), function(i) {
  td <- td_rows[i, ]
  bu <- rel[rel$scenario == "BU" & rel$response == td$predictor & rel$predictor == td$response &
              rel$geomorphology == td$geomorphology, ]
  stopifnot(nrow(bu) == 1)
  one <- function(s) {
    preds <- eq_sets[[s$scenario]][[s$response]]
    others <- setdiff(preds, s$predictor)
    drops <- vapply(others, function(z) lm_slope(s$response, setdiff(preds, z), s$predictor, s$geomorphology), numeric(1))
    far <- which.max(abs(drops - s$lm_estimate))
    data.frame(
      est = s$estimate, within = s$estimate_within_sd, other_predictors = paste(others, collapse = " + "),
      lm_full = s$lm_estimate, lm_alone = lm_slope(s$response, s$predictor, s$predictor, s$geomorphology),
      drop_var = others[far], lm_dropped = drops[[far]],
      sign_flips_when_dropping = paste(others[sign(drops) != sign(s$lm_estimate)], collapse = " + ")
    )
  }
  a <- one(td); b <- one(bu)
  names(a) <- paste0("TD_", names(a)); names(b) <- paste0("BU_", names(b))
  cbind(data.frame(geomorphology = td$geomorphology, upper = td$predictor, lower = td$response,
                   sd_upper = td$sd_x, sd_lower = td$sd_y), a, b)
}))
stopifnot(nrow(checks) == 22)
write.csv(checks, file.path(out_dir, "pair_checks.csv"), row.names = FALSE)
cat("Wrote equations_TD_BU_by_response.csv and pair_checks.csv (22 pairs)\n")
cat(sprintf("OK: node gaps sum to the pooled dBIC %.2f (> 0 favours top-down). Wrote slope_reliability.csv and bic_by_node_pooled.csv.\n",
            sum(node$dBIC_BU_minus_TD)))
