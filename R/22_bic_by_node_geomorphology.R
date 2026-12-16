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
# Simon, 2026-12-14: "Add group-net plot as 3 rows under Other algae, with a horizontal divider, but reusing the
# same axes." A predator-prey link sits in the prey's equation in the top-down model and in the predator's in the
# bottom-up model, so one strong correlation gives a red bar on the prey's row and a green bar on the predator's
# row. The three net rows sum the guild rows within each group and show what is left after that cancelling.
groups <- c(sicklefin_lemon_sharks = "Predators, net", reef_sharks = "Predators, net", piscivores = "Predators, net",
            planktivores = "Prey teleosts, net", invertivores = "Prey teleosts, net", herbivores = "Prey teleosts, net",
            hard_coral = "Benthos, net", crustose_coraline_algae = "Benthos, net", other_algae = "Benthos, net")
stopifnot(setequal(names(groups), names(pretty)))
grp <- aggregate(dBIC_BU_minus_TD ~ group + part, data = transform(fig, group = groups[variable]), FUN = sum)
stopifnot(abs(sum(grp$dBIC_BU_minus_TD) - sum(fig$dBIC_BU_minus_TD)) < 1e-9,
          max(abs(tapply(grp$dBIC_BU_minus_TD, grp$part, sum)[names(sums)] - sums)) < 1e-9)
write.csv(grp[order(grp$part, grp$group), ], file.path(out_dir, "bic_by_group_by_geomorphology.csv"), row.names = FALSE)
group_levels <- unique(groups) # predators, prey teleosts, benthos
row_levels <- rev(c(pretty, group_levels))
fig <- rbind(
  data.frame(label = as.character(fig$label), facet = fig$facet, dBIC_BU_minus_TD = fig$dBIC_BU_minus_TD),
  data.frame(label = grp$group, facet = factor(sprintf("%s (sum %.1f)", part_lab[grp$part], sums[grp$part]), levels = levels(fig$facet)),
             dBIC_BU_minus_TD = grp$dBIC_BU_minus_TD)
)
fig$label <- factor(fig$label, levels = row_levels)
stopifnot(!anyNA(fig$label), nrow(fig) == 3 * length(row_levels))
fig$favours <- ifelse(fig$dBIC_BU_minus_TD > 0, "Top-down", "Bottom-up")
# Simon, 2026-12-15: "add a red or green coloured asterisk after the row title e.g. 'CCA*' corresponding to the
# 'by construction' status." Where one model's predictors for a variable are a subset of the other's, the larger
# equation cannot fit worse, so the SIGN of that variable's total fit bar is fixed before any data are seen: red
# asterisk when the top-down equation is the larger one, green when the bottom-up one is. Derived from the
# equations, not typed in. (A single geomorphology's slice of the fit can still fall on the other side.)
preds <- function(nm, v) setdiff(eq_sets[[nm]][[v]], "1")
star_col <- vapply(names(pretty), function(v) {
  td <- preds("TD", v); bu <- preds("BU", v)
  if (all(bu %in% td) && length(td) > length(bu)) "TD"
  else if (all(td %in% bu) && length(bu) > length(td)) "BU"
  else NA_character_
}, character(1))
cat("Fit sign fixed by construction: top-down equation larger (top-down-coloured *):", paste(pretty[names(star_col)[star_col %in% "TD"]], collapse = ", "),
    "| bottom-up equation larger (bottom-up-coloured *):", paste(pretty[names(star_col)[star_col %in% "BU"]], collapse = ", "),
    "| free:", paste(pretty[names(star_col)[is.na(star_col)]], collapse = ", "), "\n")
source(here("R", "utils", "model_colours.R")) # TD_COL, BU_COL: one definition for all figures
# Simon, 2026-12-15: "should the bottom 3 rows have asterisks on predators and benthos?" A net row's sign is fixed
# only when EVERY guild in it is fixed the same way, because a sum of same-signed terms keeps that sign; one free
# guild is enough to free the net. Derived here, not typed in.
grp_star <- vapply(group_levels, function(g) {
  st <- star_col[names(groups)[groups == g]]
  if (!anyNA(st) && length(unique(st)) == 1) st[[1]] else NA_character_
}, character(1))
cat("Net rows with a fixed sign:", paste(sprintf("%s (%s)", group_levels, ifelse(is.na(grp_star), "free", grp_star)), collapse = "; "), "\n")
make_plot <- function(td_col = TD_COL, bu_col = BU_COL) {
  row_labels <- setNames(row_levels, row_levels)
  row_labels[pretty] <- ifelse(is.na(star_col), pretty,
                               sprintf("%s<span style='color:%s'>**\\***</span>", pretty, c(TD = td_col, BU = bu_col)[star_col]))
  row_labels[group_levels] <- ifelse(is.na(grp_star), group_levels,
                                     sprintf("%s<span style='color:%s'>**\\***</span>", group_levels, c(TD = td_col, BU = bu_col)[grp_star]))
  p <- ggplot(fig, aes(dBIC_BU_minus_TD, label, fill = favours)) +
    geom_col(width = 0.7) +
    geom_vline(xintercept = 0) +
    geom_hline(yintercept = length(group_levels) + 0.5, linewidth = 0.4) + # divider: guild rows above, group nets below
    facet_wrap(~facet, nrow = 1) +
    scale_y_discrete(labels = row_labels) +
    # MEASURED: R/14_fig2A_coefficients.R scale_colour_manual, 2026-11-18
    scale_fill_manual(values = c("Top-down" = td_col, "Bottom-up" = bu_col), name = "Model favoured",
                      breaks = c("Top-down", "Bottom-up")) +
    labs(x = sprintf("ΔBIC, bottom-up minus top-down (the three panel sums add up to the overall ΔBIC, %.1f)", sum(sums)),
         y = NULL) +
    theme_minimal(base_size = 11) +
    theme(legend.position = "top", legend.justification = "left", panel.grid.major.y = element_blank(),
          panel.grid.minor = element_blank(), strip.text = element_text(face = "bold")) +
    theme_sub_axis_left(text = ggtext::element_markdown()) # plain theme(axis.text.y) prints the markup literally here
  # Simon, 2026-12-04: "S44: update in place"; 2026-12-11: "S44 as new Fig 2", so the file is now named for Fig. 2
  # (R/20 writes the unsplit version under another name; FigS44_bic_by_response.png is the superseded copy)
  p
}
p <- make_plot()
fig_file <- file.path(out_dir, "Fig2_bic_by_response.png")
ggsave(fig_file, p, width = 10, height = 5.2, dpi = 300, bg = "white")
wide <- reshape(out, idvar = "variable", timevar = "part", direction = "wide")
names(wide) <- sub("dBIC_BU_minus_TD.", "", names(wide))
wide$total <- rowSums(wide[, -1])
wide <- wide[order(-wide$total), ]
num <- vapply(wide, is.numeric, logical(1)); wide[num] <- lapply(wide[num], round, 2)
print(wide, row.names = FALSE)
cat("OK: wrote", fig_file, "and bic_by_node_by_geomorphology.csv\n")

# ---- DRAFT colour variants (Simon, 2026-12-15: "Show me a multiple variant image example of different colour
# schemes for Fig S44"; the red and green are hard to tell apart for colourblind readers). Run with
# --colour-variants. Purple and orange are avoided where possible: Fig. 2B uses them for the sign of a slope.
if ("--colour-variants" %in% cli_args) {
  library(patchwork)
  variants <- list( # name = c(top-down, bottom-up)
    "A. Before 2026-12-15: red and green" = c("#F8766D", "#1B9E77"),
    "B. Vermilion and blue (Okabe-Ito)" = c("#D55E00", "#0072B2"),
    "C. Yellow and dark blue (Tol high-contrast)" = c("#DDAA33", "#004488"),
    "D. Rose red and dark blue (Tol high-contrast)" = c("#BB5566", "#004488"),
    "E. Dark red and sky blue" = c("#A50F15", "#56B4E9"),
    "F. Black and mid grey" = c("#222222", "#9E9E9E")
  )
  panels <- lapply(names(variants), function(nm) {
    v <- variants[[nm]]
    make_plot(v[1], v[2]) + labs(title = sprintf("%s  (top-down %s, bottom-up %s)", nm, v[1], v[2]), x = NULL) +
      theme(plot.title = element_text(face = "bold", size = 12), legend.position = "none")
  })
  f <- file.path(out_dir, "FigS44_colour_variants_DRAFT.png")
  ggsave(f, wrap_plots(panels, ncol = 2), width = 20, height = 15, dpi = 150, bg = "white")
  # the same image as seen with the two common red-green deficiencies and in greyscale
  img <- png::readPNG(f)
  sim <- function(fun, tag) {
    hex <- rgb(img[, , 1], img[, , 2], img[, , 3])
    u <- unique(hex)
    out <- t(col2rgb(fun(u))) / 255
    idx <- match(hex, u)
    res <- img
    for (k in 1:3) res[, , k] <- matrix(out[idx, k], nrow = nrow(img))
    g <- sub("_DRAFT", paste0("_", tag, "_DRAFT"), f)
    png::writePNG(res, g)
    cat("OK: wrote", g, "\n")
  }
  sim(colorspace::deutan, "deuteranopia")
  sim(colorspace::protan, "protanopia")
  sim(colorspace::desaturate, "greyscale")
  cat("OK: wrote", f, "\n")
}
