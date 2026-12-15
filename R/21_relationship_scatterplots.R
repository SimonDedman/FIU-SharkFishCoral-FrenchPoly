# 21_relationship_scatterplots.R
# Simon, 2026-12-03 20:45: a scatterplot with a fit line for each of the 18 relationships of
# note (the direction-tested slopes with |slope| >= 0.3, as drawn in Fig. 2B), as raw data and
# as analysed in the SEM, with trend lines and R2, plus a Word document holding them.
#
# One figure per relationship (model x path x geomorphology), two panels:
#   left   raw units (sharks: MaxN; fish guilds: biomass g/m2; benthos: % cover)
#   right  as analysed: log(x + 1) for sharks and fish biomass, then every variable z-scored
#          across all 24 reefs (the values in sem_data_standardised.csv)
# Coloured points are the reefs of the relationship's geomorphology, labelled by reef; grey
# points are the other geomorphology's reefs, for context. The line and R2 are a least-squares
# fit of response on predictor over the coloured reefs only: no other predictor, no island
# term. They show the raw association, NOT the SEM slope, which is adjusted for the other
# predictors in its equation and is quoted under each figure for comparison.
#
#   Rscript R/21_relationship_scatterplots.R [--variant=revised2_islandRE]
#
# Reads  NFF_data/ch4_reef_wide_df2.RData
#        Results/SEM/variants/<variant>/{sem_data_standardised,slope_reliability}.csv
# Writes Results/Scatterplots/Relationships/<geomorphology>_<model>_<response>_on_<predictor>.png
#        Results/Scatterplots/Relationships/relationship_scatterplot_fits.csv
#        Results/Scatterplots/Relationships/Relationship_scatterplots.docx

suppressPackageStartupMessages({
  library(ggplot2)
  library(ggrepel)
  library(patchwork)
  library(officer)
  library(here)
})

cli_args <- commandArgs(trailingOnly = TRUE)
variant <- sub("^--variant=", "", grep("^--variant=", cli_args, value = TRUE))
if (!length(variant)) variant <- "revised2_islandRE"
sem_dir <- here("Results", "SEM", "variants", variant)
out_dir <- here("Results", "Scatterplots", "Relationships")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# SEM variable -> raw column, axis label, and whether 05b takes log(x + 1) (its colmap and log_vars)
vars <- data.frame(
  var = c("sicklefin_lemon_sharks", "reef_sharks", "piscivores", "herbivores", "invertivores",
          "planktivores", "hard_coral", "crustose_coraline_algae", "other_algae"),
  col = c("sicklefin_lemon_sharks", "reef_sharks", "biomass_g_per_m2_Piscivore", "biomass_g_per_m2_Herbivore",
          "biomass_g_per_m2_Invertivore", "biomass_g_per_m2_Planktivore", "Hard.Coral", "CCA", "Other.Algae"),
  name = c("Sicklefin lemon sharks", "Reef sharks", "Piscivores", "Herbivores", "Invertivores",
           "Planktivores", "Hard coral", "CCA", "Other algae"),
  unit = c("MaxN", "MaxN", rep("biomass, g/m²", 4), rep("% cover", 3)),
  logged = c(rep(TRUE, 6), rep(FALSE, 3)),
  stringsAsFactors = FALSE
)
rownames(vars) <- vars$var

raw <- readRDS(here("NFF_data", "ch4_reef_wide_df2.RData"))
std <- read.csv(file.path(sem_dir, "sem_data_standardised.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(raw) == 24, identical(as.character(raw$reef_name), std$reef_name))
# control: the as-analysed values must be reproducible from the raw columns named above
for (v in vars$var) {
  x <- raw[[vars[v, "col"]]]
  if (vars[v, "logged"]) x <- log1p(x)
  stopifnot(max(abs(as.numeric(scale(x)) - std[[v]])) < 1e-8)
}
cat("Control: all 9 variables reproduce sem_data_standardised.csv from the raw columns\n")

rel <- read.csv(file.path(sem_dir, "slope_reliability.csv"), stringsAsFactors = FALSE)
rel <- rel[rel$drawn, ]
stopifnot(nrow(rel) == 18)
geo_name <- c(HighIslands = "High islands", Atolls = "Atolls")
model_name <- c(TD = "top-down", BU = "bottom-up")
geo_col <- c(HighIslands = "#D95F02", Atolls = "#1F78B4") # as R/15: orange high islands, blue atolls

fmt <- function(x) format(round(x, 2), nsmall = 0, drop0trailing = TRUE)
panel <- function(d, x, y, xlab, ylab, title, focal_col) {
  f <- d[d$focal, ]
  m <- lm(y ~ x, f)
  s <- summary(m)
  lab <- sprintf("R² = %s, slope = %s, P = %s, n = %d", fmt(s$r.squared), format(signif(coef(m)[[2]], 2), scientific = FALSE, drop0trailing = TRUE),
                 format.pval(s$coefficients[2, 4], digits = 2, eps = 0.001), nrow(f))
  p <- ggplot(d, aes(x, y)) +
    geom_point(data = d[!d$focal, ], colour = "grey75", size = 1.8) +
    geom_smooth(data = f, method = "lm", formula = y ~ x, se = TRUE, colour = focal_col, fill = focal_col,
                alpha = 0.15, linewidth = 0.8) +
    geom_point(data = f, colour = focal_col, size = 2.4) +
    geom_text_repel(data = f, aes(label = reef), size = 2.4, colour = "grey30", max.overlaps = 30,
                    min.segment.length = 0.2, seed = 1) +
    labs(x = xlab, y = ylab, title = title, subtitle = lab) +
    theme_bw(base_size = 10) +
    theme(plot.title = element_text(size = 10, face = "bold"), plot.subtitle = element_text(size = 8.5),
          panel.grid.minor = element_blank())
  list(plot = p, r2 = s$r.squared, slope = coef(m)[[2]], p = s$coefficients[2, 4])
}

fits <- list()
for (i in seq_len(nrow(rel))) {
  r <- rel[i, ]
  vx <- vars[r$predictor, ]; vy <- vars[r$response, ]
  focal <- std$geomorphology == r$geomorphology
  base <- data.frame(reef = std$reef_name, focal = focal)
  a <- panel(cbind(base, x = raw[[vx$col]], y = raw[[vy$col]]),
             xlab = sprintf("%s (%s)", vx$name, vx$unit), ylab = sprintf("%s (%s)", vy$name, vy$unit),
             title = "Raw data", focal_col = geo_col[[r$geomorphology]])
  tr <- function(v) if (v$logged) "log(x + 1), standardised" else "standardised"
  b <- panel(cbind(base, x = std[[r$predictor]], y = std[[r$response]]),
             xlab = sprintf("%s (%s)", vx$name, tr(vx)), ylab = sprintf("%s (%s)", vy$name, tr(vy)),
             title = "As analysed in the SEM", focal_col = geo_col[[r$geomorphology]])
  head <- sprintf("%s, %s model: %s predicted from %s", geo_name[[r$geomorphology]], model_name[[r$scenario]],
                  tolower(vy$name), tolower(vx$name))
  head <- sub("cca", "CCA", head)
  g <- a$plot + b$plot + plot_annotation(
    title = head,
    caption = sprintf(paste0("Coloured: %s reefs (fit and R²); grey: the other geomorphology. Lines are unadjusted least-squares fits.\n",
                             "SEM slope for this path (adjusted for its equation's other predictors): %s (95%% CI %s to %s)."),
                      c(HighIslands = "high-island", Atolls = "atoll")[[r$geomorphology]], fmt(r$estimate), fmt(r$lower95), fmt(r$upper95)),
    theme = theme(plot.title = element_text(size = 11, face = "bold"), plot.caption = element_text(size = 8, hjust = 0)))
  file <- sprintf("%s_%s_%s_on_%s.png", r$geomorphology, r$scenario, r$response, r$predictor)
  ggsave(file.path(out_dir, file), g, width = 9, height = 4.6, dpi = 200, bg = "white")
  fits[[i]] <- data.frame(
    geomorphology = r$geomorphology, model = r$scenario, response = r$response, predictor = r$predictor,
    heading = head, file = file, n_reefs = sum(focal),
    raw_r2 = a$r2, raw_slope = a$slope, raw_p = a$p,
    analysed_r2 = b$r2, analysed_slope = b$slope, analysed_p = b$p,
    sem_slope = r$estimate, sem_lower95 = r$lower95, sem_upper95 = r$upper95
  )
}
fits <- do.call(rbind, fits)
# document order: high islands then atolls; within each, by trophic level of the upper group
ord <- order(match(fits$geomorphology, c("HighIslands", "Atolls")),
             pmin(match(fits$response, vars$var), match(fits$predictor, vars$var)),
             pmax(match(fits$response, vars$var), match(fits$predictor, vars$var)),
             match(fits$model, c("TD", "BU")))
fits <- fits[ord, ]
write.csv(fits, file.path(out_dir, "relationship_scatterplot_fits.csv"), row.names = FALSE)
stopifnot(all(file.exists(file.path(out_dir, fits$file))), !anyDuplicated(fits$file))

# ---- Word document ---------------------------------------------------------------------------
doc <- read_docx()
doc <- body_add_par(doc, "Scatterplots of the 18 relationships of note", style = "heading 1")
doc <- body_add_par(doc, paste0(
  "One figure for each direction-tested path with a standardised slope of 0.3 or more either side of zero ",
  "(the links drawn in Fig. 2B). Left: raw data. Right: the data as analysed in the structural equation models ",
  "(log(x + 1) for shark MaxN and fish biomass, then standardised across all 24 reefs). Lines, R², slope, and P ",
  "are least-squares fits over the reefs of that geomorphology, with no other predictor and no island term, so ",
  "they describe the raw association and differ from the model slope quoted under each figure. Built by ",
  "R/21_relationship_scatterplots.R on ", format(Sys.Date()), "."), style = "Normal")
for (g in c("HighIslands", "Atolls")) {
  doc <- body_add_par(doc, sprintf("%s (%d relationships)", geo_name[[g]], sum(fits$geomorphology == g)), style = "heading 1")
  for (i in which(fits$geomorphology == g)) {
    f <- fits[i, ]
    doc <- body_add_par(doc, sub(sprintf("^%s, ", geo_name[[g]]), "", f$heading) |> (\(s) paste0(toupper(substr(s, 1, 1)), substring(s, 2)))(),
                        style = "heading 2")
    doc <- body_add_img(doc, file.path(out_dir, f$file), width = 6.5, height = 6.5 * 4.6 / 9)
    doc <- body_add_par(doc, sprintf(
      "Unadjusted R²: %s raw, %s as analysed (n = %d reefs). Model slope: %s (95%% CI %s to %s).",
      fmt(f$raw_r2), fmt(f$analysed_r2), f$n_reefs, fmt(f$sem_slope), fmt(f$sem_lower95), fmt(f$sem_upper95)), style = "Normal")
  }
}
docx_file <- file.path(out_dir, "Relationship_scatterplots.docx")
print(doc, target = docx_file)
print(fits[, c("geomorphology", "model", "response", "predictor", "raw_r2", "analysed_r2", "sem_slope")], row.names = FALSE, digits = 2)
cat(sprintf("OK: %d figures, fits csv, and %s written to %s\n", nrow(fits), basename(docx_file), out_dir))
