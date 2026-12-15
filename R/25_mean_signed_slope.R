# 25_mean_signed_slope.R
# Simon, 2026-12-14: "Can you create the Fig 3 plot with signed means as an image for me to review?"
#
# The top rows of Fig. 3A are means of ABSOLUTE slopes (05b stage E), which cannot reach zero and so need the
# grey chance band. This computes the SIGNED mean over the same 11 direction-tested paths, per model and
# geomorphology, the same way 05b computes the absolute one: the mean across paths on each posterior draw,
# then the median and 95% interval over draws. A signed mean can cross zero like any other row.
# Signs need no re-orientation: a bottom-up slope is the same predator-prey pair with the edge reversed, so a
# positive slope means "more predators with more prey" in both models.
# Control: the absolute mean computed here must reproduce brms_mean_abs_slope_by_geomorphology.csv.
#
#   Rscript R/25_mean_signed_slope.R
# Reads  Results/SEM/variants/revised2_islandRE/brms/<TD|BU>_<response>_linear.Rds (no refits)
# Writes Results/SEM/variants/revised2_islandRE/brms_mean_signed_slope_by_geomorphology.csv
# Next: Rscript R/14_fig2A_coefficients.R --signed-means

suppressPackageStartupMessages({
  library(brms)
  library(posterior)
  library(here)
})

in_dir <- here("Results", "SEM", "variants", "revised2_islandRE")
slopes <- read.csv(file.path(in_dir, "brms_slopes_by_geomorphology.csv"), stringsAsFactors = FALSE)
paths <- unique(slopes[slopes$overlay_path, c("scenario", "response", "predictor")])
stopifnot(nrow(paths) == 22, all(table(paths$scenario) == 11))

res <- do.call(rbind, lapply(c("TD", "BU"), function(nm) {
  p <- paths[paths$scenario == nm, ]
  draws <- lapply(seq_len(nrow(p)), function(i) {
    dr <- as_draws_df(readRDS(file.path(in_dir, "brms", sprintf("%s_%s_linear.Rds", nm, p$response[i]))))
    b <- dr[[paste0("b_", p$predictor[i])]]
    bi <- dr[[paste0("b_", p$predictor[i], ":geomorphologyHighIslands")]]
    stopifnot(!is.null(b), !is.null(bi))
    list(Atolls = b, HighIslands = b + bi)
  })
  do.call(rbind, lapply(c("Atolls", "HighIslands"), function(g) {
    m <- do.call(cbind, lapply(draws, `[[`, g))
    s <- rowMeans(m); a <- rowMeans(abs(m))
    data.frame(
      scenario = nm, geomorphology = g, n_paths = ncol(m), n_draws = nrow(m),
      n_positive_medians = sum(apply(m, 2, median) > 0),
      signed_mean = median(s), signed_lower95 = unname(quantile(s, 0.025)), signed_upper95 = unname(quantile(s, 0.975)),
      prob_positive = mean(s > 0),
      abs_mean = median(a), abs_lower95 = unname(quantile(a, 0.025)), abs_upper95 = unname(quantile(a, 0.975))
    )
  }))
}))

# control: the absolute means reproduce 05b's
old <- read.csv(file.path(in_dir, "brms_mean_abs_slope_by_geomorphology.csv"), stringsAsFactors = FALSE)
old$key <- paste(ifelse(old$scenario == "Top-down", "TD", "BU"), ifelse(old$geomorphology == "Atolls", "Atolls", "HighIslands"))
i <- match(paste(res$scenario, res$geomorphology), old$key)
stopifnot(!anyNA(i), max(abs(res$abs_mean - old$estimate[i])) < 1e-6, max(abs(res$abs_lower95 - old$lower95[i])) < 1e-6)
cat("Control: absolute means match brms_mean_abs_slope_by_geomorphology.csv\n")

write.csv(res, file.path(in_dir, "brms_mean_signed_slope_by_geomorphology.csv"), row.names = FALSE)
num <- vapply(res, is.numeric, logical(1)); res[num] <- lapply(res[num], round, 3)
print(res, row.names = FALSE)
cat("OK: wrote brms_mean_signed_slope_by_geomorphology.csv\n")
