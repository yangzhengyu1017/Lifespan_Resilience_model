# ==============================================================================
# IMAGEN: Personality and Cognitive Comparison (Model-Resilient vs. Vulnerable)
# ==============================================================================

score_file <- "/home1/yangzy/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/IMAGEN_resilience_model_scores.csv"
behavior_file <- "/home1/yangzy/IMAGEN_PRS_group_analysis/TableS10_behavior_long.csv"
cova_file <- "/home1/yangzy/IMAGEN_PRS_group_analysis/IMAGEN_Cova_subject_jia.csv"
out_dir <- "/home1/yangzy/IMAGEN_PRS_group_analysis"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

id_norm <- function(x) {
  x <- sub("^0+", "", as.character(x))
  x[x == ""] <- "0"
  x
}

scores <- read.csv(score_file, stringsAsFactors = FALSE, check.names = FALSE)
names(scores)[1] <- "eid"
scores$eid <- id_norm(scores$eid)
scores <- scores[scores$Model_resilience %in% c(1, 2), c("eid", "Model_resilience")]
scores$group <- factor(scores$Model_resilience, levels = c(1, 2),
                       labels = c("Resilient", "Vulnerable"))

cova <- read.csv(cova_file, stringsAsFactors = FALSE, check.names = FALSE)
names(cova)[1] <- "eid"
cova$eid <- id_norm(cova$eid)
cova_cols <- c("Handedness", paste0("Site", 1:6), "Gender")
stopifnot(all(cova_cols %in% names(cova)))
cova <- cova[, c("eid", cova_cols)]

beh <- read.csv(behavior_file, stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(all(c("behavior_name", "eid", "value") %in% names(beh)))
beh$eid <- id_norm(beh$eid)
beh$value <- suppressWarnings(as.numeric(beh$value))

metric_patterns <- c(
  "AGN positive correct RT" = "Cognitive-agn_mean_correct_latency_positive$",
  "AGN negative omission errors" = "Cognitive-agn_total_omissions_negative$",
  "AGN positive omission errors" = "Cognitive-agn_total_omissions_positive$",
  "CGT delay aversion" = "Cognitive-cgt_delay_aversion$",
  "CGT deliberation time" = "Cognitive-cgt_deliberation_time$",
  "CGT overall proportion bet" = "Cognitive-cgt_overall_proportion_bet$",
  "CGT quality of decision making" = "Cognitive-cgt_quality_of_decision_making$",
  "CGT risk adjustment" = "Cognitive-cgt_risk_adjustment$",
  "CGT risk taking" = "Cognitive-cgt_risk_taking$",
  "Delay discounting Smallk" = "Cognitive-Smallk_BL$",
  "Delay discounting Mediumk" = "Cognitive-Mediumk_BL$",
  "Delay discounting Largek" = "Cognitive-Largek_BL$",
  "Delay discounting Overallk" = "Cognitive-Overallk_BL$",
  "Delay discounting Geomeank" = "Cognitive-Geomeank_BL$",
  "PRM percent correct" = "Cognitive-prm_percent_correct$",
  "RVP a" = "Cognitive-rvp_a$",
  "SWM between errors" = "Cognitive-swm_between_errors$",
  "SWM strategy" = "Cognitive-swm_strategy$",
  "IQ fluid" = "IQ.*(fluen|fluid)",
  "IQ verbal" = "IQ.*verbal",
  "TCI disorderliness" = "Cognitive-TCI_disorderliness$",
  "TCI impulsivity" = "Cognitive-TCI_impoulsive$",
  "TCI reserve" = "Cognitive-TCI_reserve$",
  "TCI total" = "Cognitive-TCI_total$",
  "SURPS Anxiety" = "Enviroment-SURPS_Anxiety$",
  "SURPS Impulsivity" = "Enviroment-SURPS_Impulsivity$",
  "SURPS Negative Thinking" = "Enviroment-SURPS_Negative_Thinking$",
  "SURPS Sensation Seeking" = "Enviroment-SURPS_Sensation_Seeking$"
)

one_metric <- function(label, pattern) {
  source_names <- unique(beh$behavior_name[grepl(pattern, beh$behavior_name,
                                                 ignore.case = TRUE, perl = TRUE)])
  if (!length(source_names)) {
    warning("No source behavior matched: ", label)
    return(data.frame(metric = character(), eid = character(), value = numeric(),
                      source_behavior = character(), stringsAsFactors = FALSE))
  }
  z <- beh[beh$behavior_name %in% source_names, c("eid", "value", "behavior_name")]
  z <- z[!is.na(z$value), ]
  z <- aggregate(value ~ eid, data = z, FUN = mean)
  z$metric <- label
  z$source_behavior <- paste(source_names, collapse = " | ")
  z[c("metric", "eid", "value", "source_behavior")]
}

metric_data <- do.call(rbind, Map(one_metric, names(metric_patterns), unname(metric_patterns)))
dat <- merge(metric_data, scores, by = "eid")
dat <- merge(dat, cova, by = "eid")

run_one <- function(z) {
  model_vars <- c("value", "group", cova_cols)
  z <- z[complete.cases(z[, model_vars]), ]
  x <- z$value[z$group == "Resilient"]
  y <- z$value[z$group == "Vulnerable"]
  if (length(x) < 2 || length(y) < 2 || length(unique(z$value)) < 2) {
    return(data.frame(n_resilient = length(x), n_vulnerable = length(y),
                      mean_resilient = mean(x), mean_vulnerable = mean(y),
                      beta_vulnerable_minus_resilient = NA_real_,
                      t = NA_real_, df = NA_real_, p = NA_real_))
  }
  fit <- lm(value ~ group + Handedness + Site1 + Site2 + Site3 + Site4 + Site5 + Site6 + Gender,
            data = z)
  co <- summary(fit)$coefficients
  term <- "groupVulnerable"
  if (!term %in% rownames(co)) stop("Group coefficient not found in adjusted model")
  data.frame(n_resilient = length(x), n_vulnerable = length(y),
             mean_resilient = mean(x), mean_vulnerable = mean(y),
             beta_vulnerable_minus_resilient = unname(co[term, "Estimate"]),
             t = -unname(co[term, "t value"]),
             df = fit$df.residual,
             p = unname(co[term, "Pr(>|t|)"]))
}

results <- do.call(rbind, lapply(names(metric_patterns), function(label) {
  z <- dat[dat$metric == label, ]
  out <- run_one(z)
  out$metric <- label
  out$source_behavior <- if (nrow(z)) paste(unique(z$source_behavior), collapse = " | ") else NA_character_
  out
}))
results <- results[, c("metric", "source_behavior", "n_resilient", "n_vulnerable",
                       "mean_resilient", "mean_vulnerable", "t", "df", "p")]
results$p_fdr <- p.adjust(results$p, method = "BH")
results$direction <- ifelse(is.na(results$t), "Not estimable",
                            ifelse(results$t > 0, "Resilient > Vulnerable", "Resilient < Vulnerable"))
results$nominal_p05 <- !is.na(results$p) & results$p < 0.05
results$fdr_p05 <- !is.na(results$p_fdr) & results$p_fdr < 0.05
write.csv(results, file.path(out_dir, "cognition_tci_surps_resilient_vs_vulnerable_statistics.csv"), row.names = FALSE)

# Horizontal lollipop plot: blue = positive t, red = negative t.
plot_dat <- results[order(results$t, na.last = TRUE), ]
plot_dat$metric <- factor(plot_dat$metric, levels = plot_dat$metric)
plot_dat$domain <- ifelse(grepl("^(TCI|SURPS)", as.character(plot_dat$metric)),
                          "Personality", "Cognitive function")
tmax <- max(abs(plot_dat$t), na.rm = TRUE)
if (!is.finite(tmax)) tmax <- 2
xlim <- max(2.2, ceiling(tmax * 1.15 * 10) / 10)
draw_plot <- function(file, device) {
  plot_width <- 11
  plot_height <- max(11, 0.28 * nrow(plot_dat) + 5)
  if (identical(device, png)) {
    png(file, width = plot_width, height = plot_height, units = "in", res = 300)
  } else {
    pdf(file, width = plot_width, height = plot_height)
  }
  oldpar <- par(no.readonly = TRUE)
  on.exit({par(oldpar); dev.off()}, add = TRUE)
  par(mfrow = c(2, 1), mar = c(4, 19, 3, 2) + 0.1, oma = c(1, 0, 3, 0))
  
  draw_panel <- function(z, panel_title, show_xlab = TRUE) {
    z <- z[!is.na(z$t), ]
    yy <- seq_len(nrow(z))
    plot(z$t, yy, type = "n", xlim = c(-xlim, xlim), ylim = c(0.5, nrow(z) + 0.5),
         yaxt = "n", xlab = if (show_xlab) "Covariate-adjusted t statistic (Resilient - Vulnerable)" else "",
         ylab = "", main = panel_title)
    abline(v = c(-1.96, 1.96), lty = 2, lwd = 1, col = "grey40")
    segments(0, yy, z$t, yy, col = "grey60", lwd = 2)
    cols <- ifelse(z$t >= 0, "#2166AC", "#B2182B")
    points(z$t, yy, pch = 19, cex = 1.2, col = cols)
    axis(2, at = yy, labels = as.character(z$metric), las = 1, cex.axis = 0.72)
    if (show_xlab) {
      legend("topright", legend = c("Positive T", "Negative T", "|T| = 1.96"),
             col = c("#2166AC", "#B2182B", "grey40"), pch = c(19, 19, NA),
             lty = c(NA, NA, 2), bty = "n", cex = 0.8)
    }
  }
  
  draw_panel(plot_dat[plot_dat$domain == "Cognitive function", ], "Cognitive function")
  draw_panel(plot_dat[plot_dat$domain == "Personality", ], "Personality: TCI and SURPS")
  mtext("Covariate-adjusted resilient versus vulnerable group differences",
        outer = TRUE, cex = 1.25, font = 2)
}
draw_plot(file.path(out_dir, "cognition_tci_surps_resilient_vs_vulnerable_lollipop.pdf"), pdf)
draw_plot(file.path(out_dir, "cognition_tci_surps_resilient_vs_vulnerable_lollipop.png"), png)

cat("ANALYSIS_COMPLETE_ADJUSTED\n")
cat("n_metrics:", nrow(results), "\n")
cat("raw_p05:", sum(results$nominal_p05), "\n")
cat("fdr_p05:", sum(results$fdr_p05), "\n")

# ============================================================
# Lollipop plot: Resilient vs. Vulnerable
# Personality on the left, Cognitive function on the right
# ============================================================

# ------------------------------------------------------------
# 1. Check input data
# ------------------------------------------------------------

if (!exists("results")) {
  stop("The data frame 'results' does not exist.")
}

required_cols <- c("metric", "t")

if (!all(required_cols %in% colnames(results))) {
  stop("The 'results' data frame must contain columns: metric and t.")
}

# Keep the original results unchanged
plot_dat <- results

# Ensure t statistics are numeric
plot_dat$t <- as.numeric(as.character(plot_dat$t))

# Remove rows with missing metric names
plot_dat <- plot_dat[
  !is.na(plot_dat$metric) & nzchar(as.character(plot_dat$metric)),
]

# ------------------------------------------------------------
# 2. Define domains
# ------------------------------------------------------------

# TCI and SURPS measures are classified as Personality.
# All other measures are classified as Cognitive function.

plot_dat$domain <- ifelse(
  grepl("^(TCI|SURPS)", as.character(plot_dat$metric)),
  "Personality",
  "Cognitive function"
)

# Absolute t statistics determine the height of the lollipops
plot_dat$abs_t <- abs(plot_dat$t)

# ------------------------------------------------------------
# 3. Sort measures within each domain
# ------------------------------------------------------------

# IMPORTANT:
# Personality must come first to appear on the left.

plot_dat$domain <- factor(
  plot_dat$domain,
  levels = c("Personality", "Cognitive function")
)

plot_dat <- plot_dat[
  order(
    plot_dat$domain,
    -plot_dat$abs_t,
    na.last = TRUE
  ),
]

# Reset row names
rownames(plot_dat) <- NULL

# ------------------------------------------------------------
# 4. Assign x-coordinates
# ------------------------------------------------------------

# Identify rows belonging to each domain
per_idx <- which(plot_dat$domain == "Personality")
cog_idx <- which(plot_dat$domain == "Cognitive function")

# Number of measures in each domain
n_per <- length(per_idx)
n_cog <- length(cog_idx)

if (n_per == 0 || n_cog == 0) {
  stop(
    paste0(
      "One domain contains no measures. ",
      "Please check the metric names and domain classification."
    )
  )
}

# Initialize x-coordinates
plot_dat$x <- NA_real_

# Personality: left side
plot_dat$x[per_idx] <- seq_len(n_per)

# Cognitive function: right side, separated by a gap
plot_dat$x[cog_idx] <- n_per + 3 + seq_len(n_cog)

# Calculate centers for domain labels
per_center <- mean(plot_dat$x[per_idx])
cog_center <- mean(plot_dat$x[cog_idx])

# Vertical separator between the two domains
separator_x <- n_per + 1.5

# ------------------------------------------------------------
# 5. Define colors according to the direction of the effect
# ------------------------------------------------------------

# t > 0: Resilient > Vulnerable
# t < 0: Resilient < Vulnerable

point_cols <- ifelse(
  is.na(plot_dat$t),
  "grey75",
  ifelse(
    plot_dat$t > 0,
    "#B2182B",
    ifelse(
      plot_dat$t < 0,
      "#2166AC",
      "grey75"
    )
  )
)

# ------------------------------------------------------------
# 6. Determine y-axis limits
# ------------------------------------------------------------

valid <- !is.na(plot_dat$abs_t) & is.finite(plot_dat$abs_t)

if (!any(valid)) {
  stop("No valid t statistics are available for plotting.")
}

max_abs_t <- max(plot_dat$abs_t[valid])

# Leave sufficient space above the tallest lollipop
ymax <- max(2.5, max_abs_t * 1.18)

# ------------------------------------------------------------
# 7. Define plotting function
# ------------------------------------------------------------

draw_plot <- function() {
  
  # Estimate the required plotting dimensions
  plot_width <- max(15, 0.42 * nrow(plot_dat) + 4)
  plot_height <- 7.5
  
  oldpar <- par(no.readonly = TRUE)
  
  on.exit(
    par(oldpar),
    add = TRUE
  )
  
  # Leave sufficient room for rotated metric labels
  par(
    mar = c(12, 5, 4, 2) + 0.1,
    xpd = FALSE
  )
  
  # Initialize an empty plot
  plot(
    NA,
    xlim = c(0.3, max(plot_dat$x) + 0.7),
    ylim = c(0, ymax),
    xaxt = "n",
    xlab = "",
    ylab = "Absolute covariate-adjusted t statistic (|t|)",
    main = "Resilient versus vulnerable group differences",
    cex.main = 1.2,
    cex.lab = 1
  )
  
  # Baseline
  abline(
    h = 0,
    col = "grey50",
    lwd = 1
  )
  
  # Reference line at |t| = 1.96
  abline(
    h = 1.96,
    lty = 2,
    lwd = 1,
    col = "grey80"
  )
  
  # Separator between Personality and Cognitive function
  abline(
    v = separator_x,
    col = "grey85",
    lwd = 1
  )
  
  # Draw lollipop stems
  segments(
    x0 = plot_dat$x[valid],
    y0 = 0,
    x1 = plot_dat$x[valid],
    y1 = plot_dat$abs_t[valid],
    col = "grey80",
    lwd = 10
  )
  
  # Draw points
  points(
    x = plot_dat$x[valid],
    y = plot_dat$abs_t[valid],
    pch = 19,
    cex = 1.15,
    col = point_cols[valid]
  )
  
  # Add metric names along the x-axis
  axis(
    side = 1,
    at = plot_dat$x,
    labels = as.character(plot_dat$metric),
    las = 2,
    tick = FALSE,
    cex.axis = 0.78
  )
  
  # Domain label: Personality on the LEFT
  mtext(
    "PERSONALITY",
    side = 1,
    at = per_center,
    line = 9.5,
    cex = 0.9,
    font = 2,
    col = "grey30"
  )
  
  # Domain label: Cognitive function on the RIGHT
  mtext(
    "COGNITIVE FUNCTION",
    side = 1,
    at = cog_center,
    line = 9.5,
    cex = 0.9,
    font = 2,
    col = "grey30"
  )
  
  # Legend
  legend(
    "topright",
    inset = 0.01,
    legend = c(
      "Resilient > Vulnerable",
      "Resilient < Vulnerable",
      "|t| = 1.96 reference"
    ),
    col = c(
      "#B2182B",
      "#2166AC",
      "grey80"
    ),
    pch = c(19, 19, NA),
    lty = c(NA, NA, 2),
    bty = "n",
    cex = 0.8
  )
}

# ------------------------------------------------------------
# 8. Display plot
# ------------------------------------------------------------

draw_plot()


# ------------------------------------------------------------
# 9. Export PNG and PDF
# ------------------------------------------------------------

# Output directory
output_dir <- "/home1/yangzy/IMAGEN_PRS_group_analysis"

# Calculate figure dimensions
plot_width <- max(8, 0.22 * nrow(plot_dat) + 2)
plot_height <- 5

# Export PNG (300 dpi)
png(
  filename = file.path(output_dir, "Resilient_vs_Vulnerable_cog_personality.png"),
  width = plot_width,
  height = plot_height,
  units = "in",
  res = 300
)

draw_plot()
dev.off()

# Export PDF (vector format)
pdf(
  file = file.path(output_dir, "Resilient_vs_Vulnerable_cog_personality.pdf"),
  width = plot_width,
  height = plot_height
)

draw_plot()
dev.off()

# Print output paths
cat("PNG saved to:", file.path(output_dir, "Resilient_vs_Vulnerable.png"), "\n")
cat("PDF saved to:", file.path(output_dir, "Resilient_vs_Vulnerable.pdf"), "\n")


# ==============================================================================
# Compute Cohen's d for Each Metric and Summarize FDR-Significant Results
# ==============================================================================

# 1. Compute Cohen's d from t-statistics and degrees of freedom (d = 2 * t / sqrt(df))
results$cohens_d <- (2 * results$t) / sqrt(results$df)

# 2. Export updated CSV with Cohen's d
write.csv(results, file.path(out_dir, "cognition_tci_surps_resilient_vs_vulnerable_statistics_with_cohens_d.csv"), row.names = FALSE)

# 3. Filter FDR-significant metrics (p_fdr < 0.05)
fdr_significant <- results[!is.na(results$p_fdr) & results$p_fdr < 0.05, ]

# 4. Print summary report
cat("\n========================================================\n")
cat("          COHEN'S D EFFECT SIZES & FDR-SIGNIFICANT RESULTS          \n")
cat("========================================================\n")
cat(sprintf("Total metrics evaluated: %d\n", nrow(results)))
cat(sprintf("FDR-significant metrics (p_fdr < 0.05): %d\n", nrow(fdr_significant)))

if (nrow(fdr_significant) > 0) {
  cat("\nFDR-significant metrics and Cohen's d:\n")
  print(fdr_significant[, c("metric", "t", "p", "p_fdr", "cohens_d")])
  
  # Report Cohen's d range across FDR-significant metrics
  min_d <- min(fdr_significant$cohens_d, na.rm = TRUE)
  max_d <- max(fdr_significant$cohens_d, na.rm = TRUE)
  
  cat(sprintf("\n[Summary] Cohen's d range across FDR-significant metrics: %.2f to %.2f\n", min_d, max_d))
} else {
  cat("\n[Note] No metrics survived FDR correction (p_fdr < 0.05).\n")
  
  # Report nominal p < 0.05 range as reference
  nom_significant <- results[!is.na(results$p) & results$p < 0.05, ]
  if (nrow(nom_significant) > 0) {
    min_d_nom <- min(nom_significant$cohens_d, na.rm = TRUE)
    max_d_nom <- max(nom_significant$cohens_d, na.rm = TRUE)
    cat(sprintf("(Reference) Cohen's d range across nominally significant metrics (p < 0.05): %.2f to %.2f\n", min_d_nom, max_d_nom))
  }
}
cat("========================================================\n")