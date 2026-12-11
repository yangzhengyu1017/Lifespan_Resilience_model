# ==============================================================================
# ZIB Cohort: Correlations Between Predicted Resilience and 14 IMAGEN-Aligned
# CANTAB Cognitive Measures
#
# Aligned Domains:
#   1. SWM (2): SWM between errors (SWMBE468), SWM strategy (SWMS)
#   2. RVP (1): RVP A' (RVPA)
#   3. PRM (1): PRM percent correct (PRMPCI)
#   4. CGT (6): quality of decision making (CGTDMQMT), risk adjustment (CGTRAJMT),
#               delay aversion (CGTDAVT), deliberation time (CGTDMDMT),
#               overall proportion bet (CGTOPBMT), risk taking (CGTRTKMT)
#   5. Functional proxies (4): AGN bias (EBTBP), AGN speed (EBTRTMDT),
#                              inhibitory control (SSTSSRT), fluid IQ (OTSPSFC)
# ==============================================================================

# Load required packages
suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(ggplot2)
})

# ==============================================================================
# 1. IMAGEN-to-ZIB CANTAB Cognitive Measure Mapping (14 Measures)
# ==============================================================================
imagen_to_zib_mapping <- list(
  # Direct 1:1 matched CANTAB measures (10)
  "SWM between errors"             = "SWMBE468",  # Spatial working memory between errors
  "SWM strategy"                   = "SWMS",      # Spatial working memory strategy
  "RVP a"                          = "RVPA",      # Sustained attention A'
  "PRM percent correct"            = "PRMPCI",    # Pattern recognition memory immediate accuracy
  "CGT quality of decision making" = "CGTDMQMT",  # Cambridge Gambling Task decision quality
  "CGT risk adjustment"            = "CGTRAJMT",  # Risk adjustment
  "CGT delay aversion"             = "CGTDAVT",   # Delay aversion
  "CGT deliberation time"          = "CGTDMDMT",  # Median deliberation time
  "CGT overall proportion bet"     = "CGTOPBMT",  # Overall proportion bet
  "CGT risk taking"                = "CGTRTKMT",  # Risk taking
  
  # Functional proxy measures (4)
  "AGN positive/negative bias"     = "EBTBP",     # Emotion bias (EBT)
  "AGN processing speed"           = "EBTRTMDT",  # Emotion response latency (EBT)
  "Inhibitory Control (Go/No-go)"  = "SSTSSRT",   # Stop-signal reaction time (SST)
  "IQ fluid (Proxy)"               = "OTSPSFC"    # Spatial planning / problem solving (OTS)
)

# Convert mapping to data frame
mapping_df <- tibble(
  IMAGEN_Metric = names(imagen_to_zib_mapping),
  CANTAB_Code   = unlist(imagen_to_zib_mapping, use.names = FALSE),
  Match_Type    = ifelse(seq_along(imagen_to_zib_mapping) <= 10, "1:1 Exact", "Functional Proxy")
)

target_cantab_cols <- unique(mapping_df$CANTAB_Code)

# File paths
cantab_file_path <- "/public/home/yangzy/Documents/Data/ZIB/cantab_core_measures_with_qc.xlsx"
out_dir          <- "~/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/ZIB_application"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

message(">>> Loading CANTAB cognitive dataset...")
cantab_raw <- read_excel(cantab_file_path, sheet = "CANTAB_Core_Data")

# Verify presence of all 14 target CANTAB columns
missing_cols <- setdiff(target_cantab_cols, colnames(cantab_raw))
if (length(missing_cols) > 0) {
  warning("Missing expected columns in CANTAB file: ", 
          paste(missing_cols, collapse = ", "))
}

# ==============================================================================
# 2. Clean Subject IDs and Merge Covariates
# ==============================================================================
message(">>> Cleaning subject IDs in prediction table...")

pred_resilience_clean <- predicted_ZIB_dat %>%
  mutate(
    id = as.character(as.numeric(str_extract(as.character(attribute_1), "\\d+"))),
    pred_resilience = as.numeric(pred_resilience_ZIB)
  ) %>%
  filter(!is.na(id), !is.na(pred_resilience)) %>%
  select(id, attribute_1_raw = attribute_1, pred_resilience_ZIB = pred_resilience)

covar_df <- zib_clean %>%
  mutate(
    id = as.character(as.numeric(str_extract(as.character(eid), "\\d+")))
  ) %>%
  filter(!is.na(id)) %>%
  select(id, age_BL, gender) %>%
  distinct(id, .keep_all = TRUE)

# ==============================================================================
# 3. CANTAB Quality Control Filtering and Visit Aggregation
# ==============================================================================
message(">>> Applying CANTAB QC filtering and visit aggregation...")

cantab_subj_level <- cantab_raw %>%
  filter(QC_Session_Pass == "PASS") %>%
  mutate(
    id = as.character(as.numeric(str_extract(as.character(`New Subject ID`), "\\d+")))
  ) %>%
  group_by(id) %>%
  summarise(
    across(any_of(target_cantab_cols), ~ if (all(is.na(.))) NA_real_ else mean(., na.rm = TRUE)),
    .groups = "drop"
  )

# ==============================================================================
# 4. Merge Resilience Scores, Covariates, and CANTAB Measures
# ==============================================================================
analysis_dat <- pred_resilience_clean %>%
  inner_join(cantab_subj_level, by = "id") %>%
  inner_join(covar_df, by = "id")

message(sprintf(">>> Merged dataset ready; sample size: N = %d", nrow(analysis_dat)))

# ==============================================================================
# 5. Pearson, Spearman, and Covariate-Adjusted Partial Correlations
# ==============================================================================
message(">>> Computing correlations and partial correlations (adjusted for age and gender)...")

results_list <- list()

for (i in 1:nrow(mapping_df)) {
  im_name <- mapping_df$IMAGEN_Metric[i]
  c_code  <- mapping_df$CANTAB_Code[i]
  m_type  <- mapping_df$Match_Type[i]
  
  if (c_code %in% colnames(analysis_dat)) {
    sub_df <- analysis_dat %>%
      select(pred_resilience = pred_resilience_ZIB, 
             cognition = all_of(c_code), 
             age = age_BL, 
             gender = gender) %>%
      na.omit()
    
    n_obs <- nrow(sub_df)
    
    if (n_obs >= 30) {
      # Pearson correlation
      p_test <- cor.test(sub_df$pred_resilience, sub_df$cognition, method = "pearson")
      # Spearman rank correlation
      s_test <- cor.test(sub_df$pred_resilience, sub_df$cognition, method = "spearman", exact = FALSE)
      # Partial correlation controlling for age and gender
      res_y <- residuals(lm(pred_resilience ~ age + gender, data = sub_df))
      res_x <- residuals(lm(cognition ~ age + gender, data = sub_df))
      pcor_test <- cor.test(res_y, res_x, method = "pearson")
      
      results_list[[c_code]] <- tibble(
        IMAGEN_Metric = im_name,
        CANTAB_Code   = c_code,
        Match_Type    = m_type,
        Sample_Size   = n_obs,
        Pearson_r     = round(as.numeric(p_test$estimate), 4),
        Pearson_p     = as.numeric(p_test$p.value),
        Spearman_rho  = round(as.numeric(s_test$estimate), 4),
        Spearman_p    = as.numeric(s_test$p.value),
        Partial_r     = round(as.numeric(pcor_test$estimate), 4),
        Partial_p     = as.numeric(pcor_test$p.value)
      )
    }
  }
}

final_results <- bind_rows(results_list)

# ------------------------------------------------------------------------------
# 6. Benjamini-Hochberg FDR Correction Across the 14 Measures
# ------------------------------------------------------------------------------
final_results <- final_results %>%
  mutate(
    Pearson_FDR_p = p.adjust(Pearson_p, method = "BH"),
    Partial_FDR_p = p.adjust(Partial_p, method = "BH"),
    Sig_Label = case_when(
      Partial_p < 0.001 ~ "***",
      Partial_p < 0.01  ~ "**",
      Partial_p < 0.05  ~ "*",
      TRUE              ~ "ns"
    )
  ) %>%
  # Order by match type and partial correlation p-value
  arrange(desc(Match_Type), Partial_p)

csv_out_path <- file.path(out_dir, "IMAGEN_Strict14_Resilience_Correlation_Results.csv")
message(sprintf(">>> Results output path: %s", csv_out_path))

# Print full 14-measure summary table
cat("\n=================== 14 IMAGEN-Aligned CANTAB Measures Summary ===================\n")
print(
  final_results %>%
    select(IMAGEN_Metric, CANTAB_Code, Match_Type, Partial_r, Partial_p, Partial_FDR_p, Sig_Label),
  n = 20
)

# ==============================================================================
# 7. Partial Correlation Lollipop Plot
# ==============================================================================

message(">>> Generating partial correlation lollipop plot...")


# ------------------------------------------------------------------------------
# 7.1 CANTAB code to display label mapping
# ------------------------------------------------------------------------------

zib_cantab_names <- c(
  # Direct 1:1 matched CANTAB measures (10)
  "SWMBE468" = "SWM between errors",
  "SWMS"     = "SWM strategy",
  "RVPA"     = "RVP a",
  "PRMPCI"   = "PRM percent correct immediate",
  "CGTDMQMT" = "CGT quality of decision making",
  "CGTRAJMT" = "CGT risk adjustment",
  "CGTDAVT"  = "CGT delay aversion",
  "CGTDMDMT" = "CGT deliberation time",
  "CGTOPBMT" = "CGT overall proportion bet",
  "CGTRTKMT" = "CGT risk taking",
  
  # Functional proxy measures (4)
  "EBTBP"    = "EBT bias (AGN bias)",
  "EBTRTMDT" = "EBT reaction time (AGN speed)",
  "SSTSSRT"  = "SST SSRT (inhibitory control)",
  "OTSPSFC"  = "OTS problems solved (fluid IQ)"
)


# ------------------------------------------------------------------------------
# 7.2 Prepare plotting data
# ------------------------------------------------------------------------------

plot_dat <- final_results %>%
  mutate(
    Display_Label = unname(zib_cantab_names[CANTAB_Code]),
    
    Partial_r = as.numeric(Partial_r),
    Partial_p = as.numeric(Partial_p),
    Partial_FDR_p = as.numeric(Partial_FDR_p),
    abs_Partial_r = abs(Partial_r)
  ) %>%
  filter(
    !is.na(Partial_r),
    is.finite(Partial_r)
  ) %>%
  arrange(desc(abs_Partial_r))


if (nrow(plot_dat) == 0) {
  stop("No valid partial correlation results available for plotting.")
}


rownames(plot_dat) <- NULL

plot_dat$x <- seq_len(nrow(plot_dat))


# Colors indicate the direction of partial correlations
point_cols <- ifelse(
  plot_dat$Partial_r > 0,
  "#B2182B",
  ifelse(
    plot_dat$Partial_r < 0,
    "#2166AC",
    "grey75"
  )
)


# Identify FDR-significant results
fdr_sig <- !is.na(plot_dat$Partial_FDR_p) &
  is.finite(plot_dat$Partial_FDR_p) &
  plot_dat$Partial_FDR_p < 0.05


max_abs_r <- max(
  plot_dat$abs_Partial_r,
  na.rm = TRUE
)


# Leave space above the tallest lollipop for significance markers
ymax <- if (max_abs_r == 0) {
  0.1
} else {
  max_abs_r * 1.25
}


# ------------------------------------------------------------------------------
# 7.3 Plotting function
# ------------------------------------------------------------------------------

draw_partial_corr_plot <- function() {
  
  oldpar <- par(no.readonly = TRUE)
  
  on.exit(
    par(oldpar),
    add = TRUE
  )
  
  par(
    mar = c(12, 5, 4, 2) + 0.1,
    xpd = FALSE
  )
  
  plot(
    NA,
    xlim = c(0.3, max(plot_dat$x) + 0.7),
    ylim = c(0, ymax),
    xaxt = "n",
    xlab = "",
    ylab = "Absolute partial correlation coefficient (|r|)",
    main = "Partial correlations with predicted resilience",
    cex.main = 1.2,
    cex.lab = 1
  )
  
  
  # Baseline
  abline(
    h = 0,
    col = "grey50",
    lwd = 1
  )
  
  
  # Lollipop stems
  segments(
    x0 = plot_dat$x,
    y0 = 0,
    x1 = plot_dat$x,
    y1 = plot_dat$abs_Partial_r,
    col = "grey80",
    lwd = 10
  )
  
  
  # Lollipop points
  points(
    x = plot_dat$x,
    y = plot_dat$abs_Partial_r,
    pch = 19,
    cex = 1.15,
    col = point_cols
  )
  
  
  # Mark FDR-significant results
  if (any(fdr_sig)) {
    text(
      x = plot_dat$x[fdr_sig],
      y = plot_dat$abs_Partial_r[fdr_sig] + ymax * 0.045,
      labels = "*",
      cex = 1.5,
      font = 2,
      col = "black"
    )
  }
  
  
  # Metric labels
  axis(
    side = 1,
    at = plot_dat$x,
    labels = plot_dat$Display_Label,
    las = 2,
    tick = FALSE,
    cex.axis = 0.78
  )
  
  
  # Legend
  legend(
    "topright",
    inset = 0.01,
    legend = c(
      "Positive correlation",
      "Negative correlation",
      "FDR < 0.05"
    ),
    col = c("#B2182B", "#2166AC", "black"),
    pch = c(19, 19, 8),
    lty = c(0, 0, 0),
    bty = "n",
    cex = 0.8
  )
}


# ------------------------------------------------------------------------------
# 7.4 Display plot
# ------------------------------------------------------------------------------

draw_partial_corr_plot()


# ------------------------------------------------------------------------------
# 7.5 Export PNG and PDF
# ------------------------------------------------------------------------------

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}


plot_width <- max(
  4.5,
  0.2 * nrow(plot_dat) + 2
)

plot_height <- 5


# Export PNG
png(
  filename = file.path(
    out_dir,
    "IMAGEN_Strict14_Resilience_Partial_Corr.png"
  ),
  width = plot_width,
  height = plot_height,
  units = "in",
  res = 300
)

draw_partial_corr_plot()

dev.off()


# Export PDF
pdf(
  file = file.path(
    out_dir,
    "IMAGEN_Strict14_Resilience_Partial_Corr.pdf"
  ),
  width = plot_width,
  height = plot_height
)

draw_partial_corr_plot()

dev.off()


cat(
  "PNG saved to:",
  file.path(
    out_dir,
    "IMAGEN_Strict14_Resilience_Partial_Corr.png"
  ),
  "\n"
)


cat(
  "PDF saved to:",
  file.path(
    out_dir,
    "IMAGEN_Strict14_Resilience_Partial_Corr.pdf"
  ),
  "\n"
)


message(">>> Partial correlation lollipop plot exported successfully.")