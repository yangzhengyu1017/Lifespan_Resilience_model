# ==============================================================================
# ZIB Cohort: Moderation of Trauma-Symptom Associations by Predicted Resilience
#
# Variables:
#   Predictors (X): CTQ total (childhood trauma), ASLEC total (recent stress)
#   Moderator (W):  pred_resilience_ZIB (UKB-derived predicted resilience)
#   Outcomes (Y):   PTSD-17 total score, BDI-21 total score
#   Covariates (C): age_BL, gender
# ==============================================================================

# Load required packages
suppressPackageStartupMessages({
  library(data.table)
  library(tidyverse)
  library(gridExtra)
  library(ggplot2)
})

# ==============================================================================
# 0. File Paths and Environment Setup
# ==============================================================================
zib_part1_path <- "/home1/ncproc/Normal_Cohort_Sep_2024/Scale/All/psytools_part1_code_2505_ing.csv"
zib_part2_path <- "/home1/ncproc/Normal_Cohort_Sep_2024/Scale/All/psytools_part2_code_2505_ing.csv"
resilience_path <- "~/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/ZIB_application/ZIB_predicted_resilience.csv"
out_dir        <- "~/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/ZIB_application"

# Check input file availability (falls back to synthetic data if absent)
USE_SIMULATION <- !(file.exists(zib_part1_path) && file.exists(resilience_path))

# ==============================================================================
# 1. Load Data and Filter Baseline Participants
# ==============================================================================
if (!USE_SIMULATION) {
  message(">>> Loading ZIB questionnaire data and predicted resilience scores...")
  part1_raw <- fread(zib_part1_path, data.table = FALSE)
  resilience_df <- fread(resilience_path, data.table = FALSE)
} else {
  message(">>> [Simulation mode] Input files not found; generating synthetic data...")
  set.seed(2026)
  n_sim <- 300
  sim_ids <- c(sprintf("ZIB_SUBJ_%04d", 1:260), sprintf("FU_SUBJ_%04d", 1:40))
  
  part1_raw <- data.frame(
    attribute_1 = sim_ids,
    Q1 = sample(17:26, n_sim, replace = TRUE),               # Age
    Q2 = sample(c(1, 2), n_sim, replace = TRUE),             # Gender: 1=male, 2=female
    check.names = FALSE
  )
  # CTQ: Q32[1] - Q32[28] (1-5)
  for (i in 1:28) part1_raw[[paste0("Q32[", i, "]")]] <- sample(1:5, n_sim, replace = TRUE)
  # ASLEC: Q81[1] - Q81[27] (0-5)
  for (i in 1:27) part1_raw[[paste0("Q81[", i, "]")]] <- sample(0:5, n_sim, replace = TRUE)
  # PTSD-17: Q76[1] - Q76[17] (1-5)
  for (i in 1:17) part1_raw[[paste0("Q76[", i, "]")]] <- sample(1:5, n_sim, replace = TRUE)
  # BDI-21: Q52 - Q72 (0-3)
  for (i in 52:72) part1_raw[[paste0("Q", i)]] <- sample(0:3, n_sim, replace = TRUE)
  
  # Synthetic predicted resilience scores
  resilience_df <- data.frame(
    attribute_1 = sim_ids,
    pred_resilience_ZIB = rnorm(n_sim, mean = 0, sd = 1)
  )
}

# ------------------------------------------------------------------------------
# Exclude follow-up records with "FU" prefix
# ------------------------------------------------------------------------------
n_before <- nrow(part1_raw)
part1_clean <- part1_raw %>% filter(!str_detect(attribute_1, "^FU"))
resilience_clean <- resilience_df %>% filter(!str_detect(attribute_1, "^FU"))
message(sprintf(">>> Excluded follow-up ('FU') records; retained baseline N = %d", nrow(part1_clean)))

# Merge predicted resilience scores
merged_data <- merge(part1_clean, resilience_clean, by = "attribute_1", all = FALSE)

# ==============================================================================
# 2. Compute Clinical Scale Totals and Covariates
# ==============================================================================
analysis_df <- data.frame(
  id = merged_data$attribute_1,
  age_BL = as.numeric(merged_data$Q1),
  gender = ifelse(merged_data$Q2 == 2, 0, ifelse(merged_data$Q2 == 1, 1, NA)), # 0=female, 1=male
  pred_resilience = as.numeric(merged_data$pred_resilience_ZIB),
  stringsAsFactors = FALSE
)

# ------------------------------------------------------------------------------
# (1) CTQ total score (25 clinical items; excludes 3 validity items: 10, 16, 22)
# ------------------------------------------------------------------------------
ctq_rev_cols <- paste0("Q32[", c(2, 5, 7, 13, 19, 26, 28), "]")
ctq_scored <- merged_data[, paste0("Q32[", 1:28, "]")]
for (col in ctq_rev_cols) {
  ctq_scored[[col]] <- 6 - as.numeric(ctq_scored[[col]]) # Reverse-code 5-point items
}

# 25 clinical CTQ item names
ctq_clinical_cols <- paste0("Q32[", c(1:9, 11:15, 17:21, 23:28), "]")
analysis_df$CTQ_Total <- rowSums(ctq_scored[, ctq_clinical_cols], na.rm = TRUE)

# ------------------------------------------------------------------------------
# (2) ASLEC total score (sum of 27 stressful life event items)
# ------------------------------------------------------------------------------
aslec_cols <- paste0("Q81[", 1:27, "]")
analysis_df$ASLEC_Total <- rowSums(
  sapply(merged_data[, aslec_cols], as.numeric), 
  na.rm = TRUE
)

# ------------------------------------------------------------------------------
# (3) PTSD-17 total score (sum of 17 symptom items)
# ------------------------------------------------------------------------------
ptsd_cols <- paste0("Q76[", 1:17, "]")
analysis_df$PTSD_Total <- rowSums(
  sapply(merged_data[, ptsd_cols], as.numeric), 
  na.rm = TRUE
)

# ------------------------------------------------------------------------------
# (4) BDI-21 total score (sum of 21 depressive symptom items)
# ------------------------------------------------------------------------------
bdi_cols <- paste0("Q", 52:72)
analysis_df$BDI_Total <- rowSums(
  sapply(merged_data[, bdi_cols], as.numeric), 
  na.rm = TRUE
)

# Retain complete cases
analysis_df <- na.omit(analysis_df)
message(sprintf(">>> Complete-case sample size for moderation analysis: N = %d", nrow(analysis_df)))

# Z-score standardize predictors, moderator, and outcomes
analysis_df <- analysis_df %>%
  mutate(
    CTQ_z        = as.numeric(scale(CTQ_Total)),
    ASLEC_z      = as.numeric(scale(ASLEC_Total)),
    Resilience_z = as.numeric(scale(pred_resilience)),
    PTSD_z       = as.numeric(scale(PTSD_Total)),
    BDI_z        = as.numeric(scale(BDI_Total))
  )

# ==============================================================================
# 3. Moderation Regression and Simple-Slope Helper Function
# ==============================================================================
# Simple-slope helper (Aiken & West, 1991)
calc_simple_slopes <- function(model, x_var, w_var) {
  co <- coef(model)
  vc <- vcov(model)
  df_res <- df.residual(model)
  
  # Match main-effect and interaction term names
  inter_name <- paste0(x_var, ":", w_var)
  if (!inter_name %in% names(co)) inter_name <- paste0(w_var, ":", x_var)
  
  b1 <- co[x_var]
  b3 <- co[inter_name]
  var_b1 <- vc[x_var, x_var]
  var_b3 <- vc[inter_name, inter_name]
  cov_b1_b3 <- vc[x_var, inter_name]
  
  levels <- c(-1, 0, 1) # Low (-1 SD), Mean (0), High (+1 SD)
  labels <- c("Low Resilience (-1 SD)", "Mean Resilience (Mean)", "High Resilience (+1 SD)")
  
  slopes_df <- data.frame()
  for (i in seq_along(levels)) {
    w_val <- levels[i]
    slope <- b1 + b3 * w_val
    se <- sqrt(var_b1 + (w_val^2) * var_b3 + 2 * w_val * cov_b1_b3)
    t_val <- slope / se
    p_val <- 2 * (1 - pt(abs(t_val), df = df_res))
    
    slopes_df <- rbind(slopes_df, data.frame(
      Level = labels[i],
      W_Value = w_val,
      Slope = slope,
      SE = se,
      t = t_val,
      p_value = p_val
    ))
  }
  return(slopes_df)
}

# ==============================================================================
# 4. Fit Four Moderation Models
# ==============================================================================
# Model 1: CTQ * Resilience -> PTSD
m1 <- lm(PTSD_z ~ CTQ_z * Resilience_z + age_BL + gender, data = analysis_df)
# Model 2: CTQ * Resilience -> BDI
m2 <- lm(BDI_z ~ CTQ_z * Resilience_z + age_BL + gender, data = analysis_df)
# Model 3: ASLEC * Resilience -> PTSD
m3 <- lm(PTSD_z ~ ASLEC_z * Resilience_z + age_BL + gender, data = analysis_df)
# Model 4: ASLEC * Resilience -> BDI
m4 <- lm(BDI_z ~ ASLEC_z * Resilience_z + age_BL + gender, data = analysis_df)

models_list <- list(
  "Model 1 (CTQ -> PTSD)"   = list(model = m1, x = "CTQ_z",   y = "PTSD_z", xlab = "Childhood Trauma (CTQ)", ylab = "PTSD Symptoms"),
  "Model 2 (CTQ -> BDI)"    = list(model = m2, x = "CTQ_z",   y = "BDI_z",  xlab = "Childhood Trauma (CTQ)", ylab = "Depression (BDI)"),
  "Model 3 (ASLEC -> PTSD)" = list(model = m3, x = "ASLEC_z", y = "PTSD_z", xlab = "Life Stress (ASLEC)",   ylab = "PTSD Symptoms"),
  "Model 4 (ASLEC -> BDI)"  = list(model = m4, x = "ASLEC_z", y = "BDI_z",  xlab = "Life Stress (ASLEC)",   ylab = "Depression (BDI)")
)

# Compile regression summary table
reg_results <- data.frame()
simple_slopes_all <- data.frame()

for (m_name in names(models_list)) {
  m_info <- models_list[[m_name]]
  fit <- m_info$model
  s <- summary(fit)
  
  # Interaction term name
  inter_term <- paste0(m_info$x, ":Resilience_z")
  if (!inter_term %in% rownames(s$coefficients)) inter_term <- paste0("Resilience_z:", m_info$x)
  
  # Extract interaction statistics
  b_int <- s$coefficients[inter_term, "Estimate"]
  se_int <- s$coefficients[inter_term, "Std. Error"]
  t_int <- s$coefficients[inter_term, "t value"]
  p_int <- s$coefficients[inter_term, "Pr(>|t|)"]
  r2 <- s$r.squared
  adj_r2 <- s$adj.r.squared
  
  reg_results <- rbind(reg_results, data.frame(
    Model = m_name,
    Predictor_X = m_info$x,
    Outcome_Y = m_info$y,
    Interaction_Beta = b_int,
    SE = se_int,
    t_value = t_int,
    p_value = p_int,
    R_squared = r2,
    Adj_R_squared = adj_r2
  ))
  
  # Simple slopes
  slopes <- calc_simple_slopes(fit, m_info$x, "Resilience_z")
  slopes$Model <- m_name
  simple_slopes_all <- rbind(simple_slopes_all, slopes)
}

cat("\n======================= Moderation Regression Summary =======================\n")
print(reg_results)

cat("\n======================= Simple-Slope Analysis Summary =======================\n")
print(simple_slopes_all[, c("Model", "Level", "Slope", "SE", "t", "p_value")])


# ==============================================================================
# 5. Plot moderation effects (Publication-ready 2 x 2 figure)
# ==============================================================================

plot_moderation <- function(m_info, title_label) {
  
  fit <- m_info$model
  x_col <- m_info$x
  y_col <- m_info$y
  
  # --------------------------------------------------------------------------
  # 1. Generate prediction grid
  # --------------------------------------------------------------------------
  
  x_seq <- seq(-2, 2, length.out = 100)
  
  grid_df <- expand.grid(
    x_val = x_seq,
    Resilience_z = c(-1, 0, 1),
    age_BL = mean(analysis_df$age_BL, na.rm = TRUE),
    gender = 0
  )
  
  colnames(grid_df)[1] <- x_col
  
  # --------------------------------------------------------------------------
  # 2. Calculate predictions and 95% confidence intervals
  # --------------------------------------------------------------------------
  
  preds <- predict(
    fit,
    newdata = grid_df,
    interval = "confidence",
    level = 0.95
  )
  
  grid_df$fit <- preds[, "fit"]
  grid_df$lwr <- preds[, "lwr"]
  grid_df$upr <- preds[, "upr"]
  
  # --------------------------------------------------------------------------
  # 3. Define resilience levels
  # --------------------------------------------------------------------------
  
  grid_df$Resilience_Level <- factor(
    grid_df$Resilience_z,
    levels = c(-1, 0, 1),
    labels = c("-1 SD", "Mean", "+1 SD")
  )
  
  # --------------------------------------------------------------------------
  # 4. Extract interaction p-value
  # --------------------------------------------------------------------------
  
  coef_table <- summary(fit)$coefficients
  
  interaction_term <- paste0(x_col, ":Resilience_z")
  
  if (!interaction_term %in% rownames(coef_table)) {
    interaction_term <- paste0("Resilience_z:", x_col)
  }
  
  p_interaction <- coef_table[
    interaction_term,
    "Pr(>|t|)"
  ]
  
  p_label <- if (p_interaction < 0.001) {
    "Interaction p < 0.001"
  } else {
    paste0(
      "Interaction p = ",
      sprintf("%.3f", p_interaction)
    )
  }
  
  # --------------------------------------------------------------------------
  # 5. Build ggplot panel
  # --------------------------------------------------------------------------
  
  moderation_colors <- c(
    "-1 SD" = "#0072B2",
    "Mean" = "#333333",
    "+1 SD" = "#D55E00"
  )
  
  p <- ggplot(
    grid_df,
    aes(
      x = .data[[x_col]],
      y = fit,
      color = Resilience_Level,
      fill = Resilience_Level,
      linetype = Resilience_Level
    )
  ) +
    
    geom_ribbon(
      aes(
        ymin = lwr,
        ymax = upr
      ),
      alpha = 0.12,
      color = NA
    ) +
    
    geom_line(
      linewidth = 1
    ) +
    
    scale_color_manual(
      values = moderation_colors,
      breaks = c("-1 SD", "Mean", "+1 SD")
    ) +
    
    scale_fill_manual(
      values = moderation_colors,
      breaks = c("-1 SD", "Mean", "+1 SD")
    ) +
    
    scale_linetype_manual(
      values = c(
        "-1 SD" = "solid",
        "Mean" = "dashed",
        "+1 SD" = "solid"
      ),
      breaks = c("-1 SD", "Mean", "+1 SD")
    ) +
    
    labs(
      title = title_label,
      subtitle = p_label,
      x = paste0(m_info$xlab, " (Z-Score)"),
      y = paste0(m_info$ylab, " (Z-Score)"),
      color = NULL,
      fill = NULL,
      linetype = NULL
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      plot.title = element_text(size = 13),
      plot.subtitle = element_text(size = 10),
      axis.title = element_text(size = 11),
      axis.text = element_text(
        size = 10,
        color = "black"
      ),
      legend.position = "bottom",
      legend.text = element_text(size = 10),
      plot.margin = margin(8, 8, 8, 8)
    )
  
  return(p)
}


# ------------------------------------------------------------------------------
# 5.1 Generate four moderation plots
# ------------------------------------------------------------------------------

p1 <- plot_moderation(
  models_list[[1]],
  "A. CTQ × Resilience on PTSD"
)

p2 <- plot_moderation(
  models_list[[2]],
  "B. CTQ × Resilience on Depression"
)

p3 <- plot_moderation(
  models_list[[3]],
  "C. ASLEC × Resilience on PTSD"
)

p4 <- plot_moderation(
  models_list[[4]],
  "D. ASLEC × Resilience on Depression"
)


# ------------------------------------------------------------------------------
# 5.2 Combine plots into a 2 x 2 layout
# ------------------------------------------------------------------------------

combined_plot <- grid.arrange(
  p1, p2,
  p3, p4,
  ncol = 2
)


# ------------------------------------------------------------------------------
# 5.3 Display plot
# ------------------------------------------------------------------------------

print(combined_plot)

# ==============================================================================
# 6. Save analysis results and figures
# ==============================================================================

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

# ------------------------------------------------------------------------------
# 6.1 Save regression results
# ------------------------------------------------------------------------------

write.csv(
  reg_results,
  file.path(out_dir, "Moderation_Regression_Summary.csv"),
  row.names = FALSE
)

write.csv(
  simple_slopes_all,
  file.path(out_dir, "Simple_Slopes_Summary.csv"),
  row.names = FALSE
)

# ------------------------------------------------------------------------------
# 6.2 Save high-resolution figure
# ------------------------------------------------------------------------------

# 2 x 2 panel canvas dimensions (6.67 x 8 in)

ggsave(
  filename = file.path(
    out_dir,
    "Moderation_Interaction_Plots.png"
  ),
  plot = combined_plot,
  width = 8,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = file.path(
    out_dir,
    "Moderation_Interaction_Plots.pdf"
  ),
  plot = combined_plot,
  width = 8,
  height = 8,
  units = "in",
  device = "pdf",
  bg = "white"
)

# ------------------------------------------------------------------------------
# 6.3 Print output paths
# ------------------------------------------------------------------------------

message(
  "Regression results saved to: ",
  file.path(out_dir, "Moderation_Regression_Summary.csv")
)

message(
  "Simple slopes saved to: ",
  file.path(out_dir, "Simple_Slopes_Summary.csv")
)

message(
  "Moderation plots saved to: ",
  file.path(out_dir, "Moderation_Interaction_Plots.png")
)

message(
  "Moderation plots saved to: ",
  file.path(out_dir, "Moderation_Interaction_Plots.pdf")
)