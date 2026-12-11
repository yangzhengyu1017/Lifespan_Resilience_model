# ==============================================================================
# CSGC (PKU) Cohort: Cross-Cohort Resilience Model Application and Longitudinal
# Linear Mixed-Effects Model (LMM) Analysis of Depression (PHQ-9) Trajectories
#
# Workflow:
#   1. Retrain 14-feature UKB PLSR resilience model (excluding 5 CTQ items).
#   2. Apply model to CSGC cohort and stratify trauma-exposed participants.
#   3. Fit longitudinal LMMs from FU1 through MAX_FU (adjusting for baseline PHQ-9):
#      - Analysis 1: Trauma vs. Non-Trauma among baseline-healthy participants.
#      - Analysis 2: High-Resilience Trauma (top tertile) vs. Low-Resilience Trauma
#        (bottom tertile) vs. Non-Trauma Healthy Controls (HC), with random
#        participant intercepts (1 | eid).
#   4. Export model summaries, EMM & slope contrasts, and aligned trajectory figures.
# ==============================================================================

# 0. Configuration and Packages ------------------------------------------------
MAX_FU <- 4

library(tidyverse)
library(data.table)
library(readxl)
library(pls)
library(lme4)
library(lmerTest)
library(emmeans)
library(ggpubr)

# 1. File Paths ----------------------------------------------------------------
ukb_data_path  <- "~/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/UKB_dat_for_resilience_model_1224.csv"
pku_excel_path <- "/public/home/yangzy/Documents/Data/PKU_addiction/PKU_resilience.xlsx"
out_dir        <- paste0("~/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/LMM_FU", MAX_FU, "_Trauma_Resilience_Analysis")

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ==============================================================================
# Step 1: Retrain 14-Feature UKB PLSR Model (Excluding 5 CTQ Dimensions)
# ==============================================================================
message(sprintf(">>> [1/5] Retraining 14-feature UKB PLSR model (MAX_FU = FU%d)...", MAX_FU))

predictors_no_ctq <- c(
  "gender", "age_BL",
  "Been_In_Confiding_Relationship_FU1", "Belittlement_Adult_FU1",
  "Social_Freq_Visits_BL", "Social_Able_Confide_BL", "Num_social_activity",
  "MET_Minutes_Per_Week_Moderate_Activity_BL", "Morning_Evening_Person_BL",
  "Big5_warmth", "Big5_diligence", "Big5_nervousness", "Big5_curiosity", "Big5_sociability"
)

ukb_raw <- fread(ukb_data_path)

UKB_train_dat <- ukb_raw %>%
  select(eid, all_of(predictors_no_ctq), self_resilience) %>%
  na.omit()

X_train_mat    <- as.matrix(UKB_train_dat[, ..predictors_no_ctq])
Y_train_mat    <- as.matrix(UKB_train_dat[["self_resilience"]])
X_train_scaled <- scale(X_train_mat)

set.seed(123)
plsr_ukb <- plsr(
  Y_train_mat ~ X_train_scaled,
  ncomp = length(predictors_no_ctq),
  scale = FALSE,
  validation = "CV"
)

ncomp_opt  <- selectNcomp(plsr_ukb, method = "randomization", plot = FALSE)
best_ncomp <- ifelse(is.na(ncomp_opt) || ncomp_opt < 1, 4, ncomp_opt)

final_ukb_model <- plsr(
  Y_train_mat ~ X_train_scaled,
  ncomp = best_ncomp,
  scale = FALSE,
  validation = "none"
)

message("    UKB 14-feature PLSR model complete; optimal components: ", best_ncomp)

# ==============================================================================
# Step 2: Load CSGC Data, Score PHQ-9, Define Trauma Groups, and Predict Resilience
# ==============================================================================
message(">>> [2/5] Loading CSGC/PKU cohort data...")

pku_raw <- read_excel(pku_excel_path)

# 1. Score FU6 PHQ-9 items
phq_fu6_cols  <- colnames(pku_raw)[205:213]
phq_map       <- c("A.完全没有" = 0, "B.有几天" = 1, "C.一半以上时间" = 2, "D.几乎每天" = 3)
phq_fu6_mat   <- sapply(pku_raw[, phq_fu6_cols], function(x) phq_map[as.character(x)])
phq_fu6_score <- ifelse(rowSums(is.na(phq_fu6_mat)) > 0, NA_real_, rowSums(phq_fu6_mat))

# 2. Compute EMBU parental harshness/rejection mean
embu_cols <- c(
  "84.2、用体罚的方式管教我:母亲", "84.2、用体罚的方式管教我:父亲",
  "88.6、当我不听话时会打我:母亲", "88.6、当我不听话时会打我:父亲",
  "95.13、当我举止失礼时会冲我大喊大叫:母亲", "95.13、当我举止失礼时会冲我大喊大叫:父亲",
  "98.16、朝我大发雷霆:母亲", "98.16、朝我大发雷霆:父亲",
  "105.23、为使我进步，会骂我或批评我:母亲", "105.23、为使我进步，会骂我或批评我:父亲",
  "108.26、用威胁的方式来惩罚我，而且没有或很少有正当理由:母亲", "108.26、用威胁的方式来惩罚我，而且没有或很少有正当理由:父亲",
  "112.30、当我的行为不符合他们的期望时会骂我和批评我:母亲", "112.30、当我的行为不符合他们的期望时会骂我和批评我:父亲",
  "114.32、当我举止失礼时会扇我耳光:母亲", "114.32、当我举止失礼时会扇我耳光:父亲"
)
pku_belittlement <- pku_raw %>%
  select(all_of(embu_cols)) %>%
  mutate(across(everything(), ~ as.numeric(na_if(as.character(.), "error")))) %>%
  rowMeans(na.rm = TRUE)

# 3. Assemble wide-format CSGC dataset across all 7 waves (PHQ-9 only)
pku_df <- tibble(
  eid = as.character(pku_raw[[1]]),

  gender = ifelse(pku_raw[[2]] == 1, 1, ifelse(pku_raw[[2]] == 2, 0, NA)),
  age_BL = as.numeric(pku_raw[[4]]),
  Been_In_Confiding_Relationship_FU1        = as.numeric(pku_raw[[10]]),
  Belittlement_Adult_FU1                    = pku_belittlement,
  Social_Freq_Visits_BL                     = as.numeric(pku_raw[[7]]) + as.numeric(pku_raw[[8]]),
  Social_Able_Confide_BL                    = as.numeric(pku_raw[[5]]),
  Num_social_activity                       = as.numeric(pku_raw[[40]]),
  MET_Minutes_Per_Week_Moderate_Activity_BL = as.numeric(pku_raw[["基线日常活动评分"]]),
  Morning_Evening_Person_BL                 = 5 - as.numeric(pku_raw[[109]]),
  Big5_warmth      = as.numeric(pku_raw[["宜人型"]]),
  Big5_diligence   = as.numeric(pku_raw[["认真型"]]),
  Big5_nervousness = as.numeric(pku_raw[["神经质"]]),
  Big5_curiosity   = as.numeric(pku_raw[["开放型"]]),
  Big5_sociability = as.numeric(pku_raw[["外向型"]]),

  ctq_ea = as.numeric(pku_raw[["情感虐待"]]),
  ctq_pa = as.numeric(pku_raw[["躯体虐待"]]),
  ctq_sa = as.numeric(pku_raw[["性虐待"]]),
  ctq_en = as.numeric(pku_raw[["情感忽视"]]),
  ctq_pn = as.numeric(pku_raw[["躯体忽视"]]),

  phq_Wave0 = as.numeric(pku_raw[["基线PHQ-9评分"]]),
  phq_Wave1 = as.numeric(pku_raw[["FU1 PHQ-9"]]),
  phq_Wave2 = as.numeric(pku_raw[["FU2 PHQ-9"]]),
  phq_Wave3 = as.numeric(pku_raw[["FU3 PHQ-9"]]),
  phq_Wave4 = as.numeric(pku_raw[["FU4 PHQ-9"]]),
  phq_Wave5 = as.numeric(pku_raw[["FU5 PHQ-9"]]),
  phq_Wave6 = phq_fu6_score
)

# 4. Apply within-cohort Z-score standardization and predict resilience
pku_valid_idx <- which(complete.cases(pku_df[, predictors_no_ctq]))
X_pku_mat     <- as.matrix(pku_df[pku_valid_idx, predictors_no_ctq])
X_pku_scaled  <- scale(X_pku_mat)

pku_df$pred_resilience <- NA_real_
pku_df$pred_resilience[pku_valid_idx] <- as.vector(
  predict(final_ukb_model, ncomp = best_ncomp, newdata = X_pku_scaled)
)

# 5. Define trauma exposure and baseline-healthy subsample (PHQ-9 < 10)
pku_df <- pku_df %>%
  mutate(
    is_trauma = ifelse(
      is.na(ctq_ea), NA,
      ifelse(ctq_ea >= 13 | ctq_pa >= 10 | ctq_sa >= 8 | ctq_en >= 15 | ctq_pn >= 10, 1, 0)
    ),
    trauma_group = factor(ifelse(is_trauma == 1, "Trauma", "Non-trauma"), levels = c("Non-trauma", "Trauma")),
    healthy_bl   = ifelse(phq_Wave0 < 10, 1, 0)
  )

healthy_cohort <- pku_df %>%
  filter(healthy_bl == 1, !is.na(is_trauma), !is.na(pred_resilience))

# 6. Stratify trauma-exposed participants by resilience tertiles and include Non-Trauma HC
trauma_healthy <- healthy_cohort %>% filter(is_trauma == 1)
q_low  <- quantile(trauma_healthy$pred_resilience, 1 / 3, na.rm = TRUE)
q_high <- quantile(trauma_healthy$pred_resilience, 2 / 3, na.rm = TRUE)

healthy_cohort <- healthy_cohort %>%
  mutate(
    group_3way = case_when(
      is_trauma == 0 ~ "Non-Trauma HC",
      is_trauma == 1 & pred_resilience >= q_high ~ "High-Resilience Trauma",
      is_trauma == 1 & pred_resilience <= q_low  ~ "Low-Resilience Trauma",
      TRUE ~ NA_character_
    ),
    group_3way = factor(
      group_3way,
      levels = c("Non-Trauma HC", "High-Resilience Trauma", "Low-Resilience Trauma")
    )
  )

cat("------------------------------------------------------------\n")
cat("Analysis 2 group counts (Non-Trauma HC vs. High-Resilience Trauma vs. Low-Resilience Trauma):\n")
print(table(healthy_cohort$group_3way, useNA = "no"))
cat("------------------------------------------------------------\n")

# ==============================================================================
# Step 3: Construct Long-Format Panel Data (FU1 to MAX_FU)
# ==============================================================================
message(sprintf(">>> [3/5] Constructing long-format PHQ-9 panel data (through FU%d)...", MAX_FU))

target_phq_cols <- paste0("phq_Wave", 1:MAX_FU)

# Analysis 1 long table (Trauma vs. Non-Trauma)
long_phq_anal1 <- healthy_cohort %>%
  filter(!is.na(phq_Wave0)) %>%
  pivot_longer(
    cols = all_of(target_phq_cols),
    names_to = "Wave_Label",
    names_prefix = "phq_Wave",
    values_to = "phq_score"
  ) %>%
  mutate(Wave_Num = as.numeric(Wave_Label)) %>%
  filter(!is.na(phq_score))

# Analysis 2 long table (Non-Trauma HC, High-Resilience Trauma, Low-Resilience Trauma)
long_phq_anal2 <- healthy_cohort %>%
  filter(!is.na(group_3way), !is.na(phq_Wave0)) %>%
  pivot_longer(
    cols = all_of(target_phq_cols),
    names_to = "Wave_Label",
    names_prefix = "phq_Wave",
    values_to = "phq_score"
  ) %>%
  mutate(Wave_Num = as.numeric(Wave_Label)) %>%
  filter(!is.na(phq_score))

# ==============================================================================
# Step 4: Fit Linear Mixed-Effects Models and Export Summary Tables
# ==============================================================================
message(">>> [4/5] Fitting PHQ-9 linear mixed-effects models...")

extract_lmm_table <- function(model, analysis_name, outcome_name = "PHQ-9 (Depression)") {
  coef_mat <- summary(model)$coefficients
  ci_mat   <- confint(model, parm = "beta_", method = "Wald")

  tibble(
    Analysis  = analysis_name,
    Outcome   = outcome_name,
    Term      = rownames(coef_mat),
    Estimate  = round(coef_mat[, "Estimate"], 3),
    SE        = round(coef_mat[, "Std. Error"], 3),
    `95% CI`  = sprintf("[%.3f, %.3f]", ci_mat[, 1], ci_mat[, 2]),
    df        = if ("df" %in% colnames(coef_mat)) round(coef_mat[, "df"], 1) else NA_real_,
    `t value` = round(coef_mat[, "t value"], 3),
    `p value` = coef_mat[, "Pr(>|t|)"]
  ) %>%
    mutate(
      `p formatted` = ifelse(`p value` < 0.001, "< 0.001", sprintf("%.4f", `p value`)),
      Sig = case_when(
        `p value` < 0.001 ~ "***",
        `p value` < 0.01  ~ "**",
        `p value` < 0.05  ~ "*",
        `p value` < 0.1   ~ ".",
        TRUE ~ ""
      )
    )
}

# 4.1 Analysis 1: Trauma vs. Non-Trauma
cat("\n================================================================================\n")
cat(sprintf("Analysis 1: Trauma vs. Non-Trauma PHQ-9 LMM (FU1 to FU%d, adj. BL)\n", MAX_FU))
cat("================================================================================\n")

lmm_anal1_phq <- lmer(
  phq_score ~ trauma_group * Wave_Num + phq_Wave0 + (1 | eid),
  data = long_phq_anal1
)
print(summary(lmm_anal1_phq)$coefficients)

tab_anal1_phq <- extract_lmm_table(lmm_anal1_phq, "Analysis 1 (Trauma vs Non-trauma)")

# 4.2 Analysis 2: Three-Group LMM (HC, High-Resilience Trauma, Low-Resilience Trauma)
cat("\n================================================================================\n")
cat(sprintf("Analysis 2: Three-Group PHQ-9 LMM (FU1 to FU%d, adj. BL)\n", MAX_FU))
cat("================================================================================\n")

lmm_anal2_phq <- lmer(
  phq_score ~ group_3way * Wave_Num + phq_Wave0 + (1 | eid),
  data = long_phq_anal2
)
cat("\n>>> Fixed Effects (Reference: Non-Trauma HC):\n")
print(summary(lmm_anal2_phq)$coefficients)

cat("\n>>> Pairwise EMM Contrasts (Tukey-adjusted):\n")
phq_posthoc2 <- emmeans(lmm_anal2_phq, pairwise ~ group_3way, adjust = "tukey")
print(phq_posthoc2$contrasts)

cat("\n>>> Pairwise Slope Contrasts across Waves (Tukey-adjusted):\n")
phq_trends2 <- emtrends(lmm_anal2_phq, pairwise ~ group_3way, var = "Wave_Num", adjust = "tukey")
print(phq_trends2$contrasts)

tab_anal2_phq <- extract_lmm_table(lmm_anal2_phq, "Analysis 2 (3-Way: High vs Low vs HC)")

# Export tables and fitted model objects
table_lmm_all <- bind_rows(tab_anal1_phq, tab_anal2_phq)
fwrite(table_lmm_all, file.path(out_dir, paste0("Table_LMM_PHQ9_Summary_FU", MAX_FU, ".csv")))

contrasts_phq_df <- as.data.frame(phq_posthoc2$contrasts) %>% mutate(Outcome = "PHQ-9 (Depression)")
fwrite(contrasts_phq_df, file.path(out_dir, paste0("Table_LMM_Analysis2_EMM_Contrasts_FU", MAX_FU, ".csv")))

trends_phq_df <- as.data.frame(phq_trends2$contrasts) %>% mutate(Outcome = "PHQ-9 (Depression)")
fwrite(trends_phq_df, file.path(out_dir, paste0("Table_LMM_Analysis2_Slope_Contrasts_FU", MAX_FU, ".csv")))

saveRDS(
  list(model_phq1 = lmm_anal1_phq, model_phq2 = lmm_anal2_phq),
  file.path(out_dir, paste0("LMM_Models_PHQ9_FU", MAX_FU, "_ThreeGroups.rds"))
)

message(sprintf(">>> LMM tables and models exported to: %s", out_dir))

# ==============================================================================
# Step 5: Aligned Longitudinal Trajectory Figure (PHQ-9)
# ==============================================================================
message("\n>>> [5/5] Generating aligned PHQ-9 trajectory figure...")

wave_keys  <- paste0("Wave", 0:MAX_FU)
wave_names <- c("BL", paste0("FU", 1:MAX_FU))

# Summary statistics across waves (observed Mean ± SE)
summary_fig1 <- map_dfr(seq_along(wave_keys), function(i) {
  w_k <- wave_keys[i]
  healthy_cohort %>%
    group_by(trauma_group) %>%
    summarise(
      phq_mean = mean(.data[[paste0("phq_", w_k)]], na.rm = TRUE),
      phq_se   = sd(.data[[paste0("phq_", w_k)]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[paste0("phq_", w_k)]]))),
      .groups  = "drop"
    ) %>%
    mutate(Wave_Num = i - 1, Wave = wave_names[i])
})

summary_fig2 <- map_dfr(seq_along(wave_keys), function(i) {
  w_k <- wave_keys[i]
  healthy_cohort %>%
    filter(!is.na(group_3way)) %>%
    group_by(group_3way) %>%
    summarise(
      phq_mean = mean(.data[[paste0("phq_", w_k)]], na.rm = TRUE),
      phq_se   = sd(.data[[paste0("phq_", w_k)]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[paste0("phq_", w_k)]]))),
      .groups  = "drop"
    ) %>%
    mutate(Wave_Num = i - 1, Wave = wave_names[i])
})

# Shared y-axis limits with headroom for statistical annotations
y_max_limit <- summary_fig2 %>%
  mutate(upper_bound = phq_mean + phq_se) %>%
  pull(upper_bound) %>%
  max(na.rm = TRUE)

y_limits <- c(4, max(16.5, ceiling(y_max_limit * 1.22)))
message(sprintf(">>> Unified PHQ-9 y-axis limits: [%.1f, %.1f]", y_limits[1], y_limits[2]))

# Format p-values for in-plot annotations
fmt_p <- function(p) {
  case_when(
    p < 0.001 ~ "P < 0.001***",
    p < 0.01  ~ sprintf("P = %.3f**", p),
    p < 0.05  ~ sprintf("P = %.3f*", p),
    TRUE      ~ sprintf("P = %.2f (n.s.)", p)
  )
}

# Panel A annotation (Analysis 1 Group x Wave interaction)
c1 <- summary(lmm_anal1_phq)$coefficients
lbl_p1 <- sprintf(
  "LMM (adj. BL PHQ-9):\nTrauma × Wave: β = %.2f, %s",
  c1["trauma_groupTrauma:Wave_Num", "Estimate"],
  fmt_p(c1["trauma_groupTrauma:Wave_Num", "Pr(>|t|)"])
)

# Panel B annotation (Analysis 2 Tukey-adjusted pairwise slope contrasts)
get_tr <- function(pattern) {
  row <- trends_phq_df %>% filter(grepl(pattern, contrast, fixed = TRUE))
  list(est = -row$estimate[1], p = row$p.value[1])
}
tr_low_hc   <- get_tr("(Non-Trauma HC) - (Low-Resilience Trauma)")
tr_high_hc  <- get_tr("(Non-Trauma HC) - (High-Resilience Trauma)")
tr_low_high <- get_tr("(High-Resilience Trauma) - (Low-Resilience Trauma)")

lbl_p2 <- paste0(
  "LMM Slope Contrasts (Tukey-adj.):\n",
  sprintf("Low-Res vs. HC: Δβ = %+.2f, %s\n", tr_low_hc$est,   fmt_p(tr_low_hc$p)),
  sprintf("High-Res vs. HC: Δβ = %+.2f, %s\n", tr_high_hc$est, fmt_p(tr_high_hc$p)),
  sprintf("Low-Res vs. High-Res: Δβ = %+.2f, %s", tr_low_high$est, fmt_p(tr_low_high$p))
)

# Color palettes
colors_2way <- c("Non-trauma" = "#9EACB4", "Trauma" = "#EAAA60")
colors_3way <- c(
  "Non-Trauma HC"          = "#9EACB4",
  "High-Resilience Trauma" = "#84C3B7",
  "Low-Resilience Trauma"  = "#E68B81"
)

# Panel A: Outcome-Based Trajectory
p1_phq_fixed <- ggplot(summary_fig1, aes(x = Wave_Num, y = phq_mean, color = trauma_group, group = trauma_group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = phq_mean - phq_se, ymax = phq_mean + phq_se), width = 0.15, linewidth = 0.8) +
  scale_color_manual(values = colors_2way) +
  scale_x_continuous(breaks = 0:MAX_FU, labels = wave_names) +
  coord_cartesian(ylim = y_limits) +
  annotate("text", x = 0, y = y_limits[2] - 0.3, label = lbl_p1,
           hjust = 0, vjust = 1, size = 3.2, color = "gray20", lineheight = 1.15) +
  labs(
    title = "A. Outcome-Based Trajectory",
    subtitle = "Trauma vs. Non-Trauma",
    x = "Wave", y = "PHQ-9 Mean Score (±SE)", color = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(legend.position = "top", plot.title = element_text(face = "bold"))

# Panel B: Model-Based Stratification
p2_phq_fixed <- ggplot(summary_fig2, aes(x = Wave_Num, y = phq_mean, color = group_3way, group = group_3way)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3.2) +
  geom_errorbar(aes(ymin = phq_mean - phq_se, ymax = phq_mean + phq_se), width = 0.15, linewidth = 0.8) +
  scale_color_manual(values = colors_3way) +
  scale_x_continuous(breaks = 0:MAX_FU, labels = wave_names) +
  coord_cartesian(ylim = y_limits) +
  annotate("text", x = 0, y = y_limits[2] - 0.3, label = lbl_p2,
           hjust = 0, vjust = 1, size = 3.2, color = "gray20", lineheight = 1.15) +
  labs(
    title = "B. Model-Based Stratification",
    subtitle = "High/Low-Resilience Trauma vs. HC",
    x = "Wave", y = "PHQ-9 Mean Score (±SE)", color = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(legend.position = "top", plot.title = element_text(face = "bold")) +
  guides(color = guide_legend(nrow = 2))

# Combine and export final composite figure
fig_final_aligned <- ggarrange(p1_phq_fixed, p2_phq_fixed, ncol = 2, common.legend = FALSE, align = "hv")
print(fig_final_aligned)

ggsave(file.path(out_dir, paste0("Figure2_LMM_PHQ9_final_aligned_FU", MAX_FU, ".pdf")), fig_final_aligned, width = 9.5, height = 5.0)
ggsave(file.path(out_dir, paste0("Figure2_LMM_PHQ9_final_aligned_FU", MAX_FU, ".png")), fig_final_aligned, width = 9.5, height = 5.0, dpi = 300)
