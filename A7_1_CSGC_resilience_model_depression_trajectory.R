# ==============================================================================
# CSGC (PKU) Cohort: Cross-Cohort Resilience Model Application and Longitudinal
# Linear Mixed-Effects Model (LMM) Analysis of Depression & Anxiety Trajectories
#
# Workflow:
#   1. Retrain 14-feature UKB PLSR resilience model (excluding 5 CTQ items).
#   2. Apply model to CSGC cohort and stratify trauma-exposed participants.
#   3. Fit longitudinal LMMs from Baseline (Wave 0) through MAX_FU:
#      - Analysis 1: Trauma vs. Non-Trauma among baseline-healthy participants.
#      - Analysis 2: High-Resilience Trauma (top 30%) vs. Low-Resilience Trauma
#        (bottom 30%) vs. Non-Trauma Healthy Controls (HC), adjusting for
#        baseline symptom scores with random participant intercepts (1 | eid).
#   4. Export model summaries, pairwise contrasts, and trajectory figures.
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
message(sprintf(">>> [1/6] Retraining 14-feature UKB PLSR model (MAX_FU = FU%d)...", MAX_FU))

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

X_train_mat <- as.matrix(UKB_train_dat[, ..predictors_no_ctq])
Y_train_mat <- as.matrix(UKB_train_dat[["self_resilience"]])
X_train_scaled <- scale(X_train_mat)

set.seed(123)
plsr_ukb <- plsr(
  Y_train_mat ~ X_train_scaled, 
  ncomp = length(predictors_no_ctq), 
  scale = FALSE, 
  validation = "CV"
)

ncomp_opt <- selectNcomp(plsr_ukb, method = "randomization", plot = FALSE)
best_ncomp <- ifelse(is.na(ncomp_opt) || ncomp_opt < 1, 4, ncomp_opt)

final_ukb_model <- plsr(
  Y_train_mat ~ X_train_scaled, 
  ncomp = best_ncomp, 
  scale = FALSE, 
  validation = "none"
)

message("    UKB 14-feature PLSR model complete; optimal components: ", best_ncomp)

# ==============================================================================
# Step 2: Load CSGC Data, Score Scales, Define Trauma Groups, and Predict Resilience
# ==============================================================================
message(">>> [2/6] Loading CSGC/PKU cohort data...")

pku_raw <- read_excel(pku_excel_path)

# 1. Score FU6 GAD-7 and PHQ-9 items
gad_fu6_cols <- colnames(pku_raw)[198:204]
gad_map <- c("A.完全没有" = 0, "B.有几天" = 1, "C.一半以上时间" = 2, "D.几乎每天" = 3)
gad_fu6_mat <- sapply(pku_raw[, gad_fu6_cols], function(x) gad_map[as.character(x)])
gad_fu6_score <- ifelse(rowSums(is.na(gad_fu6_mat)) > 0, NA_real_, rowSums(gad_fu6_mat))

phq_fu6_cols <- colnames(pku_raw)[205:213]
phq_map <- c("A.完全没有" = 0, "B.有几天" = 1, "C.一半以上时间" = 2, "D.几乎每天" = 3)
phq_fu6_mat <- sapply(pku_raw[, phq_fu6_cols], function(x) phq_map[as.character(x)])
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

# 3. Assemble wide-format CSGC dataset across all 7 waves
pku_df <- tibble(
  eid = as.character(pku_raw[[1]]),
  
  gender = ifelse(pku_raw[[2]] == 1, 1, ifelse(pku_raw[[2]] == 2, 0, NA)),
  age_BL = as.numeric(pku_raw[[4]]),
  Been_In_Confiding_Relationship_FU1 = as.numeric(pku_raw[[10]]),
  Belittlement_Adult_FU1             = pku_belittlement,
  Social_Freq_Visits_BL = as.numeric(pku_raw[[7]]) + as.numeric(pku_raw[[8]]),
  Social_Able_Confide_BL = as.numeric(pku_raw[[5]]),
  Num_social_activity    = as.numeric(pku_raw[[40]]),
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
  phq_Wave6 = phq_fu6_score,
  
  gad_Wave0 = as.numeric(pku_raw[["基线GAD-7评分"]]),
  gad_Wave1 = as.numeric(pku_raw[["FU1 GAD-7"]]),
  gad_Wave2 = as.numeric(pku_raw[["FU2 GAD-7"]]),
  gad_Wave3 = as.numeric(pku_raw[["FU3 GAD-7"]]),
  gad_Wave4 = as.numeric(pku_raw[["FU4 GAD-7"]]),
  gad_Wave5 = as.numeric(pku_raw[["FU5 GAD-7"]]),
  gad_Wave6 = gad_fu6_score
)

# 4. Apply within-cohort Z-score standardization and predict resilience
pku_valid_idx <- which(complete.cases(pku_df[, predictors_no_ctq]))
X_pku_mat <- as.matrix(pku_df[pku_valid_idx, predictors_no_ctq])
X_pku_scaled <- scale(X_pku_mat)

pku_df$pred_resilience <- NA_real_
pku_df$pred_resilience[pku_valid_idx] <- as.vector(predict(final_ukb_model, ncomp = best_ncomp, newdata = X_pku_scaled))

# 5. Define trauma exposure and baseline-healthy subsample
pku_df <- pku_df %>%
  mutate(
    is_trauma = ifelse(
      is.na(ctq_ea), NA,
      ifelse(ctq_ea >= 13 | ctq_pa >= 10 | ctq_sa >= 8 | ctq_en >= 15 | ctq_pn >= 10, 1, 0)
    ),
    trauma_group = factor(ifelse(is_trauma == 1, "Trauma", "Non-trauma"), levels = c("Non-trauma", "Trauma")),
    healthy_bl = ifelse(phq_Wave0 < 10, 1, 0)
  )

healthy_cohort <- pku_df %>% filter(healthy_bl == 1, !is.na(is_trauma), !is.na(pred_resilience))

# 6. Stratify trauma-exposed participants by resilience tertiles and include Non-Trauma HC
trauma_healthy <- healthy_cohort %>% filter(is_trauma == 1)
q_low  <- quantile(trauma_healthy$pred_resilience, 1/3, na.rm = TRUE)
q_high <- quantile(trauma_healthy$pred_resilience, 2/3, na.rm = TRUE)

healthy_cohort <- healthy_cohort %>%
  mutate(
    group_3way = case_when(
      is_trauma == 0 ~ "Non-Trauma HC",
      is_trauma == 1 & pred_resilience >= q_high ~ "High-Resilience Trauma",
      is_trauma == 1 & pred_resilience <= q_low  ~ "Low-Resilience Trauma",
      TRUE ~ NA_character_
    ),
    # Set Non-Trauma HC as reference level
    group_3way = factor(group_3way, levels = c("Non-Trauma HC", "High-Resilience Trauma", "Low-Resilience Trauma"))
  )

cat("------------------------------------------------------------\n")
cat("Analysis 2 group counts (Non-Trauma HC vs. High-Resilience Trauma vs. Low-Resilience Trauma):\n")
print(table(healthy_cohort$group_3way, useNA = "no"))
cat("------------------------------------------------------------\n")

# ==============================================================================
# Step 3: Construct Long-Format Panel Data (FU1 to MAX_FU)
# ==============================================================================
message(sprintf(">>> [3/6] Constructing long-format panel data (through FU%d)...", MAX_FU))

# Dynamically define follow-up wave columns up to MAX_FU
target_phq_cols <- paste0("phq_Wave", 1:MAX_FU)
target_gad_cols <- paste0("gad_Wave", 1:MAX_FU)

# 1. Analysis 1 long table (Trauma vs. Non-Trauma)
long_phq_anal1 <- healthy_cohort %>%
  filter(!is.na(phq_Wave0), !is.na(gad_Wave0)) %>%
  pivot_longer(cols = all_of(target_phq_cols), names_to = "Wave_Label", names_prefix = "phq_Wave", values_to = "phq_score") %>%
  mutate(Wave_Num = as.numeric(Wave_Label)) %>%
  filter(!is.na(phq_score))

long_gad_anal1 <- healthy_cohort %>%
  filter(!is.na(phq_Wave0), !is.na(gad_Wave0)) %>%
  pivot_longer(cols = all_of(target_gad_cols), names_to = "Wave_Label", names_prefix = "gad_Wave", values_to = "gad_score") %>%
  mutate(Wave_Num = as.numeric(Wave_Label)) %>%
  filter(!is.na(gad_score))

# 2. Analysis 2 long table (Non-Trauma HC, High-Resilience Trauma, Low-Resilience Trauma)
long_phq_anal2 <- healthy_cohort %>%
  filter(!is.na(group_3way), !is.na(phq_Wave0)) %>%
  pivot_longer(cols = all_of(target_phq_cols), names_to = "Wave_Label", names_prefix = "phq_Wave", values_to = "phq_score") %>%
  mutate(Wave_Num = as.numeric(Wave_Label)) %>%
  filter(!is.na(phq_score))

long_gad_anal2 <- healthy_cohort %>%
  filter(!is.na(group_3way), !is.na(gad_Wave0)) %>%
  pivot_longer(cols = all_of(target_gad_cols), names_to = "Wave_Label", names_prefix = "gad_Wave", values_to = "gad_score") %>%
  mutate(Wave_Num = as.numeric(Wave_Label)) %>%
  filter(!is.na(gad_score))

# ==============================================================================
# Steps 4 & 5: Fit Linear Mixed-Effects Models and Export Summary Tables
# ==============================================================================

# Helper function to extract LMM fixed-effect tables
extract_lmm_table <- function(model, analysis_name, outcome_name) {
  coef_mat <- summary(model)$coefficients
  ci_mat   <- confint(model, parm = "beta_", method = "Wald")
  
  df_res <- tibble(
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
  return(df_res)
}

# ------------------------------------------------------------------------------
# 4. Analysis 1: Trauma vs. Non-Trauma (Baseline-Healthy Sample)
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat(sprintf("Analysis 1: Trauma vs. Non-Trauma LMM (Baseline to FU%d)\n", MAX_FU))
cat("================================================================================\n")

# 4.1 PHQ-9 depression model
lmm_anal1_phq <- lmer(
  phq_score ~ trauma_group * Wave_Num + phq_Wave0 + (1 | eid), 
  data = long_phq_anal1
)
cat("\n>>> 1. PHQ-9 Model Fixed Effects (Analysis 1):\n")
print(summary(lmm_anal1_phq)$coefficients)

# 4.2 GAD-7 anxiety model
lmm_anal1_gad <- lmer(
  gad_score ~ trauma_group * Wave_Num + gad_Wave0 + (1 | eid), 
  data = long_gad_anal1
)
cat("\n>>> 2. GAD-7 Model Fixed Effects (Analysis 1):\n")
print(summary(lmm_anal1_gad)$coefficients)

tab_anal1_phq <- extract_lmm_table(lmm_anal1_phq, "Analysis 1 (Trauma vs Non-trauma)", "PHQ-9 (Depression)")
tab_anal1_gad <- extract_lmm_table(lmm_anal1_gad, "Analysis 1 (Trauma vs Non-trauma)", "GAD-7 (Anxiety)")
table_anal1   <- bind_rows(tab_anal1_phq, tab_anal1_gad)

# ------------------------------------------------------------------------------
# 5. Analysis 2: Three-Group LMM (Non-Trauma HC, High-Resilience Trauma, Low-Resilience Trauma)
# ------------------------------------------------------------------------------
cat("\n================================================================================\n")
cat(sprintf("Analysis 2: Three-Group LMM (High/Low-Resilience Trauma vs. Non-Trauma HC, Baseline to FU%d)\n", MAX_FU))
cat("================================================================================\n")

# 5.1 PHQ-9 three-group model
lmm_anal2_phq <- lmer(
  phq_score ~ group_3way * Wave_Num + phq_Wave0 + (1 | eid), 
  data = long_phq_anal2
)
cat("\n>>> 1. PHQ-9 Three-Group Fixed Effects (Reference: Non-Trauma HC):\n")
print(summary(lmm_anal2_phq)$coefficients)

cat("\n>>> PHQ-9 Pairwise EMM Contrasts:\n")
phq_posthoc2 <- emmeans(lmm_anal2_phq, pairwise ~ group_3way, adjust = "tukey")
print(phq_posthoc2$contrasts)

cat("\n>>> PHQ-9 Pairwise Slope Contrasts across Waves:\n")
phq_trends2 <- emtrends(lmm_anal2_phq, pairwise ~ group_3way, var = "Wave_Num", adjust = "tukey")
print(phq_trends2$contrasts)

# 5.2 GAD-7 three-group model
lmm_anal2_gad <- lmer(
  gad_score ~ group_3way * Wave_Num + gad_Wave0 + (1 | eid), 
  data = long_gad_anal2
)
cat("\n>>> 2. GAD-7 Three-Group Fixed Effects (Reference: Non-Trauma HC):\n")
print(summary(lmm_anal2_gad)$coefficients)

cat("\n>>> GAD-7 Pairwise EMM Contrasts:\n")
gad_posthoc2 <- emmeans(lmm_anal2_gad, pairwise ~ group_3way, adjust = "tukey")
print(gad_posthoc2$contrasts)

cat("\n>>> GAD-7 Pairwise Slope Contrasts across Waves:\n")
gad_trends2 <- emtrends(lmm_anal2_gad, pairwise ~ group_3way, var = "Wave_Num", adjust = "tukey")
print(gad_trends2$contrasts)

tab_anal2_phq <- extract_lmm_table(lmm_anal2_phq, "Analysis 2 (3-Way: High vs Low vs HC)", "PHQ-9 (Depression)")
tab_anal2_gad <- extract_lmm_table(lmm_anal2_gad, "Analysis 2 (3-Way: High vs Low vs HC)", "GAD-7 (Anxiety)")
table_anal2   <- bind_rows(tab_anal2_phq, tab_anal2_gad)

# Combine and export fixed-effect summary tables
table_lmm_all <- bind_rows(table_anal1, table_anal2)
fwrite(table_lmm_all, file.path(out_dir, paste0("Table_LMM_All_Models_Summary_FU", MAX_FU, ".csv")))

# Export pairwise post-hoc contrast tables
contrasts_phq_df <- as.data.frame(phq_posthoc2$contrasts) %>% mutate(Outcome = "PHQ-9 (Depression)")
contrasts_gad_df <- as.data.frame(gad_posthoc2$contrasts) %>% mutate(Outcome = "GAD-7 (Anxiety)")
fwrite(bind_rows(contrasts_phq_df, contrasts_gad_df), 
       file.path(out_dir, paste0("Table_LMM_Analysis2_Pairwise_Contrasts_FU", MAX_FU, ".csv")))

message(sprintf(">>> LMM summary tables exported to: %s/Table_LMM_All_Models_Summary_FU%d.csv", out_dir, MAX_FU))

# ==============================================================================
# Step 6: Trajectory Plots (Figure 1: Trauma Groups; Figure 2: Three-Group Resilience Buffering)
# ==============================================================================
message("\n>>> [6/6] Generating longitudinal trajectory figures...")

# Generate wave labels for x-axis
wave_keys  <- paste0("Wave", 0:MAX_FU)
wave_names <- c("BL", paste0("FU", 1:MAX_FU))

# ------------------------------------------------------------------------------
# Figure 1: Trauma vs. Non-trauma
# ------------------------------------------------------------------------------
summary_fig1 <- map_dfr(seq_along(wave_keys), function(i) {
  w_k <- wave_keys[i]
  healthy_cohort %>%
    group_by(trauma_group) %>%
    summarise(
      phq_mean = mean(.data[[paste0("phq_", w_k)]], na.rm = TRUE),
      phq_se   = sd(.data[[paste0("phq_", w_k)]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[paste0("phq_", w_k)]]))),
      gad_mean = mean(.data[[paste0("gad_", w_k)]], na.rm = TRUE),
      gad_se   = sd(.data[[paste0("gad_", w_k)]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[paste0("gad_", w_k)]]))),
      .groups  = "drop"
    ) %>%
    mutate(Wave_Num = i - 1, Wave = wave_names[i])
})

p1_phq <- ggplot(summary_fig1, aes(x = Wave_Num, y = phq_mean, color = trauma_group, group = trauma_group)) +
  geom_line(linewidth = 1.2) + geom_point(size = 3) +
  geom_errorbar(aes(ymin = phq_mean - phq_se, ymax = phq_mean + phq_se), width = 0.15, linewidth = 0.8) +
  scale_color_manual(values = c("Non-trauma" = "#9EACB4", "Trauma" = "#EAAA60")) +
  scale_x_continuous(breaks = 0:MAX_FU, labels = wave_names) +
  labs(title = "A. Depression Trajectory (PHQ-9)", subtitle = "Trauma vs. Non-Trauma", x = "Wave", y = "Mean Score (±SE)", color = "Group") +
  theme_classic(base_size = 12) + theme(legend.position = "top", plot.title = element_text(face = "bold"))

p1_gad <- ggplot(summary_fig1, aes(x = Wave_Num, y = gad_mean, color = trauma_group, group = trauma_group)) +
  geom_line(linewidth = 1.2) + geom_point(size = 3) +
  geom_errorbar(aes(ymin = gad_mean - gad_se, ymax = gad_mean + gad_se), width = 0.15, linewidth = 0.8) +
  scale_color_manual(values = c("Non-trauma" = "#2CA02C", "Trauma" = "#D62728")) +
  scale_x_continuous(breaks = 0:MAX_FU, labels = wave_names) +
  labs(title = "B. Anxiety Trajectory (GAD-7)", subtitle = "Trauma vs. Non-Trauma", x = "Wave", y = "Mean Score (±SE)", color = "Group") +
  theme_classic(base_size = 12) + theme(legend.position = "top", plot.title = element_text(face = "bold"))

fig1 <- ggarrange(p1_phq, p1_gad, ncol = 2, common.legend = TRUE, legend = "top")

# ------------------------------------------------------------------------------
# Figure 2: Three-Group Resilience Buffering Trajectories
# ------------------------------------------------------------------------------
summary_fig2 <- map_dfr(seq_along(wave_keys), function(i) {
  w_k <- wave_keys[i]
  healthy_cohort %>%
    filter(!is.na(group_3way)) %>%
    group_by(group_3way) %>%
    summarise(
      phq_mean = mean(.data[[paste0("phq_", w_k)]], na.rm = TRUE),
      phq_se   = sd(.data[[paste0("phq_", w_k)]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[paste0("phq_", w_k)]]))),
      gad_mean = mean(.data[[paste0("gad_", w_k)]], na.rm = TRUE),
      gad_se   = sd(.data[[paste0("gad_", w_k)]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[paste0("gad_", w_k)]]))),
      .groups  = "drop"
    ) %>%
    mutate(Wave_Num = i - 1, Wave = wave_names[i])
})

# Group color palette
colors_3way <- c(
  "Non-Trauma HC"          = "#9EACB4", 
  "High-Resilience Trauma" = "#84C3B7", 
  "Low-Resilience Trauma"  = "#E68B81"
)

p2_phq <- ggplot(summary_fig2, aes(x = Wave_Num, y = phq_mean, color = group_3way, group = group_3way)) +
  geom_line(linewidth = 1.2) + geom_point(size = 3.2) +
  geom_errorbar(aes(ymin = phq_mean - phq_se, ymax = phq_mean + phq_se), width = 0.15, linewidth = 0.8) +
  scale_color_manual(values = colors_3way) +
  scale_x_continuous(breaks = 0:MAX_FU, labels = wave_names) +
  labs(
    title = "A. Depression Trajectory (PHQ-9): Buffering Effect", 
    subtitle = "Comparing High/Low Resilience Trauma with Non-Trauma HC", 
    x = "Wave", y = "Mean Score (±SE)", color = "Group"
  ) +
  theme_classic(base_size = 12) + theme(legend.position = "top", plot.title = element_text(face = "bold"))

p2_gad <- ggplot(summary_fig2, aes(x = Wave_Num, y = gad_mean, color = group_3way, group = group_3way)) +
  geom_line(linewidth = 1.2) + geom_point(size = 3.2) +
  geom_errorbar(aes(ymin = gad_mean - gad_se, ymax = gad_mean + gad_se), width = 0.15, linewidth = 0.8) +
  scale_color_manual(values = colors_3way) +
  scale_x_continuous(breaks = 0:MAX_FU, labels = wave_names) +
  labs(
    title = "B. Anxiety Trajectory (GAD-7): Buffering Effect", 
    subtitle = "Comparing High/Low Resilience Trauma with Non-Trauma HC", 
    x = "Wave", y = "Mean Score (±SE)", color = "Group"
  ) +
  theme_classic(base_size = 12) + theme(legend.position = "top", plot.title = element_text(face = "bold"))

fig2 <- ggarrange(p2_phq, p2_gad, ncol = 2, common.legend = TRUE, legend = "top")

# Save figures and fitted model objects
ggsave(file.path(out_dir, paste0("Figure1_LMM_Trauma_vs_NonTrauma_FU", MAX_FU, ".pdf")), fig1, width = 12, height = 5.5)
ggsave(file.path(out_dir, paste0("Figure1_LMM_Trauma_vs_NonTrauma_FU", MAX_FU, ".png")), fig1, width = 12, height = 5.5, dpi = 300)
ggsave(file.path(out_dir, paste0("Figure2_LMM_ThreeGroup_Resilience_FU", MAX_FU, ".pdf")), fig2, width = 12, height = 5.5)
ggsave(file.path(out_dir, paste0("Figure2_LMM_ThreeGroup_Resilience_FU", MAX_FU, ".png")), fig2, width = 12, height = 5.5, dpi = 300)


saveRDS(list(model_phq1 = lmm_anal1_phq, model_gad1 = lmm_anal1_gad,
             model_phq2 = lmm_anal2_phq, model_gad2 = lmm_anal2_gad),
        file.path(out_dir, paste0("LMM_Models_FU", MAX_FU, "_ThreeGroups.rds")))

# ==============================================================================
# Compute shared y-axis limits for PHQ-9 panels
# ==============================================================================
# 1. Compute maximum phq_mean + phq_se across waves
y_max_limit <- summary_fig2 %>%
  mutate(upper_bound = phq_mean + phq_se) %>%
  pull(upper_bound) %>%
  max(na.rm = TRUE)

# 2. Set lower bound to 3 with upper padding
y_limits <- c(4, ceiling(y_max_limit * 1.15))

message(sprintf(">>> Unified PHQ-9 y-axis limits: [%.1f, %.1f]", y_limits[1], y_limits[2]))

# ==============================================================================
# Apply shared y-axis limits to p1_phq and p2_phq
# ==============================================================================
p1_phq_fixed <- p1_phq + 
  coord_cartesian(ylim = y_limits) +
  labs(title = "A. Outcome-Based Trajectory")

p2_phq_fixed <- p2_phq + 
  coord_cartesian(ylim = y_limits) +
  labs(title = "B. Model-Based Stratification")

# ==============================================================================
# Combine and export final composite figure
# ==============================================================================
fig_final_aligned <- ggarrange(p1_phq_fixed, p2_phq_fixed, ncol = 2, common.legend = TRUE, legend = "top")
fig_final_aligned
ggsave(file.path(out_dir, paste0("Figure2_LMM_final_aligned_", MAX_FU, ".pdf")), fig_final_aligned, width = 8, height = 4.5)
ggsave(file.path(out_dir, paste0("Figure2_LMM_final_aligned_", MAX_FU, ".png")), fig_final_aligned, width = 8, height = 4.5, dpi = 300)