# ==============================================================================
# ZIB Cohort: Cross-Cohort Transfer of the UKB PLSR Resilience Model
#
# Workflow:
#   1. Merge ZIB Part 1 and Part 2 questionnaires by attribute_1 and exclude
#      follow-up records ('FU' prefix).
#   2. Harmonize Big Five personality, CTQ, social support, socioeconomic, and
#      subjective satisfaction variables to UKB feature definitions.
#   3. Retrain the PLSR resilience model on the shared UKB feature subset.
#   4. Generate and export predicted resilience scores for ZIB participants.
# ==============================================================================

# Load required packages
suppressPackageStartupMessages({
  library(data.table)
  library(tidyverse)
  library(pls)
})

# ==============================================================================
# 0. Paths and Environment Setup
# ==============================================================================
# Input and output file paths
zib_part1_path <- "/home1/ncproc/Normal_Cohort_Sep_2024/Scale/All/psytools_part1_code_2505_ing.csv"
zib_part2_path <- "/home1/ncproc/Normal_Cohort_Sep_2024/Scale/All/psytools_part2_code_2505_ing.csv"
ukb_dat_path   <- "~/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/UKB_dat_for_resilience_model_1224.csv"
out_dir        <- "~/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/ZIB_application"

# Check input file availability (falls back to synthetic data if absent)
USE_SIMULATION <- !(file.exists(zib_part1_path) && file.exists(zib_part2_path) && file.exists(ukb_dat_path))

# ==============================================================================
# 1. Load, Merge, and Filter ZIB Part 1 and Part 2 Questionnaires
# ==============================================================================
if (!USE_SIMULATION) {
  message(">>> Loading ZIB Part 1 and Part 2 questionnaire datasets...")
  zib_part1 <- fread(zib_part1_path, data.table = FALSE)
  zib_part2 <- fread(zib_part2_path, data.table = FALSE)
} else {
  message(">>> [Simulation mode] Input files not found; generating synthetic data...")
  set.seed(2026)
  n_zib_sim <- 150
  # Generate synthetic IDs including follow-up ('FU') entries
  sim_ids <- c(
    sprintf("ZIB_SUBJ_%04d", 1:120),
    sprintf("FU_SUBJ_%04d", 1:30)
  )
  
  # Synthetic Part 1
  zib_part1 <- data.frame(
    attribute_1 = sim_ids,
    Q1 = sample(17:26, n_zib_sim, replace = TRUE),               # Age
    Q2 = sample(c(1, 2), n_zib_sim, replace = TRUE),             # Gender: 1=male, 2=female
    Q17 = sample(0:10, n_zib_sim, replace = TRUE),               # Family SES (0-10)
    `Q38[12]` = sample(0:2, n_zib_sim, replace = TRUE),          # Loneliness (0-2)
    `Q81[16]` = sample(0:5, n_zib_sim, replace = TRUE),          # Financial difficulty (0-5)
    check.names = FALSE
  )
  for (i in 1:28) {
    zib_part1[[paste0("Q32[", i, "]")]] <- sample(1:5, n_zib_sim, replace = TRUE) # CTQ 28 items
  }
  
  # Synthetic Part 2
  zib_part2 <- data.frame(
    attribute_1 = sim_ids,
    `Q158[2]` = sample(1:5, n_zib_sim, replace = TRUE),          # Physical activity
    `Q158[4]` = sample(1:5, n_zib_sim, replace = TRUE),          # Social outings
    `Q158[6]` = sample(1:5, n_zib_sim, replace = TRUE),          # Leisure outings
    Q196 = sample(1:7, n_zib_sim, replace = TRUE),               # Relative affluence (1-7)
    `Q198[5]` = sample(1:5, n_zib_sim, replace = TRUE),          # Parental warmth/support (1-5)
    `Q201[1]` = sample(1:6, n_zib_sim, replace = TRUE),          # Mother relationship satisfaction
    `Q201[2]` = sample(1:6, n_zib_sim, replace = TRUE),          # Father relationship satisfaction
    `Q201[3]` = sample(1:6, n_zib_sim, replace = TRUE),          # Friend relationship satisfaction
    `Q232[15]` = sample(1:5, n_zib_sim, replace = TRUE),         # Never lonely (reverse-scored)
    `Q232[56]` = sample(1:5, n_zib_sim, replace = TRUE),         # Confiding in friends
    check.names = FALSE
  )
  for (i in 1:40) {
    zib_part2[[paste0("Q98[", i, "]")]] <- sample(1:6, n_zib_sim, replace = TRUE) # Big Five 40 items (CBF-PI-B)
  }
}

# Merge Part 1 and Part 2 by attribute_1
zib_raw <- merge(zib_part1, zib_part2, by = "attribute_1", all = FALSE)
message(sprintf(">>> Merged ZIB records: %d", nrow(zib_raw)))

# ------------------------------------------------------------------------------
# Exclude follow-up records with "FU" prefix in attribute_1
# ------------------------------------------------------------------------------
n_before <- nrow(zib_raw)
zib_raw <- zib_raw %>% filter(!str_detect(attribute_1, "^FU"))
n_after <- nrow(zib_raw)
message(sprintf(">>> Excluded %d follow-up records ('FU' prefix); retained baseline N = %d", n_before - n_after, n_after))

# ==============================================================================
# 2. Harmonize ZIB Items and Compute Scale Dimensions
# ==============================================================================
zib_clean <- data.frame(eid = zib_raw$attribute_1, stringsAsFactors = FALSE)

# (1) Demographic and socioeconomic indicators
# Gender: ZIB (2=female, 1=male) -> UKB (0=female, 1=male)
zib_clean$gender <- ifelse(zib_raw$Q2 == 2, 0, 
                           ifelse(zib_raw$Q2 == 1, 1, NA))

# Age: map Q1 raw codes to chronological age
q1_age_code <- trimws(as.character(zib_raw$Q1))

zib_clean$age_BL <- case_when(
  q1_age_code == "1"     ~ 15,
  q1_age_code == "2"     ~ 16,
  q1_age_code == "3"     ~ 17,
  q1_age_code == "4"     ~ 18,
  q1_age_code == "5"     ~ 19,
  q1_age_code == "6"     ~ 20,
  q1_age_code == "-oth-" ~ 20,
  q1_age_code == "7"     ~ 21,
  q1_age_code == "8"     ~ 22,
  q1_age_code == "9"     ~ 23,
  q1_age_code == "10"    ~ 24,
  q1_age_code == "11"    ~ 25,
  q1_age_code == "12"    ~ 26,
  q1_age_code == "13"    ~ 27,
  q1_age_code == "14"    ~ 28,
  q1_age_code == "15"    ~ 29,
  q1_age_code == "19"    ~ 33,
  TRUE                   ~ NA_real_
)

# Household SES (0-10; higher = higher SES)
zib_clean$HH_Income_BL <- as.numeric(zib_raw$Q17)

# Financial difficulty: ASLEC Q81[16] (1-5 -> 1; 0 -> 0)
zib_clean$Financial_Difficulties <- ifelse(is.na(zib_raw[["Q81[16]"]]), NA,
                                           ifelse(zib_raw[["Q81[16]"]] >= 1, 1, 0))

# (2) Social support and social engagement
# Close confidant support: ESPAD Q198[5] reverse-coded to 0-4 (5 - raw)
zib_clean$Been_In_Confiding_Relationship_FU1 <- 5 - as.numeric(zib_raw[["Q198[5]"]])

# Confiding in friends: ADJUST60 Q232[56] (1-5; higher = more frequent)
zib_clean$Social_Able_Confide_BL <- as.numeric(zib_raw[["Q232[56]"]])

# Loneliness composite: min-max normalize Q38[12] (0-2) and reverse-coded Q232[15] (6 - raw) to [0, 1] and average
loneliness_q38_norm  <- as.numeric(zib_raw[["Q38[12]"]]) / 2
loneliness_q232_norm <- (6 - as.numeric(zib_raw[["Q232[15]"]]) - 1) / 4
zib_clean$Loneliness_BL <- rowMeans(cbind(loneliness_q38_norm, loneliness_q232_norm), na.rm = TRUE)

# Social activity frequency: mean of ESPAD Q158[4] and Q158[6] (1-5)
zib_clean$Num_social_activity <- rowMeans(
  cbind(as.numeric(zib_raw[["Q158[4]"]]), as.numeric(zib_raw[["Q158[6]"]])),
  na.rm = TRUE
)

# Physical activity frequency: ESPAD Q158[2] (1-5)
zib_clean$MET_Minutes_Per_Week_Moderate_Activity_BL <- as.numeric(zib_raw[["Q158[2]"]])

# (3) Childhood Trauma Questionnaire (CTQ-SF) five subscales
ctq_rev_cols <- paste0("Q32[", c(2, 5, 7, 13, 19, 26, 28), "]")
ctq_scored <- zib_raw[, paste0("Q32[", 1:28, "]")]
for (col in ctq_rev_cols) {
  ctq_scored[[col]] <- 6 - as.numeric(ctq_scored[[col]])
}

# Emotional Abuse (UKB: Felt_Hated_As_Child_FU1)
zib_clean$Felt_Hated_As_Child_FU1 <- rowMeans(
  ctq_scored[, paste0("Q32[", c(3, 8, 14, 18, 25), "]")], na.rm = TRUE
)
# Physical Abuse (UKB: Phys_Abused_As_Child_FU1)
zib_clean$Phys_Abused_As_Child_FU1 <- rowMeans(
  ctq_scored[, paste0("Q32[", c(9, 11, 12, 15, 17), "]")], na.rm = TRUE
)
# Sexual Abuse (UKB: Sex_Molested_As_Child_FU1)
zib_clean$Sex_Molested_As_Child_FU1 <- rowMeans(
  ctq_scored[, paste0("Q32[", c(20, 21, 23, 24, 27), "]")], na.rm = TRUE
)
# Emotional Neglect (UKB: Felt_Loved_As_Child_FU1)
zib_clean$Felt_Loved_As_Child_FU1 <- rowMeans(
  ctq_scored[, paste0("Q32[", c(5, 7, 13, 19, 28), "]")], na.rm = TRUE
)
# Physical Neglect (UKB: Someone_Take_To_Doctor_As_Child_FU1)
zib_clean$Someone_Take_To_Doctor_As_Child_FU1 <- rowMeans(
  ctq_scored[, paste0("Q32[", c(1, 2, 4, 6, 26), "]")], na.rm = TRUE
)

# (4) Big Five Personality (CBF-PI-B, 40 items, 1-6 scale; 7 reverse-coded items: 7 - raw)
b5_rev_cols <- paste0("Q98[", c(5, 8, 13, 15, 20, 32, 36), "]")
b5_scored <- zib_raw[, paste0("Q98[", 1:40, "]")]
for (col in b5_rev_cols) {
  b5_scored[[col]] <- 7 - as.numeric(b5_scored[[col]])
}

# Agreeableness (UKB: Big5_warmth)
zib_clean$Big5_warmth <- rowMeans(
  b5_scored[, paste0("Q98[", c(3, 8, 13, 20, 23, 28, 33, 38), "]")], na.rm = TRUE
)
# Conscientiousness (UKB: Big5_diligence)
zib_clean$Big5_diligence <- rowMeans(
  b5_scored[, paste0("Q98[", c(2, 7, 12, 17, 22, 27, 32, 37), "]")], na.rm = TRUE
)
# Neuroticism (UKB: Big5_nervousness)
zib_clean$Big5_nervousness <- rowMeans(
  b5_scored[, paste0("Q98[", c(1, 6, 11, 16, 21, 26, 31, 36), "]")], na.rm = TRUE
)
# Openness (UKB: Big5_curiosity)
zib_clean$Big5_curiosity <- rowMeans(
  b5_scored[, paste0("Q98[", c(4, 9, 14, 18, 24, 29, 34, 39), "]")], na.rm = TRUE
)
# Extraversion (UKB: Big5_sociability)
zib_clean$Big5_sociability <- rowMeans(
  b5_scored[, paste0("Q98[", c(5, 10, 15, 19, 25, 30, 35, 40), "]")], na.rm = TRUE
)

# (5) Subjective satisfaction indicators
# Family satisfaction: Q201[1], Q201[2] (6 -> NA; reverse-coded via 6 - x)
q201_1_rec <- ifelse(zib_raw[["Q201[1]"]] == 6, NA, 6 - as.numeric(zib_raw[["Q201[1]"]]))
q201_2_rec <- ifelse(zib_raw[["Q201[2]"]] == 6, NA, 6 - as.numeric(zib_raw[["Q201[2]"]]))
zib_clean$Family_Relationship_Satisfaction_BL <- rowMeans(cbind(q201_1_rec, q201_2_rec), na.rm = TRUE)

# Friendship satisfaction: Q201[3] (6 -> NA; reverse-coded via 6 - x)
q201_3_rec <- ifelse(zib_raw[["Q201[3]"]] == 6, NA, 6 - as.numeric(zib_raw[["Q201[3]"]]))
zib_clean$Friendships_Satisfaction_BL <- q201_3_rec

# Financial satisfaction: Q196 reverse-coded via 8 - x (higher = more satisfied)
zib_clean$Financial_Situation_Satisfaction_BL <- 8 - as.numeric(zib_raw$Q196)

# ==============================================================================
# 3. Extract ZIB Test Dataset Aligned to Shared UKB Features
# ==============================================================================
# Shared feature list (CTQ dimensions excluded for trauma-independent prediction)
matched_predictors <- c(
  "gender", "age_BL", "HH_Income_BL", "Financial_Difficulties",
  "Been_In_Confiding_Relationship_FU1", "Social_Able_Confide_BL",
  "Loneliness_BL", "Num_social_activity",
  # "Felt_Loved_As_Child_FU1", "Phys_Abused_As_Child_FU1",
  # "Felt_Hated_As_Child_FU1", "Sex_Molested_As_Child_FU1",
  # "Someone_Take_To_Doctor_As_Child_FU1",
  "MET_Minutes_Per_Week_Moderate_Activity_BL",
  "Big5_warmth", "Big5_diligence", "Big5_nervousness", 
  "Big5_curiosity", "Big5_sociability",
  "Family_Relationship_Satisfaction_BL", "Friendships_Satisfaction_BL",
  "Financial_Situation_Satisfaction_BL"
)

# Extract ZIB test features
ZIB_test_dat <- zib_clean %>%
  transmute(eid, !!!syms(matched_predictors))

# Retain complete cases
ZIB_test_dat <- na.omit(ZIB_test_dat)
message(sprintf(">>> ZIB complete-case sample size: N = %d", nrow(ZIB_test_dat)))

# ==============================================================================
# 4. Load UKB Training Data on Shared Feature Subset
# ==============================================================================
if (!USE_SIMULATION) {
  message(">>> Loading UKB training dataset...")
  resilience_corr_rename_dat <- read.csv(ukb_dat_path)
} else {
  message(">>> [Simulation mode] Generating synthetic UKB training dataset...")
  n_ukb_sim <- 500
  resilience_corr_rename_dat <- as.data.frame(matrix(rnorm(n_ukb_sim * length(matched_predictors)), nrow = n_ukb_sim))
  colnames(resilience_corr_rename_dat) <- matched_predictors
  resilience_corr_rename_dat$eid <- sprintf("UKB_%06d", 1:n_ukb_sim)
  resilience_corr_rename_dat$self_resilience <- rnorm(n_ukb_sim, mean = 3.5, sd = 0.8) # Simulated resilience outcome
}

# Subset UKB to shared features + self_resilience
BRS_train_dat <- resilience_corr_rename_dat %>%
  transmute(
    eid,
    !!!syms(matched_predictors),
    self_resilience
  )

# Retain complete cases
BRS_train_dat <- na.omit(BRS_train_dat)
message(sprintf(">>> UKB training complete-case sample size: N = %d", nrow(BRS_train_dat)))

# ------------------------------------------------------------------------------
# 5. Within-Cohort Standardization and Matrix Construction
# ------------------------------------------------------------------------------
X_colnames <- matched_predictors
Y_colnames <- "self_resilience"

# Standardize training and test predictors independently
BRS_train_dat[, X_colnames] <- scale(BRS_train_dat[, X_colnames])
ZIB_test_dat[, X_colnames]  <- scale(ZIB_test_dat[, X_colnames])

# Build predictor matrices
X_train_matrix <- as.matrix(BRS_train_dat[, X_colnames])
Y_train_matrix <- as.matrix(BRS_train_dat[, Y_colnames])
X_test_matrix  <- as.matrix(ZIB_test_dat[, X_colnames])

# ------------------------------------------------------------------------------
# 6. Fit PLSR Model and Select Optimal Components via Cross-Validation
# ------------------------------------------------------------------------------
message(">>> Fitting full PLSR model with cross-validation on UKB subset...")
my_plsr <- plsr(
  Y_train_matrix ~ X_train_matrix, 
  ncomp = length(X_colnames), 
  scale = TRUE, 
  validation = "CV"
)

# Select optimal component count via randomization test
best_ncomp <- selectNcomp(my_plsr, method = "randomization", plot = FALSE)
# Fallback to minimum RMSEP component if needed
if (is.null(best_ncomp) || is.na(best_ncomp) || length(best_ncomp) == 0 || best_ncomp == 0) {
  best_ncomp <- which.min(RMSEP(my_plsr)$val[1, 1, -1])
}
message(sprintf(">>> Selected optimal PLSR components: %d", best_ncomp))

# Refit final PLSR model with optimal component count
best_model <- plsr(
  Y_train_matrix ~ X_train_matrix, 
  ncomp = best_ncomp, 
  scale = TRUE, 
  validation = "CV"
)

# ==============================================================================
# 7. Predict Resilience Scores in the ZIB Cohort
# ==============================================================================
message(">>> Predicting resilience scores in ZIB...")
test_predictions <- as.matrix(data.frame(predict(best_model, ncomp = best_ncomp, newdata = X_test_matrix)))

# Combine IDs and predicted scores
predicted_ZIB_dat <- ZIB_test_dat[, c("eid"), drop = FALSE]
predicted_ZIB_dat$pred_resilience_ZIB <- as.numeric(test_predictions)
colnames(predicted_ZIB_dat) <- c("attribute_1", "pred_resilience_ZIB")

# Preview predictions
cat("\n=== ZIB Predicted Resilience Scores (First 10 Rows) ===\n")
print(head(predicted_ZIB_dat, 10))

# ==============================================================================
# 8. Save Retrained Model and Predicted Scores
# ==============================================================================
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}

saveRDS(
  best_model,
  file = file.path(out_dir, "PLSR_resilience_model_ZIB_subset.rds")
)

write.csv(
  predicted_ZIB_dat,
  file = file.path(out_dir, "ZIB_predicted_resilience.csv"),
  row.names = FALSE
)

message(sprintf(">>> Saved PLSR model: %s", file.path(out_dir, "PLSR_resilience_model_ZIB_subset.rds")))
message(sprintf(">>> Exported ZIB predictions: %s", file.path(out_dir, "ZIB_predicted_resilience.csv")))

# Log total baseline participants after FU removal
message(sprintf("Total baseline participants (excluding FU): N = %d", nrow(zib_raw)))

# Log complete-case sample size
message(sprintf("Complete-case participants with predicted scores: N = %d", nrow(ZIB_test_dat)))