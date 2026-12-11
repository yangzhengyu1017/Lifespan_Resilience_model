# ==============================================================================
# IMAGEN: Hotelling's T-squared Comparison of Psychiatric Polygenic Risk Scores
# Compares 6 psychiatric PRS (ADHD, MDD3, Anxiety1_2, OCD, ASD, ED) between
# Model-Resilient (Group 1) and Model-Vulnerable (Group 2) participants,
# both unadjusted and covariate-adjusted (handedness, site, gender, PC1-PC10).
# ==============================================================================

library(data.table)

o <- '/home1/yangzy/IMAGEN_PRS_group_analysis'
id <- function(x) sub('^0+', '', as.character(x))
score_file <- '/home1/yangzy/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/IMAGEN_resilience_model_scores.csv'
covar_file <- file.path(o, 'IMAGEN_Cova_subject_jia.csv')
pc_file <- paste0('/home1/ISTBI_data/XIC/Gene_data_All/IMAGEN_Gene_TOPMed/',
                  'imputed_plink_qc_merge_rs/imagen_impute_clean_pca_xic.eigenvec')
prs_names <- c('ADHD','MDD3','Anxiety1_2','OCD','ASD','ED')

s <- fread(score_file); covar <- fread(covar_file)
setnames(s, 1L, 'eid'); setnames(covar, 1L, 'eid')
s[, eid := id(eid)]; covar[, eid := id(eid)]
s <- s[Model_resilience %in% c(1, 2)]
s[, Group := factor(Model_resilience, levels=c(1,2),
                    labels=c('model_resilient','model_vulnerable'))]

all <- s[, .(eid, Group, Model_resilience)]
for (nm in prs_names) {
  p <- fread(file.path(o, paste0(nm, '_PRS_mean_from_mat.csv')))
  setnames(p, 1L, 'eid'); p[, eid := id(eid)]
  all <- merge(all, p[, c('eid', nm), with=FALSE], by='eid')
}

pc <- fread(pc_file)
setnames(pc, 1L, 'eid'); pc[, eid := id(eid)]
pc <- pc[, c('eid', paste0('PC', 1:10)), with=FALSE]
all <- merge(all, covar, by='eid')
all <- merge(all, pc, by='eid')
covars <- c('Handedness', paste0('Site', 1:6), 'Gender', paste0('PC', 1:10))
needed <- c(prs_names, covars)
all <- all[complete.cases(all[, needed, with=FALSE])]

hotelling <- function(d, vars, label) {
  x1 <- as.matrix(d[Group == 'model_resilient', vars, with=FALSE])
  x2 <- as.matrix(d[Group == 'model_vulnerable', vars, with=FALSE])
  n1 <- nrow(x1); n2 <- nrow(x2); p <- ncol(x1)
  diff <- colMeans(x1) - colMeans(x2)
  S1 <- cov(x1); S2 <- cov(x2)
  Sp <- ((n1-1)*S1 + (n2-1)*S2)/(n1+n2-2)
  T2 <- as.numeric(n1*n2/(n1+n2) * t(diff) %*% solve(Sp, diff))
  Fv <- (n1+n2-p-1)/(p*(n1+n2-2))*T2
  data.table(model=label, n_resilient=n1, n_vulnerable=n2, n_variables=p,
             T2=T2, F=Fv, df1=p, df2=n1+n2-p-1,
             p_value=pf(Fv, p, n1+n2-p-1, lower.tail=FALSE))
}

raw <- hotelling(all, prs_names, 'unadjusted')
adj <- copy(all)
for (v in prs_names) {
  adj[, (v) := resid(lm(as.formula(paste(v, '~', paste(covars, collapse=' + '))), data=adj))]
}
adjusted <- hotelling(adj, prs_names, 'covariate_adjusted_PC1_PC10')
results <- rbind(raw, adjusted)
fwrite(results, file.path(o, 'Hotelling_T2_PRS_selected6_groups12_PC1_PC10.csv'))

diffs <- data.table(PRS=prs_names,
  mean_resilient=colMeans(all[Group=='model_resilient', prs_names, with=FALSE]),
  mean_vulnerable=colMeans(all[Group=='model_vulnerable', prs_names, with=FALSE]))
diffs[, difference_resilient_minus_vulnerable := mean_resilient - mean_vulnerable]
fwrite(diffs, file.path(o, 'Hotelling_T2_PRS_selected6_mean_differences_groups12_PC1_PC10.csv'))
fwrite(all, file.path(o, 'Hotelling_T2_PRS_selected6_analysis_data_groups12_PC1_PC10.csv'))
