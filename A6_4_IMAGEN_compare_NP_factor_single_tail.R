# ==============================================================================
# IMAGEN: Neuropsychopathology (NP) Factor Comparison (One-Tailed Test)
# Compares NP factor scores between Model-Resilient and Model-Vulnerable groups,
# computes adjusted and unadjusted Cohen's d, and generates comparison plots.
# ==============================================================================

library(data.table)
library(ggplot2)

out_dir <- '/home1/yangzy/IMAGEN_PRS_group_analysis'
id <- function(x) sub('^0+', '', as.character(x))

np <- fread('/home1/yangzy/np_factor_export.csv', col.names = c('eid', 'NP_factor'))
scores <- fread('/home1/yangzy/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/IMAGEN_resilience_model_scores.csv')
covar <- fread(file.path(out_dir, 'IMAGEN_Cova_subject_jia.csv'))

setnames(scores, 1L, 'eid'); setnames(covar, 1L, 'eid')
scores[, eid := id(eid)]; covar[, eid := id(eid)]; np[, eid := id(eid)]

# Retain Group 1 (Model-resilient) and Group 2 (Model-vulnerable) only
scores <- scores[Model_resilience %in% c(1, 2)]
scores[, Group := factor(Model_resilience, levels = c(1, 2), labels = c('Model-resilient', 'Model-vulnerable'))]

keep <- c('NP_factor', 'Group', 'Handedness', 'Site1', 'Site2', 'Site3', 'Site4', 'Site5', 'Site6', 'Gender')
d <- merge(merge(scores[, .(eid, Group)], np, by = 'eid'), covar, by = 'eid')
d <- d[complete.cases(d[, ..keep])]

covars <- 'Handedness + Site1 + Site2 + Site3 + Site4 + Site5 + Site6 + Gender'

# Fit linear regression (reference: Model-resilient; effect = Vulnerable - Resilient)
# One-tailed test for hypothesis Resilient < Vulnerable (lower.tail = FALSE)
fit1 <- lm(as.formula(paste('NP_factor ~ Group +', covars)), data = d)
co <- summary(fit1)$coefficients['GroupModel-vulnerable', ]

t_val_overall <- co['t value']
df_val_overall <- df.residual(fit1)
p_one_overall <- pt(t_val_overall, df = df_val_overall, lower.tail = FALSE)

overall <- data.table(
  N = nrow(d), 
  beta = co['Estimate'],
  SE = co['Std. Error'],
  t = t_val_overall, 
  df = df_val_overall, 
  p_two_tailed = co['Pr(>|t|)'],
  p_one_tailed = p_one_overall,
  p = p_one_overall  # One-tailed p-value for plotting and export
)

# Restrict comparison to Groups 1 and 2
pairs <- list(c('Model-resilient', 'Model-vulnerable'))

run_pair <- function(pair) {
  z <- d[Group %in% pair]; z[, Group := droplevels(Group)]
  fit <- lm(as.formula(paste('NP_factor ~ Group +', covars)), data = z)
  co_pair <- summary(fit)$coefficients[paste0('Group', pair[2]), ]
  
  t_val <- co_pair['t value']
  df_val <- df.residual(fit)
  # One-tailed test for Vulnerable > Resilient (lower.tail = FALSE)
  p_one <- pt(t_val, df = df_val, lower.tail = FALSE)
  
  data.table(
    comparison = paste(pair[2], 'vs', pair[1]), 
    group1 = pair[1], 
    group2 = pair[2], 
    N = nrow(z), 
    beta_group2_minus_group1 = co_pair['Estimate'], 
    SE = co_pair['Std. Error'], 
    t = t_val, 
    df = df_val, 
    p_two_tailed = co_pair['Pr(>|t|)'],
    p_one_tailed = p_one,
    p = p_one
  )
}

pairwise <- rbindlist(lapply(pairs, run_pair))
gstats <- d[, .(N = .N, mean = mean(NP_factor), SD = sd(NP_factor)), by = Group]

# Map p-values to significance labels (*** p < 0.001, ** p < 0.01, * p < 0.05)
stars <- function(p) ifelse(p < .001, '***', ifelse(p < .01, '**', ifelse(p < .05, '*', 'ns')))
pairwise[, label := paste0(stars(p), '\n(p=', format.pval(p, digits = 2, eps = .001), ')')]

ymax <- max(d$NP_factor, na.rm = TRUE)
yrange <- diff(range(d$NP_factor, na.rm = TRUE))
if (yrange == 0) yrange <- 1

# Annotation y-position for two-group comparison
ann <- data.table(xmin = 1, xmax = 2, y = ymax + yrange * .08, label = pairwise$label)

p <- ggplot(d, aes(x = Group, y = NP_factor, fill = Group)) +
  geom_violin(width = .85, alpha = .22, colour = NA, trim = FALSE) +
  geom_boxplot(width = .28, outlier.shape = NA, linewidth = .35, colour = 'black', alpha = .75) +
  geom_jitter(width = .10, height = 0, size = 1.2, alpha = .35, colour = 'black') +
  stat_summary(fun = mean, geom = 'point', shape = 23, size = 2.4, fill = 'white', colour = 'black') +
  geom_segment(data = ann, aes(x = xmin, xend = xmax, y = y, yend = y), inherit.aes = FALSE, linewidth = .35) +
  geom_segment(data = ann, aes(x = xmin, xend = xmin, y = y, yend = y - yrange*.025), inherit.aes = FALSE, linewidth = .35) +
  geom_segment(data = ann, aes(x = xmax, xend = xmax, y = y, yend = y - yrange*.025), inherit.aes = FALSE, linewidth = .35) +
  geom_text(data = ann, aes(x = (xmin + xmax)/2, y = y + yrange*.015, label = label), inherit.aes = FALSE, size = 3.0, lineheight = .9) +
  scale_fill_manual(values = c('Model-resilient' = '#84C3B7', 'Model-vulnerable' = '#E68B81')) +
  labs(
    x = NULL, 
    y = 'NP factor', 
    title = 'NP factor: Resilient vs. Vulnerable', 
    subtitle = sprintf('Adjusted comparison: t(%d) = %.2f, one-tailed p = %.3f', overall$df, overall$t, overall$p)
  ) +
  coord_cartesian(ylim = c(min(d$NP_factor) - yrange*.05, ymax + yrange*.25), clip = 'off') +
  theme_classic(base_size = 11) + 
  theme(
    legend.position = 'none', 
    axis.text.x = element_text(size = 10), 
    axis.title.y = element_text(size = 11), 
    plot.title = element_text(face = 'bold', size = 12), 
    plot.subtitle = element_text(size = 9), 
    plot.margin = margin(8, 8, 8, 8)
  )

# Export results and figures
fwrite(gstats, file.path(out_dir, 'IMAGEN_NP_factor_groups12_plot_descriptives.csv'))
fwrite(overall, file.path(out_dir, 'IMAGEN_NP_factor_groups12_overall_ANCOVA.csv'))
fwrite(pairwise, file.path(out_dir, 'IMAGEN_NP_factor_groups12_comparison.csv'))

ggsave(file.path(out_dir, 'IMAGEN_NP_factor_groups12.png'), p, width = 80, height = 70, units = 'mm', dpi = 600, bg = 'white')
ggsave(file.path(out_dir, 'IMAGEN_NP_factor_groups12.pdf'), p, width = 80, height = 70, units = 'mm', device = cairo_pdf)
if (requireNamespace('svglite', quietly = TRUE)) {
  ggsave(file.path(out_dir, 'IMAGEN_NP_factor_groups12.svg'), p, width = 80, height = 70, units = 'mm', device = svglite::svglite)
}

print(overall)
print(gstats)
print(pairwise)

# ==============================================================================
# Compute Cohen's d effect sizes
# ==============================================================================

# 1. Unadjusted Cohen's d from raw group means and pooled SD
stats_resilient <- gstats[Group == 'Model-resilient']
stats_vulnerable <- gstats[Group == 'Model-vulnerable']

n1 <- stats_resilient$N
n2 <- stats_vulnerable$N
m1 <- stats_resilient$mean
m2 <- stats_vulnerable$mean
sd1 <- stats_resilient$SD
sd2 <- stats_vulnerable$SD

sd_pooled <- sqrt( ((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2) )
cohens_d_raw <- (m2 - m1) / sd_pooled

# 2. Covariate-adjusted Cohen's d derived from regression t-statistic
t_val <- overall$t
df_val <- overall$df
cohens_d_adjusted <- (2 * t_val) / sqrt(df_val)

# 3. Compile and print effect size summary
cohens_d_table <- data.table(
  Metric = 'NP_factor',
  N_resilient = n1,
  N_vulnerable = n2,
  Mean_resilient = m1,
  Mean_vulnerable = m2,
  Cohen_d_raw = cohens_d_raw,
  Cohen_d_adjusted = cohens_d_adjusted,
  p_one_tailed = overall$p_one_tailed,
  p_two_tailed = overall$p_two_tailed
)

print("=== Cohen's d Effect Size Summary ===")
print(cohens_d_table)

