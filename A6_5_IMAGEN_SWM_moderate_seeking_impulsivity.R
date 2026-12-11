# IMAGEN: Moderation of Sensation Seeking on Impulsivity
# Outcome: SURPS Impulsivity
# Predictor: SURPS Sensation Seeking
# Moderators: predicted resilience, SWM between errors, SWM strategy
# No residualization; continuous variables are mean-centered.

behavior_file <- "/home1/yangzy/IMAGEN_PRS_group_analysis/TableS10_behavior_long.csv"
score_file <- "/home1/yangzy/Documents/ongoing_project/child_maltreatment_UKB/Resilience_modle/IMAGEN_resilience_model_scores.csv"
cova_file <- "/home1/yangzy/IMAGEN_PRS_group_analysis/IMAGEN_Cova_subject_jia.csv"
out_dir <- "/home1/yangzy/IMAGEN_PRS_group_analysis/Moderate_sensation_seeking_impulsive"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

id_norm <- function(x) {
  x <- sub("^0+", "", as.character(x))
  x[x == ""] <- "0"
  x
}

beh <- read.csv(behavior_file, stringsAsFactors = FALSE, check.names = FALSE)
beh$eid <- id_norm(beh$eid)
beh$value <- suppressWarnings(as.numeric(beh$value))

get_behavior <- function(name, new_name) {
  z <- beh[beh$behavior_name == name, c("eid", "value")]
  names(z)[2] <- new_name
  z <- aggregate(z[[new_name]], list(eid = z$eid), mean, na.rm = TRUE)
  names(z)[2] <- new_name
  z
}

ss <- get_behavior("Enviroment-SURPS_Sensation_Seeking", "sensation_seeking")
imp <- get_behavior("Enviroment-SURPS_Impulsivity", "impulsivity")
swm_errors <- get_behavior("Cognitive-swm_between_errors", "swm_between_errors")
swm_strategy <- get_behavior("Cognitive-swm_strategy", "swm_strategy")

scores <- read.csv(score_file, stringsAsFactors = FALSE, check.names = FALSE)
names(scores)[1] <- "eid"
scores$eid <- id_norm(scores$eid)
scores <- scores[, c("eid", "pred_resilience_IMAGEN")]
scores$pred_resilience_IMAGEN <- as.numeric(scores$pred_resilience_IMAGEN)

cova <- read.csv(cova_file, stringsAsFactors = FALSE, check.names = FALSE)
names(cova)[1] <- "eid"
cova$eid <- id_norm(cova$eid)
cova_cols <- c("Handedness", paste0("Site", 1:6), "Gender")
stopifnot(all(cova_cols %in% names(cova)))
cova <- cova[, c("eid", cova_cols)]

dat <- Reduce(function(x, y) merge(x, y, by = "eid", all = FALSE),
              list(ss, imp, swm_errors, swm_strategy, scores, cova))

fit_moderation <- function(dat, moderator, label) {
  vars <- c("impulsivity", "sensation_seeking", moderator, cova_cols)
  z <- dat[complete.cases(dat[, vars]), vars]
  z$ss_c <- z$sensation_seeking - mean(z$sensation_seeking)
  z$mod_c <- z[[moderator]] - mean(z[[moderator]])
  f <- as.formula(paste("impulsivity ~ ss_c * mod_c +",
                        paste(cova_cols, collapse = " + ")))
  m <- lm(f, data = z)
  co <- summary(m)$coefficients
  interaction <- "ss_c:mod_c"
  b <- co[interaction, "Estimate"]
  se <- co[interaction, "Std. Error"]
  t <- co[interaction, "t value"]
  p <- co[interaction, "Pr(>|t|)"]
  mod_sd <- sd(z$mod_c)
  ss_mean <- mean(z$ss_c)
  slopes <- data.frame(
    moderator_level = c("-1 SD", "Mean", "+1 SD"),
    moderator_value = c(-mod_sd, 0, mod_sd),
    slope_SensationSeeking = c(
      co["ss_c", "Estimate"] - b * mod_sd,
      co["ss_c", "Estimate"],
      co["ss_c", "Estimate"] + b * mod_sd),
    stringsAsFactors = FALSE)
  slopes$SE <- sqrt(co["ss_c", "Std. Error"]^2 +
                      slopes$moderator_value^2 * se^2 +
                      2 * slopes$moderator_value * vcov(m)["ss_c", interaction])
  slopes$t <- slopes$slope_SensationSeeking / slopes$SE
  slopes$df <- df.residual(m)
  slopes$p <- 2 * pt(abs(slopes$t), df = slopes$df, lower.tail = FALSE)
  list(
    summary = data.frame(model = label, n = nrow(z), df_residual = df.residual(m),
                         beta_interaction = b, SE_interaction = se,
                         t_interaction = t, p_interaction = p,
                         R2 = summary(m)$r.squared,
                         adj_R2 = summary(m)$adj.r.squared),
    slopes = data.frame(model = label, slopes, row.names = NULL))
}

fits <- list(
  fit_moderation(dat, "pred_resilience_IMAGEN", "predicted_resilience"),
  fit_moderation(dat, "swm_between_errors", "SWM_between_errors"),
  fit_moderation(dat, "swm_strategy", "SWM_strategy")
)

interaction_results <- do.call(rbind, lapply(fits, `[[`, "summary"))
interaction_results$q_BH <- p.adjust(interaction_results$p_interaction, method = "BH")
simple_slopes <- do.call(rbind, lapply(fits, `[[`, "slopes"))

write.csv(interaction_results,
          file.path(out_dir, "SURPS_SensationSeeking_Impulsivity_moderation_interactions.csv"),
          row.names = FALSE)
write.csv(simple_slopes,
          file.path(out_dir, "SURPS_SensationSeeking_Impulsivity_moderation_simple_slopes.csv"),
          row.names = FALSE)

cat("MODERATION_ANALYSIS_COMPLETE\n")
print(interaction_results)
print(simple_slopes)

# ==============================================================================
# 7. Visualize moderation effects
# Outcome: SURPS Impulsivity
# Predictor: SURPS Sensation Seeking
# Moderators:
#   1. Predicted resilience
#   2. SWM between errors
#   3. SWM strategy
#
# Continuous variables are mean-centered.
# Shaded areas represent 95% confidence intervals.
# ==============================================================================

library(ggplot2)
library(patchwork)

# ------------------------------------------------------------------------------
# 7.1 Prepare data
# ------------------------------------------------------------------------------

# Use the same merged dataset: dat
# Use the same covariates: cova_cols

# Define covariate types
factor_covars <- c("Handedness", paste0("Site", 1:6), "Gender")

# Convert categorical covariates to factors
for (v in factor_covars) {
  dat[[v]] <- as.factor(dat[[v]])
}

# ------------------------------------------------------------------------------
# 7.2 Function to fit model and generate predictions
# ------------------------------------------------------------------------------

plot_moderation <- function(dat, moderator, panel_title) {
  
  # --------------------------------------------------------------------------
  # 1. Prepare complete-case data
  # --------------------------------------------------------------------------
  
  vars <- c(
    "impulsivity",
    "sensation_seeking",
    moderator,
    cova_cols
  )
  
  z <- dat[complete.cases(dat[, vars, drop = FALSE]), vars,
           drop = FALSE]
  
  # Convert categorical covariates to factors
  factor_covars <- intersect(
    c("Handedness", paste0("Site", 1:6), "Gender"),
    cova_cols
  )
  
  for (v in factor_covars) {
    z[[v]] <- droplevels(as.factor(z[[v]]))
  }
  
  # Remove categorical covariates with fewer than two observed levels
  valid_factor_covars <- factor_covars[
    vapply(
      factor_covars,
      function(v) nlevels(z[[v]]) >= 2,
      logical(1)
    )
  ]
  
  dropped_factor_covars <- setdiff(
    factor_covars,
    valid_factor_covars
  )
  
  if (length(dropped_factor_covars) > 0) {
    message(
      panel_title,
      ": Removed categorical covariates with fewer than 2 levels: ",
      paste(dropped_factor_covars, collapse = ", ")
    )
  }
  
  # Keep continuous covariates
  continuous_covars <- setdiff(
    cova_cols,
    factor_covars
  )
  
  # Retain continuous covariates with non-zero variance
  valid_continuous_covars <- continuous_covars[
    vapply(
      continuous_covars,
      function(v) {
        is.finite(sd(z[[v]])) && sd(z[[v]]) > 0
      },
      logical(1)
    )
  ]
  
  dropped_continuous_covars <- setdiff(
    continuous_covars,
    valid_continuous_covars
  )
  
  if (length(dropped_continuous_covars) > 0) {
    message(
      panel_title,
      ": Removed continuous covariates with zero variance: ",
      paste(dropped_continuous_covars, collapse = ", ")
    )
  }
  
  # Covariates retained in this model
  model_covars <- c(
    valid_factor_covars,
    valid_continuous_covars
  )
  
  # --------------------------------------------------------------------------
  # 2. Center predictor and moderator
  # --------------------------------------------------------------------------
  
  z$ss_c <- z$sensation_seeking -
    mean(z$sensation_seeking)
  
  z$mod_c <- z[[moderator]] -
    mean(z[[moderator]])
  
  # --------------------------------------------------------------------------
  # 3. Fit moderation model
  # --------------------------------------------------------------------------
  
  formula_model <- as.formula(
    paste(
      "impulsivity ~ ss_c * mod_c",
      if (length(model_covars) > 0) {
        paste("+", paste(model_covars, collapse = " + "))
      } else {
        ""
      }
    )
  )
  
  model <- lm(
    formula_model,
    data = z
  )
  
  # --------------------------------------------------------------------------
  # 4. Define moderator levels
  # --------------------------------------------------------------------------
  
  mod_sd <- sd(z$mod_c)
  
  if (!is.finite(mod_sd) || mod_sd == 0) {
    stop(
      "Moderator has zero variance: ",
      moderator
    )
  }
  
  mod_levels <- c(
    "-1 SD" = -mod_sd,
    "Mean" = 0,
    "+1 SD" = mod_sd
  )
  
  # --------------------------------------------------------------------------
  # 5. Generate prediction grid
  # --------------------------------------------------------------------------
  
  ss_range <- seq(
    min(z$ss_c),
    max(z$ss_c),
    length.out = 100
  )
  
  pred <- expand.grid(
    ss_c = ss_range,
    mod_c = unname(mod_levels),
    KEEP.OUT.ATTRS = FALSE
  )
  
  pred$Moderator_level <- factor(
    pred$mod_c,
    levels = unname(mod_levels),
    labels = names(mod_levels)
  )
  
  # Set covariates to representative values
  for (v in model_covars) {
    
    if (v %in% valid_factor_covars) {
      
      tab <- table(z[[v]])
      
      ref_level <- names(tab)[which.max(tab)]
      
      pred[[v]] <- factor(
        ref_level,
        levels = levels(z[[v]])
      )
      
    } else {
      
      pred[[v]] <- mean(z[[v]])
      
    }
  }
  
  # --------------------------------------------------------------------------
  # 6. Calculate predictions and 95% confidence intervals
  # --------------------------------------------------------------------------
  
  pred_result <- predict(
    model,
    newdata = pred,
    se.fit = TRUE
  )
  
  pred$fit <- as.numeric(pred_result$fit)
  pred$se <- as.numeric(pred_result$se.fit)
  
  t_crit <- qt(
    0.975,
    df = df.residual(model)
  )
  
  pred$lower <- pred$fit - t_crit * pred$se
  pred$upper <- pred$fit + t_crit * pred$se
  
  # --------------------------------------------------------------------------
  # 7. Extract interaction statistics
  # --------------------------------------------------------------------------
  
  co <- summary(model)$coefficients
  
  interaction_term <- "ss_c:mod_c"
  
  beta <- co[interaction_term, "Estimate"]
  p_value <- co[interaction_term, "Pr(>|t|)"]
  
  p_label <- if (p_value < 0.001) {
    "Interaction p < 0.001"
  } else {
    paste0(
      "Interaction p = ",
      sprintf("%.3f", p_value)
    )
  }
  
  # --------------------------------------------------------------------------
  # 8. Plot
  # --------------------------------------------------------------------------
  
  p <- ggplot(
    pred,
    aes(
      x = ss_c,
      y = fit,
      color = Moderator_level,
      fill = Moderator_level,
      linetype = Moderator_level
    )
  ) +
    
    geom_ribbon(
      aes(ymin = lower, ymax = upper),
      alpha = 0.12,
      color = NA
    ) +
    
    geom_line(
      linewidth = 1
    ) +
    
    scale_color_manual(
      values = c(
        "-1 SD" = "#0072B2",
        "Mean" = "#333333",
        "+1 SD" = "#D55E00"
      ),
      breaks = c("-1 SD", "Mean", "+1 SD")
    ) +
    
    scale_fill_manual(
      values = c(
        "-1 SD" = "#0072B2",
        "Mean" = "#333333",
        "+1 SD" = "#D55E00"
      ),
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
      title = panel_title,
      subtitle = p_label,
      x = "SURPS Sensation Seeking (centered)",
      y = "Predicted SURPS Impulsivity",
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
  
  # --------------------------------------------------------------------------
  # 9. Return results
  # --------------------------------------------------------------------------
  
  list(
    plot = p,
    model = model,
    predictions = pred,
    interaction = data.frame(
      moderator = moderator,
      beta_interaction = beta,
      p_interaction = p_value,
      n = nrow(z),
      stringsAsFactors = FALSE
    )
  )
}


# ------------------------------------------------------------------------------
# 7.3 Generate the three moderation plots
# ------------------------------------------------------------------------------

p_resilience <- plot_moderation(
  dat,
  moderator = "pred_resilience_IMAGEN",
  panel_title = "A. Predicted resilience"
)

p_swm_errors <- plot_moderation(
  dat,
  moderator = "swm_between_errors",
  panel_title = "B. SWM between errors"
)

p_swm_strategy <- plot_moderation(
  dat,
  moderator = "swm_strategy",
  panel_title = "C. SWM strategy"
)


# ------------------------------------------------------------------------------
# 7.4 Combine plots
# ------------------------------------------------------------------------------

combined_plot <- (
  p_resilience$plot |
    p_swm_errors$plot |
    p_swm_strategy$plot
) +
  plot_layout(
    guides = "collect"
  ) &
  theme(
    legend.position = "bottom"
  )

# Display combined plot
print(combined_plot)


# ------------------------------------------------------------------------------
# 7.5 Save figures
# ------------------------------------------------------------------------------

ggsave(
  filename = file.path(
    out_dir,
    "SURPS_SensationSeeking_Impulsivity_moderation.png"
  ),
  plot = combined_plot,
  width = 10,
  height = 4,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = file.path(
    out_dir,
    "SURPS_SensationSeeking_Impulsivity_moderation.pdf"
  ),
  plot = combined_plot,
  width = 10,
  height = 4,
  device = "pdf",
  bg = "white"
)


# ------------------------------------------------------------------------------
# 7.6 Export interaction statistics
# ------------------------------------------------------------------------------

interaction_plot_results <- do.call(
  rbind,
  list(
    p_resilience$interaction,
    p_swm_errors$interaction,
    p_swm_strategy$interaction
  )
)

interaction_plot_results$q_BH <- p.adjust(
  interaction_plot_results$p_interaction,
  method = "BH"
)

write.csv(
  interaction_plot_results,
  file.path(
    out_dir,
    "SURPS_SensationSeeking_Impulsivity_moderation_plot_statistics.csv"
  ),
  row.names = FALSE
)

cat("\nModeration plots saved to:\n")
cat(out_dir, "\n\n")

print(interaction_plot_results)