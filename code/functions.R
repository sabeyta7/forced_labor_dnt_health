##========================================##
##      PEMS India Baseline Analysis      ##
##========================================##

#------Reading in Libraries
library(readxl)
library(openxlsx)
library(dplyr)
library(ggplot2)
library(tidyverse)
library(tibble)
library(tableone)
library(report)
library(knitr)
library(kableExtra)
library(corrplot)
library(car)
library(qgraph)
library(tidyr)
library(htmlTable)
library(binom)
library(patchwork)
library(gridExtra)
library(stringdist)
library(stringr)
library(lme4)
library(Matrix)
library(glmmTMB)
library(broom.mixed)
library(data.table)
library(ordinal)
library(brant)
library(MASS)
library(lmerTest)
library(ggsci)


##====================##
##  Functions Setup   ##
##====================##

#-------Looking at missing data and filling in missing values for exploitation variables
analyze_missing_exploitation <- function(data, exploitation_vars) { 
  # For specifically the exploitation variables, we are looking at those who 
  # responded to at least one of the exploitation questions and filling in
  # missing values with 0 for those indiviudals. If individuals missed the
  # entire block of exploitation questions, we will drop them from the analysis.
  all_vars <- list(dichotomous = exploitation_vars)
  missing_counts <- rowSums(is.na(data[exploitation_vars]))
  total_vars <- length(exploitation_vars)
  all_missing <- missing_counts == total_vars
  partial_missing <- missing_counts > 0 & missing_counts < total_vars
  data_processed <- data
  for(var_list in all_vars) {
    for(var in var_list) {
      data_processed[partial_missing, var] <- ifelse(is.na(data_processed[partial_missing, var]),0,data_processed[partial_missing, var])
    }
  }
  summary <- list(
    total_rows = nrow(data),
    rows_dropped = sum(all_missing),
    rows_with_fills = sum(partial_missing),
    total_fills_dichotomous = sum(is.na(data[partial_missing, exploitation_vars])),
    percent_dropped = round(sum(all_missing) / nrow(data) * 100, 2)
  )
  data_processed <- data_processed[!all_missing, ]
  return(list(
    data = data_processed,
    summary = summary
  ))
}

#---------Function to get predicitons and clustered CIs for the sake of plotting
get_overall_predictions <- function(data, outcome_var) {
    formula_str <- paste0(outcome_var, " ~ (1|X1.3.Hamlet)")
    model <- glmer(as.formula(formula_str),
            family = binomial,
            data = data,
            control = glmerControl(optimizer = "bobyqa",
            optCtrl = list(maxfun = 2e5)))
    intercept <- fixef(model)[1]
    ci <- confint(model, parm = "(Intercept)", level = 0.95, method = "Wald")
    estimate <- plogis(intercept)
    lower_ci <- plogis(ci[1])
    upper_ci <- plogis(ci[2])
    n_obs <- sum(!is.na(data[[outcome_var]]))
    n_hamlets <- length(unique(data$X1.3.Hamlet))
    data.frame(
        Outcome = outcome_var,
        Overall_Estimate = estimate,
        Overall_Lower_CI = lower_ci,
        Overall_Upper_CI = upper_ci,
        Overall_N = n_obs,
        Overall_Hamlets = n_hamlets
    )
}

#----------Function to run multivariate mixed effects logistic regression
run_multivariate <- function(data, outcome, predictors) {
  # Running a similar function as above but now with all predictors in the model.
  # Again, printing missingness and any warnings during model fitting.
  data_clean <- data[complete.cases(data[c(predictors, outcome, "X1.3.Hamlet")]), ]
  formula <- as.formula(paste0(outcome, " ~ ", paste(predictors, collapse = " + "), " + (1|X1.3.Hamlet)"))
  model <- glmer(formula, family = binomial, data = data_clean, control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
  vc <- VarCorr(model)
  hamlet_variance <- attr(vc$X1.3.Hamlet, "stddev")^2
  residual_variance <- (pi^2) / 3
  icc <- hamlet_variance / (hamlet_variance + residual_variance)
  print(paste("ICC for", outcome, ":", round(icc, 3)))
  coefs <- tidy(model, conf.int = TRUE, exponentiate = TRUE)
  coefs <- coefs[coefs$term != "(Intercept)",]
  coefs$model_type <- "multivariate"
  coefs$icc <- icc
  return(coefs)
}

#----------Function to run multivariate mixed effects logistic regression
health_models <- function(data, outcome, predictors, exploitation_var) {
  # Running a similar function as above but now with all predictors in the model.
  # Again, printing missingness and any warnings during model fitting.
  data_clean <- data[complete.cases(data[c(predictors, exploitation_var, outcome, "X1.3.Hamlet")]), ]
  formula <- as.formula(paste0(outcome, " ~ ", paste(predictors, collapse = " + "), " + ", exploitation_var, " + (1|X1.3.Hamlet)"))
  model <- lmer(formula, data = data_clean, control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 100000)))
  print(paste("Number of observations:", nobs(model)))
  vc <- VarCorr(model)
  hamlet_variance <- attr(vc$X1.3.Hamlet, "stddev")^2
  residual_variance <- attr(VarCorr(model), "sc")^2
  icc <- hamlet_variance / (hamlet_variance + residual_variance)
  print(paste("ICC for", outcome, ":", round(icc, 3)))
  coefs <- tidy(model, conf.int = TRUE)
  coefs <- coefs[coefs$term != "(Intercept)",]
  coefs$model_type <- "multivariate"
  coefs$icc <- icc
  return(coefs)
}

#---------Function for the plots

plot_forest_plot <- function(data, category_name, cols_count = 1) {
  ggplot(data %>% filter(category == category_name & !is.na(outcome)), aes(x = estimate, y = term)) +
    geom_vline(xintercept = 1, linetype = "dotted", color = "grey60", linewidth = 0.5) +
    geom_point(data = ~filter(.x, Significance != "Reference"), aes(shape = Significance, color = Significance, fill = ifelse(Significance == "Not Significant", "grey60", NA)), size = 3, position = dodge) +
    geom_errorbar(data = ~filter(.x, Significance != "Reference"), aes(xmin = conf.low, xmax = conf.high, color = Significance), width = 0.25, linewidth = 0.7, position = dodge) +
    geom_text(data = ~filter(.x, Significance == "Reference"), aes(x = 1, y = term, label = "Ref."), inherit.aes = FALSE, family = "serif", fontface = "italic", size = 3.5, hjust = 0.5) +
    geom_segment(data  = ~filter(.x, observations_right & Significance != "Reference"),  aes(x = 3, xend = 5, y = term, yend = term, color = Significance), inherent.aes = FALSE, arrow = arrow(length = unit(0.1, "inches")), position = dodge) +
    geom_segment(data  = ~filter(.x, observations_left & Significance != "Reference"),  aes(x = 0.4, xend = 0.2, y = term, yend = term, color = Significance), inherent.aes = FALSE, arrow = arrow(length = unit(0.1, "inches")), position = dodge) +
    scale_shape_manual(values = c("Significant" = 16, "Not Significant" = 23, "Reference" = 32)) +
    scale_alpha_manual(values = c("Significant" = 1, "Not Significant"=0.5)) +
    scale_fill_identity() +
    scale_color_manual(name = "Significance", values = significance_colors)  +
    labs(x = "Adjusted Odds Ratio (95% CI)", y = NULL, color = NULL) +
    facet_nested_wrap(~category + outcome, scales = "fixed", ncol = cols_count) +
    coord_cartesian(clip = "on", xlim = c(0.20, 5)) +
    scale_x_log10(breaks = c(0.20, 0.50, 1, 2, 5)) +
    scale_y_discrete(drop = FALSE) +
    theme(
      panel.grid= element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      strip.background  = element_rect(fill = "grey82", color = NA),
      strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", family = "serif", size = 14),
      strip.placement= "outside",
      panel.spacing.y= unit(1.2, "lines"),
      axis.text.x = element_text(angle = 45, hjust = 1, size = 8, family = "serif"),
      legend.position = "none",
      legend.title = element_blank(),
      text = element_text(family = "serif"),
      ggh4x.facet.nestline = element_line(colour = NA)
     ) + 
     theme(axis.text.y = element_markdown(family = "serif", size = 10)) +
     guides(shape = guide_legend(ncol = 1), color = guide_legend(ncol = 1))
} 

#----Replacing decimals with midline
midline <- function(x) gsub("\\.", "\u00b7", x)