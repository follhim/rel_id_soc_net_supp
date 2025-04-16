easy_tables <- function(model, factor_of_interest, alpha = 0.05, adjust = "tukey") {
  # Check if car package is available
  if (!requireNamespace("car", quietly = TRUE)) {
    stop("The car package is required. Please install it with: install.packages('car')")
  }
  
  # Run ANOVA Type II for all factors
  anova_result <- car::Anova(model, type = "II")
  anova_df <- as.data.frame(anova_result)
  
  # Check if factor of interest is significant
  is_factor_significant <- FALSE
  if (factor_of_interest %in% rownames(anova_df)) {
    p_value <- anova_df[factor_of_interest, "Pr(>F)"]
    is_factor_significant <- p_value < alpha
  } else {
    stop(paste("Factor", factor_of_interest, "not found in model"))
  }
  
  # Format ANOVA result for ALL factors
  # Include all factors in the model, not just the factor of interest
  anova_table <- data.frame(
    Factor = rownames(anova_df),
    Sum_Sq = anova_df$`Sum Sq`,
    Df = anova_df$Df,
    F_value = anova_df$`F value`,
    P_value = anova_df$`Pr(>F)`,
    stringsAsFactors = FALSE
  )
  
  # Remove the "Residuals" row
  anova_table <- anova_table[anova_table$Factor != "Residuals", ]
  
  # Create gt table for ANOVA results
  if (requireNamespace("gt", quietly = TRUE)) {
    anova_gt <- gt::gt(anova_table) %>%
      gt::tab_header(
        title = "ANOVA Results (Type II)"
      ) %>%
      gt::cols_label(
        Factor = "Factor",
        Sum_Sq = "Sum Sq",
        F_value = "F value",
        P_value = "Pr(>F)"
      ) %>%
      gt::fmt_number(
        columns = c("Sum_Sq", "F_value"),
        decimals = 3
      ) %>%
      gt::fmt_number(
        columns = "P_value",
        decimals = 3
      )
    
    # Add significance indicators
    anova_gt <- anova_gt %>%
      gt::text_transform(
        locations = gt::cells_body(columns = P_value),
        fn = function(x) {
          p_vals <- as.numeric(x)
          result <- format(round(p_vals, 3), nsmall = 3)
          stars <- ifelse(p_vals < 0.001, "***", 
                          ifelse(p_vals < 0.01, "**",
                                 ifelse(p_vals < 0.05, "*", "")))
          paste0(result, stars)
        }
      )
  } else {
    anova_gt <- anova_table
  }
  
  # Calculate effect sizes only for the factor of interest if it's significant
  if (is_factor_significant) {
    # Create emmeans object for the factor of interest only
    emm <- emmeans::emmeans(model, specs = factor_of_interest)
    
    # Get p-values from regular pairs
    pvalue_result <- pairs(emm, adjust = adjust)
    
    # Get effect sizes
    sigma_val <- sigma(model)
    resid_df <- df.residual(model)
    effect_size_result <- emmeans::eff_size(emm, sigma = sigma_val, edf = resid_df)
    
    # Combine results
    pval_df <- as.data.frame(pvalue_result)
    effect_df <- as.data.frame(effect_size_result)
    combined <- merge(effect_df, pval_df[, c("contrast", "p.value")], by = "contrast")
    
    # Format values with significance stars
    combined$formatted_d <- sapply(1:nrow(combined), function(i) {
      # Ensure d_val is displayed with exactly 3 decimal places
      d_val <- format(round(combined$effect.size[i], 3), nsmall = 3)
      p_val <- combined$p.value[i]
      stars <- ""
      if (p_val < 0.001) stars <- "***"
      else if (p_val < 0.01) stars <- "**"
      else if (p_val < 0.05) stars <- "*"
      
      paste0(d_val, stars)
    })
    
    # Create wide format table for effect sizes
    wide_df <- data.frame(
      Cohens_d = "Effect Size",
      stringsAsFactors = FALSE
    )
    
    # Add a column for each contrast
    contrast_names <- as.character(combined$contrast)
    for (i in 1:length(contrast_names)) {
      # Make valid column names
      col_name <- gsub(" - ", "_vs_", contrast_names[i])
      wide_df[[col_name]] <- combined$formatted_d[i]
    }
    
    # Create gt table for effect sizes
    if (requireNamespace("gt", quietly = TRUE)) {
      effect_gt <- gt::gt(wide_df) %>%
        gt::tab_header(
          title = paste0("Effect Sizes (Cohen's d) for ", factor_of_interest)
        ) %>%
        gt::tab_footnote(
          footnote = "* p < .05, ** p < .01, *** p < .001",
          locations = gt::cells_title()
        ) %>%
        gt::cols_label(
          Cohens_d = "Cohen's d"
        )
      
      # Rename contrast columns for display
      for (i in 1:length(contrast_names)) {
        col_name <- gsub(" - ", "_vs_", contrast_names[i])
        effect_gt <- effect_gt %>%
          gt::cols_label(
            !!col_name := contrast_names[i]
          )
      }
    } else {
      effect_gt <- wide_df
    }
    
    # Return both tables
    return(list(anova_table = anova_gt, effect_size_table = effect_gt))
  } else {
    # Return only the ANOVA table with a message that the factor is not significant
    if (requireNamespace("gt", quietly = TRUE)) {
      anova_gt <- anova_gt %>%
        gt::tab_footnote(
          footnote = paste0("Factor of interest '", factor_of_interest, "' is not significant (p > ", alpha, ")"),
          locations = gt::cells_title()
        )
    }
    
    return(list(anova_table = anova_gt, 
                effect_size_table = NULL,
                message = paste0("Factor of interest '", factor_of_interest, "' is not significant (p > ", alpha, ")")))
  }
}

# Example usage:
# library(gt)
# library(car)
# library(emmeans)
# density_model <- lm(density ~ rel_identity + ageyear, data = ea_data)
# results <- easy_tables(density_model, "rel_identity")
# results$anova_table
# results$effect_size_table