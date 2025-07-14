# Custom function to perform ANOVAs for multiple outcome variables
perform_multiple_anovas <- function(data, outcome_vars, predictor = "rel_identity") {
  
  # Load required libraries
  require(car)  # for Anova function
  require(dplyr)  # for data manipulation
  
  # Initialize empty list to store results
  results_list <- list()
  
  # Loop through each outcome variable
  for (i in seq_along(outcome_vars)) {
    outcome_var <- outcome_vars[i]
    
    # Create formula dynamically
    formula_str <- paste(outcome_var, "~", predictor)
    formula_obj <- as.formula(formula_str)
    
    # Fit linear model
    model <- lm(formula_obj, data = data)
    
    # Perform Type III ANOVA
    anova_result <- Anova(model, type = "III")
    
    # Extract results for the predictor variable only
    predictor_row <- anova_result[predictor, ]
    
    # Create result row
    results_list[[i]] <- data.frame(
      Variable = outcome_var,
      Sum_Sq = predictor_row$`Sum Sq`,
      Df = predictor_row$Df,
      F_value = predictor_row$`F value`,
      P_value = predictor_row$`Pr(>F)`,
      stringsAsFactors = FALSE
    )
  }
  
  # Combine all results into one data frame
  final_results <- do.call(rbind, results_list)
  
  # Round numeric columns for better presentation
  final_results$Sum_Sq <- round(final_results$Sum_Sq, 3)
  final_results$F_value <- round(final_results$F_value, 3)
  final_results$P_value <- round(final_results$P_value, 3)
  
  # Reset row names
  rownames(final_results) <- NULL
  
  return(final_results)
}

# Example usage:
# Define your outcome variables
outcome_variables <- c("ageyear", "variable2", "variable3", "variable4")  # Replace with your actual variables

# Run the function
# results_table <- perform_multiple_anovas(data = your_data, 
#                                         outcome_vars = outcome_variables, 
#                                         predictor = "rel_identity")

# View the results
# print(results_table)

# Optional: Save as CSV
# write.csv(results_table, "anova_results.csv", row.names = FALSE)

# Optional: Create a more formatted table using knitr
# library(knitr)
# kable(results_table, caption = "ANOVA Results for rel_identity across multiple outcomes")