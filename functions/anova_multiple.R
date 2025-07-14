# Function to create comprehensive ANOVA table and export to Excel with formatting
create_excel_anova_table <- function(data, predictor_vars, outcome_vars, 
                                     filename = "anova_results.xlsx", 
                                     alpha = 0.05) {
  
  # Load required libraries
  require(car)
  require(dplyr)
  require(openxlsx)
  
  # Initialize empty list to store all results
  all_results <- list()
  counter <- 1
  
  # Loop through each outcome variable
  for (outcome_var in outcome_vars) {
    
    # Loop through each predictor variable
    for (predictor_var in predictor_vars) {
      
      # Create formula dynamically
      formula_str <- paste(outcome_var, "~", predictor_var)
      formula_obj <- as.formula(formula_str)
      
      # Fit linear model
      model <- lm(formula_obj, data = data)
      
      # Perform Type III ANOVA
      anova_result <- Anova(model, type = "III")
      
      # Extract results for the predictor variable only
      predictor_row <- anova_result[predictor_var, ]
      
      # Calculate within-groups degrees of freedom
      # Number of participants (complete cases for this analysis)
      complete_data <- data[complete.cases(data[c(outcome_var, predictor_var)]), ]
      n_participants <- nrow(complete_data)
      
      # Number of groups in the predictor variable
      n_groups <- length(unique(complete_data[[predictor_var]]))
      
      # Within-groups df = n_participants - n_groups
      within_df <- n_participants - n_groups
      
      # Create result row
      all_results[[counter]] <- data.frame(
        Outcome = outcome_var,
        Predictor = predictor_var,
        Sum_Sq = round(predictor_row$`Sum Sq`, 3),
        Within_Df = paste0("(", n_groups, ", ", n_participants, ")"),
        F_value = round(predictor_row$`F value`, 3),
        P_value = round(predictor_row$`Pr(>F)`, 3),
        Significant = predictor_row$`Pr(>F)` < alpha,
        stringsAsFactors = FALSE
      )
      
      counter <- counter + 1
    }
  }
  
  # Combine all results into one data frame
  final_results <- do.call(rbind, all_results)
  
  # Reset row names
  rownames(final_results) <- NULL
  
  # Create workbook
  wb <- createWorkbook()
  addWorksheet(wb, "ANOVA_Results")
  
  # Create header style
  header_style <- createStyle(
    fontName = "Arial",
    fontSize = 12,
    fontColour = "white",
    fgFill = "#4F81BD",
    textDecoration = "bold",
    halign = "center"
  )
  
  # Create significant row style (bold)
  significant_style <- createStyle(
    fontName = "Arial",
    fontSize = 11,
    textDecoration = "bold"
  )
  
  # Create regular row style
  regular_style <- createStyle(
    fontName = "Arial",
    fontSize = 11
  )
  
  # Apply header style (now in row 3)
  addStyle(wb, "ANOVA_Results", header_style, rows = 3, cols = 1:6)
  
  # Apply styles to data rows based on significance (starting from row 4)
  for (i in 1:nrow(final_results)) {
    row_num <- i + 3  # +3 because title is row 1, empty row 2, headers row 3
    
    if (final_results$Significant[i]) {
      # Bold the entire row if significant
      addStyle(wb, "ANOVA_Results", significant_style, rows = row_num, cols = 1:6)
    } else {
      # Regular style for non-significant rows
      addStyle(wb, "ANOVA_Results", regular_style, rows = row_num, cols = 1:6)
    }
  }
  
  # Adjust column widths
  setColWidths(wb, "ANOVA_Results", cols = 1:6, widths = c(15, 15, 12, 15, 12, 12))
  
  # Add title (write it first, then shift data down)
  writeData(wb, "ANOVA_Results", "ANOVA Results: Multiple Predictors and Outcomes", 
            startCol = 1, startRow = 1)
  
  # Style the title BEFORE merging
  title_style <- createStyle(
    fontName = "Arial",
    fontSize = 14,
    textDecoration = "bold",
    halign = "center"
  )
  addStyle(wb, "ANOVA_Results", title_style, rows = 1, cols = 1)
  mergeCells(wb, "ANOVA_Results", cols = 1:6, rows = 1)
  
  # Write headers in row 3 - write each header individually
  headers <- c("Outcome", "Predictor", "Sum_Sq", "Within_Df", "F_value", "P_value")
  for(i in 1:length(headers)) {
    writeData(wb, "ANOVA_Results", headers[i], 
              startCol = i, startRow = 3, colNames = FALSE)
  }
  
  # Write data starting from row 4
  writeData(wb, "ANOVA_Results", final_results[, 1:6], 
            startCol = 1, startRow = 4, colNames = FALSE)
  
  # Save the workbook
  saveWorkbook(wb, filename, overwrite = TRUE)
  
  # Print summary
  cat("Excel file created:", filename, "\n")
  cat("Total tests performed:", nrow(final_results), "\n")
  cat("Significant results:", sum(final_results$Significant), "\n")
  cat("Significance level:", alpha, "\n")
  
  # Return the data frame as well
  return(final_results[, -7])  # Return without the Significant column
}

# Example usage:
# predictor_variables <- c("asian", "black", "latine", "white_latine", "other", "plurisexual", "ciswoman", "tgd")
# outcome_variables <- c("fam_prop", "outcome2", "outcome3", "outcome4")  # Replace with your actual outcomes
# 
# results <- create_excel_anova_table(
#   data = ea_data,
#   predictor_vars = predictor_variables,
#   outcome_vars = outcome_variables,
#   filename = "comprehensive_anova_results.xlsx",
#   alpha = 0.05
# )
# 
# # View the results in R as well
# print(results)